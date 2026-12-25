module Main (main) where

import Control.Concurrent (ThreadId, myThreadId, throwTo)
import Control.Exception (bracket, catch)
import Control.Exception qualified as Exception
import Control.Monad.Trans.Writer.CPS (runWriterT)
import Data.ByteString qualified as ByteString
import Data.IORef qualified as IORef
import Data.Text.IO (hPutStrLn)
import Data.Time (ZonedTime)
import Data.Version (showVersion)
import GHC.IO.Exception (ExitCode (ExitFailure))
import NOM.Error (NOMError)
import NOM.IO (interact)
import NOM.IO.Input (NOMInput (..), UpdateResult (..), inputStream)
import NOM.IO.Input.JSON ()
import NOM.IO.Input.OldStyle (OldStyleInput)
import NOM.NixMessage.JSON (NixJSONMessage)
import NOM.Print (Config (..), stateToText)
import NOM.Print.Table (markup, red)
import NOM.State (DependencySummary (..), NOMState (..), PrintState, ProgressState (..))
import NOM.State.CacheId.Map qualified as CMap
import NOM.State.Initial (initialStateFromBuildPlatform)
import NOM.Update (checkFinishedBuilds, maintainState)
import NOM.Update.Monad (UpdateMonad)
import Optics ((%~), (.~))
import Optics.TH (makeFieldLabelsNoPrefix)
import Paths_nix_output_monitor (version)
import Relude
import System.Console.ANSI qualified as Terminal
import System.Console.Terminal.Size (Window)
import System.Environment qualified as Environment
import System.IO qualified
import System.IO.Error (IOError)
import System.IO.Error qualified as IOError
import System.Posix (OpenMode (ReadOnly), defaultFileFlags)
import System.Posix qualified as System
import System.Posix.IO (closeFd, openFd)
import System.Posix.IO.ByteString (fdToHandle)
import System.Posix.Signals qualified as Signals
import System.Posix.Terminal (TerminalMode (..), TerminalState (..), getControllingTerminalName, getTerminalAttributes, setTerminalAttributes, withMode, withoutMode)
import System.Process.Typed (proc, runProcess)
import System.Process.Typed qualified as Process

type MainThreadId = ThreadId

data ProcessState = MkProcessState
  { updaterState :: NOMState
  , printFunction :: PrintState -> Maybe (Window Int) -> (ZonedTime, Double) -> Text
  }

makeFieldLabelsNoPrefix ''ProcessState

outputHandle :: Handle
outputHandle = stderr

defaultConfig :: Config
defaultConfig =
  MkConfig
    { piping = False
    , silent = False
    }

replaceCommandWithExit :: [String] -> [String]
replaceCommandWithExit = (<> ["--command", "sh", "-c", "exit"]) . takeWhile (\x -> x /= "--command" && x /= "-c")

knownSubCommands :: [String]
knownSubCommands = ["build", "copy", "shell", "develop"]

knownFlags :: [String]
knownFlags = ["--version", "-h", "--help", "--json"]

withJSON :: [String] -> [String]
withJSON x = "-v" : "--log-format" : "internal-json" : x

main :: IO Void
main = do
  installSignalHandlers

  prog_name <- Environment.getProgName
  args <- Environment.getArgs

  lookupEnv "NIX_GET_COMPLETIONS" >>= \case
    Just _ -> printNixCompletion prog_name args
    Nothing -> runApp prog_name args

runApp :: String -> [String] -> IO Void
runApp = \cases
  _ ["--version"] -> do
    hPutStrLn stderr ("nix-output-monitor " <> fromString (showVersion version))
    exitWith =<< runProcess (proc "nix" ["--version"])
  "nom-build" args | "--help" `elem` args -> runNixHelpCommand "nix-build" args
  "nom-build" args -> exitWith =<< runMonitoredCommand defaultConfig (proc "nix-build" (withJSON args))
  "nom-shell" args -> do
    exitOnFailure =<< runMonitoredCommand defaultConfig{silent = True} (proc "nix-shell" (withJSON args <> ["--run", "exit"]))
    exitWith =<< runProcess (proc "nix-shell" args)
  "nom" ("build" : args) | "--help" `elem` args -> runNixHelpCommand "nix" ("build" : args)
  "nom" ("build" : args) -> exitWith =<< runMonitoredCommand defaultConfig (proc "nix" ("build" : withJSON args))
  "nom" ("copy" : args) | "--help" `elem` args -> runNixHelpCommand "nix" ("copy" : args)
  "nom" ("copy" : args) -> exitWith =<< runMonitoredCommand defaultConfig (proc "nix" ("copy" : withJSON args))
  "nom" ("shell" : args) -> do
    exitOnFailure =<< runMonitoredCommand defaultConfig{silent = True} (proc "nix" ("shell" : withJSON (replaceCommandWithExit args)))
    exitWith =<< runProcess (proc "nix" ("shell" : args))
  "nom" ("develop" : args) -> do
    exitOnFailure =<< runMonitoredCommand defaultConfig{silent = True} (proc "nix" ("develop" : withJSON (replaceCommandWithExit args)))
    exitWith =<< runProcess (proc "nix" ("develop" : args))
  "nom" ("flake" : args) | "--help" `elem` args -> runNixHelpCommand "nix" ("flake" : args)
  "nom" ("flake" : args) -> exitWith =<< runMonitoredCommand defaultConfig (proc "nix" ("flake" : withJSON args))
  "nom" [] -> do
    finalState <- monitorHandle OldStyleInput defaultConfig{piping = True} stdin
    if CMap.size finalState.fullSummary.failedBuilds + length finalState.nixErrors == 0
      then exitSuccess
      else exitFailure
  "nom" ["--json"] -> do
    finalState <- monitorHandle NixJSONMessage defaultConfig{piping = True} stdin
    if CMap.size finalState.fullSummary.failedBuilds + length finalState.nixErrors == 0
      then exitSuccess
      else exitFailure
  _ xs -> do
    hPutStrLn stderr helpText
    -- It's not a mistake if the user requests the help text, otherwise tell
    -- them off with a non-zero exit code.
    if any (liftA2 (||) (== "-h") (== "--help")) xs then exitSuccess else exitFailure

printNixCompletion :: String -> [String] -> IO Void
printNixCompletion = \cases
  "nom" [input] -> do
    putStrLn "normal"
    mapM_ putStrLn $ findMatches input (knownSubCommands <> knownFlags)
    exitSuccess
  "nom" args@(sub_cmd : _)
    | sub_cmd `elem` knownSubCommands ->
        exitWith =<< Process.runProcess (Process.proc "nix" args)
  prog args -> do
    putTextLn $ "No completion support for " <> unwords (toText <$> prog : args)
    exitFailure

findMatches :: String -> [String] -> [String]
findMatches input = filter (input `isPrefixOf`)

installSignalHandlers :: IO ()
installSignalHandlers = do
  mainThreadId <- myThreadId >>= IORef.newIORef
  _ <- Signals.installHandler Signals.sigTERM (Signals.CatchInfo $ quitSignalHandler mainThreadId) Nothing
  _ <- Signals.installHandler Signals.sigINT (Signals.CatchInfo $ quitSignalHandler mainThreadId) Nothing
  pass

quitSignalHandler :: IORef MainThreadId -> Signals.SignalInfo -> IO ()
quitSignalHandler iomtid _ = do
  mtid <- IORef.readIORef iomtid
  Terminal.hShowCursor outputHandle
  -- The RTS runtime kills for us the sub-threads when the main thread
  -- is terminated.
  throwTo mtid $ ExitFailure 1

exitOnFailure :: Process.ExitCode -> IO ()
exitOnFailure = \case
  code@Process.ExitFailure{} -> exitWith code
  _ -> pass

printIOException :: IOError.IOError -> IO ()
printIOException io_exception = do
  let error_msg = case (IOError.isDoesNotExistError io_exception, IOError.ioeGetFileName io_exception) of
        (True, Just cmd) -> "Command '" <> toText cmd <> "' not available from $PATH."
        _ -> show io_exception
  hPutStrLn stderr $ markup red ("nix-output-monitor: " <> error_msg)

runNixHelpCommand :: String -> [String] -> IO Void
runNixHelpCommand cmd args = System.executeFile cmd True args Nothing

runMonitoredCommand :: Config -> Process.ProcessConfig () () () -> IO Process.ExitCode
runMonitoredCommand config process_config = do
  let process_config_with_handles =
        Process.setStdout Process.createPipe
          . Process.setStderr Process.createPipe
          $ process_config
  Exception.handle ((ExitFailure 1 <$) . printIOException)
    $ Process.withProcessWait process_config_with_handles \process -> do
      void $ monitorHandle NixJSONMessage config (Process.getStderr process)
      exitCode <- Process.waitExitCode process
      output <- ByteString.hGetContents (Process.getStdout process)
      unless (ByteString.null output) $ ByteString.hPut stdout output
      pure exitCode

monitorHandle :: forall a -> (NOMInput a) => Config -> Handle -> IO NOMState
monitorHandle update config input_handle = withParser \streamParser -> do
  finalState <-
    do
      Terminal.hHideCursor outputHandle
      hSetBuffering stdout (BlockBuffering (Just 1_000_000))
      System.IO.hSetBuffering stdin NoBuffering
      System.IO.hSetEcho stdin False
      withConfiguredTerminalAttributes \tty ->
        do
          current_system <- Exception.handle ((Nothing <$) . printIOException) $ Just . decodeUtf8 <$> Process.readProcessStdout_ (Process.proc "nix" ["eval", "--extra-experimental-features", "nix-command", "--impure", "--raw", "--expr", "builtins.currentSystem"])
          first_state <- initialStateFromBuildPlatform current_system
          let first_process_state = MkProcessState first_state (stateToText config first_state)
          interact @update config streamParser (processStateUpdater config) (\now -> #updaterState %~ maintainState now) (.printFunction) (finalizer config) (inputStream update input_handle) outputHandle tty first_process_state
          `Exception.finally` do
            Terminal.hShowCursor outputHandle
            ByteString.hPut outputHandle "\n" -- We print a new line after finish, because in normal nom state the last line is not empty.
  pure finalState.updaterState

{-# INLINE processStateUpdater #-}
processStateUpdater ::
  forall a m.
  (NOMInput a, UpdateMonad m) =>
  Config ->
  a ->
  StateT ProcessState m ([NOMError], ByteString, Bool)
processStateUpdater config input = do
  old_state <- get
  updater_result <- updateState input old_state.updaterState
  put
    MkProcessState
      { updaterState = updater_result.newState
      , printFunction = maybe old_state.printFunction (stateToText config) updater_result.newStateToPrint
      }
  pure
    ( updater_result.errors
    , updater_result.output
    , not (null updater_result.errors)
        || not (ByteString.null updater_result.output)
        || isJust updater_result.newStateToPrint
    )

finalizer ::
  (UpdateMonad m) =>
  Config ->
  StateT ProcessState m ()
finalizer config = do
  old_state <- get
  newState <- (#progressState .~ Finished) <$> execStateT (runWriterT checkFinishedBuilds) old_state.updaterState
  put
    MkProcessState
      { updaterState = newState
      , printFunction = stateToText config newState
      }

helpText :: Text
helpText =
  unlines
    [ "nix-output-monitor usages:"
    , "  Wrappers:"
    , "    nom build <nix-args>"
    , "    nom shell <nix-args>"
    , "    nom develop <nix-args>"
    , "    nom copy <nix-args>"
    , "    nom flake <nix-args>"
    , ""
    , "    nom-build <nix-args>"
    , "    nom-shell <nix-args>"
    , ""
    , "  Direct piping:"
    , "    via json parsing:"
    , "      nix build --log-format internal-json -v <nix-args> |& nom --json"
    , "      nix-build --log-format internal-json -v <nix-args> |& nom --json"
    , ""
    , "    via human-readable log parsing:"
    , "      nix-build |& nom"
    , ""
    , "    Don't forget to redirect stderr, too. That's what the & does."
    , ""
    , "Flags:"
    , "  --version  Show version."
    , "  -h, --help Show this help."
    , "  --json     Parse input as nix internal-json"
    , ""
    , "Please see the readme for more details:"
    , "https://code.maralorn.de/maralorn/nix-output-monitor#readme"
    ]

-- Taken from the vty-unix library distributed under BSD-3-Clause (Copyright (c) 2023, Jonathan Daugherty)
-- https://github.com/jtdaugherty/vty-unix/blob/main/src/Graphics/Vty/Platform/Unix/Input.hs

{- | Construct two IO actions: one to configure the terminal for Vty and
one to restore the terminal mode flags to the values they had at the
time this function was called.

This function constructs a configuration action to clear the
following terminal mode flags:

* IXON disabled: disables software flow control on outgoing data.
This stops the process from being suspended if the output terminal
cannot keep up.

* Raw mode is used for input.

* ISIG (enables keyboard combinations that result in
signals)

* ECHO (input is not echoed to the output)

* ICANON (canonical mode (line mode) input is not used)

* IEXTEN (extended functions are disabled)

The configuration action also explicitly sets these flags:

* ICRNL (input carriage returns are mapped to newlines)
-}
withConfiguredTerminalAttributes :: (Maybe Handle -> IO a) -> IO a
withConfiguredTerminalAttributes k = do
  tty <- fmap Just getControllingTerminalName `catch` \(_ :: IOError) -> pure Nothing
  case tty of
    Nothing -> k Nothing
    Just hasTty -> do
      bracket
        do
          fd <- openFd hasTty ReadOnly defaultFileFlags
          original <- getTerminalAttributes fd
          pure (fd, original)
        ( \(fd, original) -> do
            setTerminalAttributes fd original Immediately
            closeFd fd
        )
        ( \(fd, original) -> do
            let vtyMode = foldl' withMode clearedFlags flagsToSet
                clearedFlags = foldl' withoutMode original flagsToUnset
                flagsToSet =
                  [ MapCRtoLF -- ICRNL
                  ]
                flagsToUnset =
                  [ StartStopOutput -- IXON
                  , EnableEcho -- ECHO
                  , ProcessInput -- ICANON
                  , ExtendedFunctions -- IEXTEN
                  ]
            setTerminalAttributes fd vtyMode Immediately
            hdl <- fdToHandle fd
            k (Just hdl)
        )
