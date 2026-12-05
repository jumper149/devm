module Devm.Server.VM.Lifecycle where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Data.Kind
import Data.Text qualified as Text
import Data.Unique qualified as Unique
import Devm.Server.VM
import Devm.Server.VM.Process qualified as VMProcess
import System.Timeout qualified as Timeout

type StartupFailure :: Type
data StartupFailure
  = StartupTimedOut
  | StartupOutputEnded
  | StartupOutputFailed Exception.IOException

displayStartupFailure :: StartupFailure -> Text.Text
displayStartupFailure = \case
  StartupTimedOut ->
    "VM startup timed out."
  StartupOutputEnded ->
    "VM output ended during startup."
  StartupOutputFailed err ->
    "VM output failed during startup: " <> Text.pack (show err)

sshDaemonStartedMarker :: Text.Text
sshDaemonStartedMarker = "Started SSH Daemon"

startupTimeout :: Int
startupTimeout = 30_000_000

bootVM ::
  Bool ->
  STM.TVar VMPool ->
  VMID ->
  Unique.Unique ->
  VMExecutable ->
  IO (Either StartupFailure VMAccessToken)
bootVM logVMs vms identifier lockStartupToken executable = do
  running <-
    VMProcess.startVM executable
      `Exception.onException` rollbackStartup vms identifier lockStartupToken
  ready <- STM.newEmptyTMVarIO
  _ <- Concurrent.forkIO $ VMProcess.monitorVM vms identifier running
  _ <- Concurrent.forkIO $ VMProcess.forwardOutput identifier sshDaemonStartedMarker ready logVMs running
  _ <- Concurrent.forkIO $ VMProcess.forwardError identifier logVMs running
  mResult <- Timeout.timeout startupTimeout $ STM.atomically $ STM.readTMVar ready
  case mResult of
    Just VMProcess.SSHDaemonStarted -> do
      committed <- STM.atomically $ do
        pool <- STM.readTVar vms
        case lookupVMLock pool identifier of
          Just (VMisStarting current)
            | current == lockStartupToken -> do
                STM.writeTVar vms $ setVMLock identifier (VMisAlreadyInUse running) pool
                pure True
          _ ->
            pure False
      if committed
        then pure $ Right $ runningAccessToken running
        else do
          VMProcess.terminateRunningVM identifier running
          pure $ Left StartupOutputEnded
    Just VMProcess.OutputEnded -> do
      failStartup vms identifier lockStartupToken running
      pure $ Left StartupOutputEnded
    Just (VMProcess.OutputFailed err) -> do
      failStartup vms identifier lockStartupToken running
      pure $ Left $ StartupOutputFailed err
    Nothing -> do
      failStartup vms identifier lockStartupToken running
      pure $ Left StartupTimedOut

rollbackStartup :: STM.TVar VMPool -> VMID -> Unique.Unique -> IO ()
rollbackStartup vms identifier token =
  STM.atomically $ do
    pool <- STM.readTVar vms
    case lookupVMLock pool identifier of
      Just (VMisStarting current)
        | current == token ->
            STM.writeTVar vms $ setVMLock identifier VMisFreeToUse pool
      _ ->
        pure ()

failStartup :: STM.TVar VMPool -> VMID -> Unique.Unique -> RunningVM -> IO ()
failStartup vms identifier token running = do
  VMProcess.terminateRunningVM identifier running
  rollbackStartup vms identifier token

shutdownRunningVM :: STM.TVar VMPool -> VMID -> Unique.Unique -> RunningVM -> IO ()
shutdownRunningVM vms identifier shutdownToken running = do
  VMProcess.terminateRunningVM identifier running
  STM.atomically $ do
    pool <- STM.readTVar vms
    case lookupVMLock pool identifier of
      Just (VMisShuttingDown current)
        | current == shutdownToken ->
            STM.writeTVar vms $ setVMLock identifier VMisFreeToUse pool
      _ ->
        pure ()
