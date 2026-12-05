{-# LANGUAGE NoFieldSelectors #-}

module Devm.Server.Tools.Create where

import Control.Concurrent.STM qualified as STM
import Control.Monad.Trans.Class
import Data.Map qualified as Map
import Data.Text qualified as Text
import Data.Unique
import Devm.Server.Environment
import Devm.Server.VM
import Devm.Server.VM.Lifecycle qualified as VMLifecycle
import MCP.Server qualified
import System.Random qualified as Random

handleCreate :: HandlerT IO MCP.Server.Content
handleCreate = do
  vms <- getVMState
  lockStartupToken <- lift newUnique
  let lockStartup = VMisStarting lockStartupToken
  generator <- lift Random.newStdGen
  eResult <- mapHandlerT STM.atomically $ do
    pool <- lift $ STM.readTVar vms
    case findFreeVM generator pool of
      Nothing ->
        pure $ Left $ MCP.Server.ContentText "Error: No VM is available at this time."
      Just identifier ->
        getVMExecutable identifier >>= \case
          Nothing ->
            error "A VM, that was just found as free to use should not just disapper."
          Just executable -> do
            lift $ STM.writeTVar vms $ setVMLock identifier lockStartup pool
            pure $ Right (identifier, executable)
  case eResult of
    Left result -> pure result
    Right (identifier, executable) -> do
      logVMs <- getLogVMs
      result <- lift $ VMLifecycle.bootVM logVMs vms identifier lockStartupToken executable
      case result of
        Right accessToken ->
          pure $ MCP.Server.ContentText $ "Access token: " <> displayAccessToken accessToken
        Left err -> do
          lift $ putStrLn $ "VM failed to start: " <> Text.unpack (VMLifecycle.displayStartupFailure err)
          pure $ MCP.Server.ContentText "Error: VM failed to start."

freeVMs :: VMPool -> [VMID]
freeVMs MkVMPool {unVMPool} =
  Map.foldrWithKey addFreeVM [] unVMPool
 where
  addFreeVM :: VMID -> VMLock -> [VMID] -> [VMID]
  addFreeVM identifier lock identifiers =
    case lock of
      VMisFreeToUse ->
        identifier : identifiers
      VMisNotFreeToUse ->
        identifiers

findFreeVM :: Random.StdGen -> VMPool -> Maybe VMID
findFreeVM generator pool =
  case freeVMs pool of
    [] ->
      Nothing
    identifiers ->
      let (index, _) = Random.uniformR (0, length identifiers - 1) generator
       in Just $ identifiers !! index
