{-# LANGUAGE NoFieldSelectors #-}

module Devm.Server.Tools.Destroy where

import Control.Concurrent.STM qualified as STM
import Control.Monad.Trans.Class
import Data.Kind
import Data.Text qualified as Text
import Data.Unique
import Devm.Server.Environment
import Devm.Server.VM
import Devm.Server.VM.Lifecycle qualified as VMLifecycle
import MCP.Server qualified

type RequestDestroy :: Type
newtype RequestDestroy = MkRequestDestroy
  { accessToken :: Text.Text
  }
  deriving stock (Show)

handleDestroy :: RequestDestroy -> HandlerT IO MCP.Server.Content
handleDestroy MkRequestDestroy {accessToken} = do
  vms <- getVMState
  lockShutdownToken <- lift newUnique
  mRunning <- lift $ STM.atomically $ do
    pool <- STM.readTVar vms
    case lookupRunningVMByAccessToken pool (MkVMAccessToken accessToken) of
      Nothing ->
        pure Nothing
      Just (identifier, running) -> do
        STM.writeTVar vms $ setVMLock identifier (VMisShuttingDown lockShutdownToken) pool
        pure $ Just (identifier, running)
  case mRunning of
    Nothing ->
      invalidAccess
    Just (identifier, running) -> do
      lift $ VMLifecycle.shutdownRunningVM vms identifier lockShutdownToken running
      pure $ MCP.Server.ContentText "Destroyed VM."
