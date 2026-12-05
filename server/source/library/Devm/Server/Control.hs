module Devm.Server.Control where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.STM qualified as STM
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Kind
import Data.Map qualified as Map
import Data.String (fromString)
import Data.Text qualified as Text
import Data.Text.Read qualified as Text.Read
import Data.Unique qualified as Unique
import Data.Word qualified as Word
import Devm.Server.VM
import Devm.Server.VM.Lifecycle qualified as VMLifecycle
import GHC.Clock qualified as Clock
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp

type ControlConfig :: Type
data ControlConfig = MkControlConfig
  { controlHost :: String
  , controlPort :: Int
  }

startControlServer :: ControlConfig -> VMExecutables -> STM.TVar VMPool -> IO ()
startControlServer config executables vms = do
  let settings =
        Warp.setHost (fromString (controlHost config)) $
          Warp.setPort (controlPort config) Warp.defaultSettings
  putStrLn $
    "Control interface listening on "
      <> controlHost config
      <> ":"
      <> show (controlPort config)
  _ <- Concurrent.forkIO $ Warp.runSettings settings (controlApplication executables vms)
  pure ()

controlApplication :: VMExecutables -> STM.TVar VMPool -> Wai.Application
controlApplication executables vms request respond = do
  let path = Wai.pathInfo request
  let method = Wai.requestMethod request
  case (method, path) of
    ("GET", ["health"]) ->
      respondText HTTP.status200 "ok\n"
    ("GET", ["status"]) -> do
      now <- Clock.getMonotonicTimeNSec
      pool <- STM.readTVarIO vms
      respondJSON HTTP.status200 $ statusValue now pool
    ("POST", ["vms", vmIDText, "create"]) ->
      case parseVMID vmIDText of
        Nothing ->
          respondJSON HTTP.status400 $ Aeson.object ["error" .= ("invalid VM id" :: Text.Text)]
        Just identifier -> do
          (status, value) <- createVM executables vms identifier
          respondJSON status value
    ("POST", ["vms", vmIDText, "destroy"]) ->
      case parseVMID vmIDText of
        Nothing ->
          respondJSON HTTP.status400 $ Aeson.object ["error" .= ("invalid VM id" :: Text.Text)]
        Just identifier -> do
          (status, value) <- destroyVM vms identifier
          respondJSON status value
    _ ->
      respondJSON HTTP.status404 $ Aeson.object ["error" .= ("not found" :: Text.Text)]
 where
  respondText :: HTTP.Status -> String -> IO Wai.ResponseReceived
  respondText status body =
    respond $
      Wai.responseLBS
        status
        [(HTTP.hContentType, "text/plain; charset=utf-8")]
        (fromString body)

  respondJSON :: HTTP.Status -> Aeson.Value -> IO Wai.ResponseReceived
  respondJSON status value =
    respond $
      Wai.responseLBS
        status
        [(HTTP.hContentType, "application/json")]
        (Aeson.encode value)

parseVMID :: Text.Text -> Maybe VMID
parseVMID value =
  case Text.Read.decimal value of
    Right (identifier, rest)
      | Text.null rest
      , identifier >= 1 ->
          Just $ MkVMID identifier
    _ ->
      Nothing

statusValue :: Word.Word64 -> VMPool -> Aeson.Value
statusValue now MkVMPool {unVMPool} =
  Aeson.object
    [ "vms" .= fmap (uncurry (vmStatusValue now)) (Map.toAscList unVMPool)
    , "summary" .= summaryValue unVMPool
    ]

vmStatusValue :: Word.Word64 -> VMID -> VMLock -> Aeson.Value
vmStatusValue now identifier lock =
  Aeson.object $
    [ "id" .= displayVMID identifier
    , "state" .= displayVMLockState lock
    ]
      <> case lock of
        VMisAlreadyInUse running ->
          [ "lastTouchedSecondsAgo" .= secondsSince now (vmLastTouched running)
          ]
        VMisFreeToUse ->
          []
        VMisStarting _ ->
          []
        VMisShuttingDown _ ->
          []

summaryValue :: Map.Map VMID VMLock -> Aeson.Value
summaryValue pool =
  Aeson.object
    [ "total" .= Map.size pool
    , "free" .= count isFree pool
    , "starting" .= count isStarting pool
    , "inUse" .= count isInUse pool
    , "shuttingDown" .= count isShuttingDown pool
    ]
 where
  count :: (VMLock -> Bool) -> Map.Map VMID VMLock -> Int
  count predicate = Map.foldl' (\acc lock -> if predicate lock then acc + 1 else acc) 0

  isFree :: VMLock -> Bool
  isFree VMisFreeToUse = True
  isFree VMisNotFreeToUse = False

  isStarting :: VMLock -> Bool
  isStarting (VMisStarting _) = True
  isStarting VMisNotStarting = False

  isInUse :: VMLock -> Bool
  isInUse (VMisAlreadyInUse _) = True
  isInUse VMisNotAlreadyInUse = False

  isShuttingDown :: VMLock -> Bool
  isShuttingDown (VMisShuttingDown _) = True
  isShuttingDown VMisNotShuttingDown = False

secondsSince :: Word.Word64 -> Word.Word64 -> Word.Word64
secondsSince now earlier
  | now >= earlier = (now - earlier) `div` 1000000000
  | otherwise = 0

createVM :: VMExecutables -> STM.TVar VMPool -> VMID -> IO (HTTP.Status, Aeson.Value)
createVM (MkVMExecutables executables) vms identifier =
  case Map.lookup identifier executables of
    Nothing ->
      pure (HTTP.status404, Aeson.object ["error" .= ("unknown VM id" :: Text.Text)])
    Just executable -> do
      lockStartupToken <- Unique.newUnique
      claimResult <- STM.atomically $ do
        pool <- STM.readTVar vms
        case lookupVMLock pool identifier of
          Nothing ->
            pure $ Left (HTTP.status404, Aeson.object ["error" .= ("unknown VM id" :: Text.Text)])
          Just VMisFreeToUse -> do
            STM.writeTVar vms $ setVMLock identifier (VMisStarting lockStartupToken) pool
            pure $ Right ()
          Just (VMisStarting _) ->
            pure $ Left (HTTP.status409, Aeson.object ["error" .= ("VM is already starting" :: Text.Text)])
          Just (VMisAlreadyInUse _) ->
            pure $ Left (HTTP.status409, Aeson.object ["error" .= ("VM is already in use" :: Text.Text)])
          Just (VMisShuttingDown _) ->
            pure $ Left (HTTP.status409, Aeson.object ["error" .= ("VM is shutting down" :: Text.Text)])
      case claimResult of
        Left result ->
          pure result
        Right () -> do
          bootResult <- VMLifecycle.bootVM False vms identifier lockStartupToken executable
          case bootResult of
            Right accessToken ->
              pure
                ( HTTP.status201
                , Aeson.object
                    [ "id" .= displayVMID identifier
                    , "state" .= ("AlreadyInUse" :: Text.Text)
                    , "accessToken" .= displayAccessToken accessToken
                    ]
                )
            Left err ->
              pure (startupFailureStatus err, Aeson.object ["error" .= VMLifecycle.displayStartupFailure err])

destroyVM :: STM.TVar VMPool -> VMID -> IO (HTTP.Status, Aeson.Value)
destroyVM vms identifier = do
  lockShutdownToken <- Unique.newUnique
  claimResult <- STM.atomically $ do
    pool <- STM.readTVar vms
    case lookupVMLock pool identifier of
      Nothing ->
        pure $ Left (HTTP.status404, Aeson.object ["error" .= ("unknown VM id" :: Text.Text)])
      Just VMisFreeToUse ->
        pure $ Left (HTTP.status409, Aeson.object ["error" .= ("VM is not running" :: Text.Text)])
      Just (VMisStarting _) ->
        pure $ Left (HTTP.status409, Aeson.object ["error" .= ("VM is starting" :: Text.Text)])
      Just (VMisShuttingDown _) ->
        pure $ Left (HTTP.status409, Aeson.object ["error" .= ("VM is already shutting down" :: Text.Text)])
      Just (VMisAlreadyInUse running) -> do
        STM.writeTVar vms $ setVMLock identifier (VMisShuttingDown lockShutdownToken) pool
        pure $ Right running
  case claimResult of
    Left result ->
      pure result
    Right running -> do
      VMLifecycle.shutdownRunningVM vms identifier lockShutdownToken running
      pure
        ( HTTP.status200
        , Aeson.object
            [ "id" .= displayVMID identifier
            , "state" .= ("FreeToUse" :: Text.Text)
            ]
        )

startupFailureStatus :: VMLifecycle.StartupFailure -> HTTP.Status
startupFailureStatus = \case
  VMLifecycle.StartupTimedOut ->
    HTTP.status504
  VMLifecycle.StartupOutputEnded ->
    HTTP.status500
  VMLifecycle.StartupOutputFailed _ ->
    HTTP.status500
