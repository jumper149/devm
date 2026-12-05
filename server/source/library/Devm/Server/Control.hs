module Devm.Server.Control where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.STM qualified as STM
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Kind
import Data.Map qualified as Map
import Data.String (fromString)
import Data.Text qualified as Text
import Data.Word qualified as Word
import Devm.Server.VM
import GHC.Clock qualified as Clock
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp

type ControlConfig :: Type
data ControlConfig = MkControlConfig
  { controlHost :: String
  , controlPort :: Int
  }

startControlServer :: ControlConfig -> STM.TVar VMPool -> IO ()
startControlServer config vms = do
  let settings =
        Warp.setHost (fromString (controlHost config)) $
          Warp.setPort (controlPort config) Warp.defaultSettings
  putStrLn $
    "Control interface listening on "
      <> controlHost config
      <> ":"
      <> show (controlPort config)
  _ <- Concurrent.forkIO $ Warp.runSettings settings (controlApplication vms)
  pure ()

controlApplication :: STM.TVar VMPool -> Wai.Application
controlApplication vms request respond = do
  let path = Wai.pathInfo request
  let method = Wai.requestMethod request
  case (method, path) of
    ("GET", ["health"]) ->
      respond $
        Wai.responseLBS
          HTTP.status200
          [(HTTP.hContentType, "text/plain; charset=utf-8")]
          "ok\n"
    ("GET", ["status"]) -> do
      now <- Clock.getMonotonicTimeNSec
      pool <- STM.readTVarIO vms
      let body = Aeson.encode $ statusValue now pool
      respond $
        Wai.responseLBS
          HTTP.status200
          [(HTTP.hContentType, "application/json")]
          body
    _ ->
      respond $
        Wai.responseLBS
          HTTP.status404
          [(HTTP.hContentType, "application/json")]
          (Aeson.encode $ Aeson.object ["error" .= ("not found" :: Text.Text)])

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
