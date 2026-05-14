{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE QuasiQuotes #-}

module Main where

import Control.Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM
import Control.Exception (finally)
import Control.Monad
import Data.Bool
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HashMap
import Data.Hashable (Hashable)
import Data.String
import Data.String.Interpolate (i)
import Data.Text
import Data.Text.IO qualified as TIO
import Data.Text.Lazy qualified as TL
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Time.LocalTime (TimeZone (..), utcToLocalTime)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID
import Hypermedia.Datastar
import Javascript
import Lucid
import Lucid.Base (makeAttributes)
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import System.Environment qualified as Env
import System.Exit (die)
import System.Random qualified as Random
import Text.Read

data GameState
  = Lobby
  | Running
  | Finished Team
  deriving (Eq, Show)

data Team = TeamA | TeamB
  deriving (Eq, Read, Show)

teamStyle :: Team -> (Text, Text)
teamStyle TeamA = ("amber", "TEAM A")
teamStyle TeamB = ("cyan", "TEAM B")

newtype PlayerId = PlayerId UUID.UUID
  deriving stock (Eq)
  deriving newtype (Hashable)

data MashEvent = MashEvent
  { mashSeq :: !Int
  , mashTime :: !Text
  , mashTeam :: !Team
  , mashPlayer :: !UUID.UUID
  , mashPos :: !Int
  }
  deriving (Eq)

-- Snapshots of the slice of game state each SSE loop watches. This is
-- everything we need to make a decision about when to trigger a
-- new render event (patching the HTML).
data PlayerSnapshot = PlayerSnapshot
  { psClicksA :: !Int
  , psClicksB :: !Int
  , psTime :: !Text
  , psGlobal :: !Int
  , psGameState :: !GameState
  }
  deriving (Eq)

data AdminSnapshot = AdminSnapshot
  { asClicksA :: !Int
  , asClicksB :: !Int
  , asGlobal :: !Int
  , asGameState :: !GameState
  , asTime :: !Text
  , asFeed :: ![MashEvent]
  , asNrA :: !Int
  , asNrB :: !Int
  }
  deriving (Eq)

-- Per-player invariant context: everything decided once when the player
-- connects and held constant for the lifetime of their SSE loop. Kept
-- separate from PlayerSnapshot, which changes on every tick.
data PlayerCtx = PlayerCtx
  { pcTeam :: !Team
  , pcLabel :: !Text
  , pcColor :: !Text
  , pcPost :: !Text
  , pcPlayerId :: !UUID.UUID
  , pcConfetti :: ![(Int, Int, Int, Int)]
  }

data AppState = AppState
  { appTeamA :: TVar (HashMap PlayerId ())
  , appTeamB :: TVar (HashMap PlayerId ())
  , appGlobal :: TVar Int
  , appClicksTeamA :: TVar Int
  , appClicksTeamB :: TVar Int
  , appBrisbaneTime :: TVar Text
  , appGameState :: TVar GameState
  , appMashFeed :: TVar [MashEvent]
  , appMashSeq :: TVar Int
  , appQrCode :: Text
  }

datastarCdn :: Text
datastarCdn = "https://cdn.jsdelivr.net/gh/starfederation/datastar@1.0.1/bundles/datastar.js"

playerPage :: Html ()
playerPage = doctypehtml_ $ do
  head_ $ do
    meta_ [charset_ "utf-8"]
    meta_ [name_ "viewport", content_ "width=device-width,initial-scale=0.8,minimum-scale=0.8,maximum-scale=0.8,user-scalable=no"]
    title_ "Team A vs Team B"
    script_ [src_ "https://cdn.tailwindcss.com"] ("" :: Text)
    script_ [type_ "module", src_ datastarCdn] ("" :: Text)
    script_ reloadOnSilenceScript
    script_ audioScript
    style_ "@keyframes confettiFall{0%{transform:translateY(0) rotate(0deg);opacity:0}10%{opacity:1}90%{opacity:1}100%{transform:translateY(120vh) rotate(540deg);opacity:0}}@keyframes confettiRise{0%{transform:translateY(0) rotate(0deg);opacity:0}10%{opacity:1}90%{opacity:1}100%{transform:translateY(-130vh) rotate(-540deg);opacity:0}}@keyframes vignettePulse{0%,100%{opacity:0.35}50%{opacity:0.9}}"
  body_ [class_ "bg-zinc-50 text-zinc-900 min-h-screen font-mono antialiased overscroll-none select-none"] $ do
    div_ [makeAttributes "data-init" "@get('/hey')"] $ pure ()
    div_ [id_ "player-main", class_ "min-h-screen flex items-center justify-center text-zinc-400 text-sm tracking-widest uppercase"] "connecting…"

adminPage :: Html ()
adminPage = doctypehtml_ $ do
  head_ $ do
    meta_ [charset_ "utf-8"]
    meta_ [name_ "viewport", content_ "width=device-width,initial-scale=1"]
    title_ "Admin · Team A vs Team B"
    script_ [src_ "https://cdn.tailwindcss.com"] ("" :: Text)
    script_ [type_ "module", src_ datastarCdn] ("" :: Text)
    script_ reloadOnSilenceScript
    script_ audioScript
    script_ musicScript
    script_ musicWatcherScript
    script_ adminMashSoundScript
    style_ "@keyframes mashFlash{0%{transform:translateX(-12px);opacity:0;background-color:rgb(254 249 195)}60%{opacity:1}100%{transform:translateX(0);opacity:1}}"
  body_ [class_ "bg-zinc-50 text-zinc-900 min-h-screen font-mono antialiased select-none"] $ do
    div_ [makeAttributes "data-init" "@get('/admin/stream')"] $ pure ()
    div_ [id_ "admin-main", class_ "min-h-screen flex items-center justify-center text-zinc-400 text-sm tracking-widest uppercase"] "connecting…"

readPlayerSnapshot :: AppState -> STM PlayerSnapshot
readPlayerSnapshot state =
  PlayerSnapshot
    <$> readTVar (appClicksTeamA state)
    <*> readTVar (appClicksTeamB state)
    <*> readTVar (appBrisbaneTime state)
    <*> readTVar (appGlobal state)
    <*> readTVar (appGameState state)

readAdminSnapshot :: AppState -> STM AdminSnapshot
readAdminSnapshot state =
  AdminSnapshot
    <$> readTVar (appClicksTeamA state)
    <*> readTVar (appClicksTeamB state)
    <*> readTVar (appGlobal state)
    <*> readTVar (appGameState state)
    <*> readTVar (appBrisbaneTime state)
    <*> readTVar (appMashFeed state)
    <*> (HashMap.size <$> readTVar (appTeamA state))
    <*> (HashMap.size <$> readTVar (appTeamB state))

renderPlayerView :: PlayerCtx -> PlayerSnapshot -> Text
renderPlayerView ctx snap = html
 where
  clicksA = psClicksA snap
  clicksB = psClicksB snap
  time = psTime snap
  global = psGlobal snap
  gameState = psGameState snap

  team = pcTeam ctx
  teamLabel = pcLabel ctx
  teamColor = pcColor ctx
  post = pcPost ctx
  playerId = pcPlayerId ctx
  confettiPieces = pcConfetti ctx

  html = TL.toStrict $ renderText $ div_ [id_ "player-main", class_ "min-h-screen flex flex-col"] $ do
    div_ [class_ "px-6 pt-4 pb-3 flex items-center justify-center gap-3 text-zinc-400"] $ do
      span_ [class_ "w-1.5 h-1.5 rounded-full bg-emerald-500 animate-pulse"] ""
      span_ [class_ "text-sm tracking-[0.3em] tabular-nums"] (toHtml time)
      span_ [class_ "text-[10px] uppercase tracking-[0.3em]"] "BNE"

    case gameState of
      Finished winner ->
        let (winColor, winLabel) = teamStyle winner
         in header_ [class_ "px-6 py-6 border-b border-zinc-200 border-t border-zinc-200 flex flex-col items-center gap-2 text-center"] $ do
              div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-zinc-500"] "game over"
              div_ [class_ [i|text-4xl font-black tracking-wider text-#{winColor}-600|]] (toHtml $ winLabel <> " WINS")
      _ ->
        header_ [class_ "px-6 py-6 border-b border-zinc-200 border-t border-zinc-200 flex flex-col items-center gap-2 text-center"] $ do
          div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-zinc-500"] "you fight for"
          div_ [class_ [i|text-4xl font-black tracking-wider text-#{teamColor}-600|]] (toHtml teamLabel)

    div_ [class_ "grid grid-cols-2 divide-x divide-zinc-200 border-b border-zinc-200"] $ do
      div_ [class_ "p-6 text-center"] $ do
        div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-amber-700/70"] "team a"
        div_ [class_ "text-6xl font-black text-amber-600 tabular-nums leading-none mt-2"] (toHtml $ show clicksA)
      div_ [class_ "p-6 text-center"] $ do
        div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-cyan-700/70"] "team b"
        div_ [class_ "text-6xl font-black text-cyan-600 tabular-nums leading-none mt-2"] (toHtml $ show clicksB)

    div_ [class_ "px-6 py-5 border-b border-zinc-200"] $ do
      div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-zinc-500 text-center mb-2 tabular-nums"] $
        toHtml $
          "tug of war · " <> show global
      div_ [class_ "h-5 flex bg-zinc-100 rounded-full overflow-hidden border border-zinc-200"] $ do
        div_
          [ class_ "bg-amber-500 transition-[width] duration-300 ease-out"
          , style_ [i|width: #{100 - global}%|]
          ]
          mempty
        div_
          [ class_ "bg-cyan-500 transition-[width] duration-300 ease-out"
          , style_ [i|width: #{global}%|]
          ]
          mempty

    case gameState of
      Finished winner ->
        let youWon = winner == team
            resultText = if youWon then ("VICTORY" :: Text) else "DEFEAT"
            resultClass =
              if youWon
                then [i|text-7xl sm:text-8xl font-black tracking-widest text-#{teamColor}-600|]
                else "text-7xl sm:text-8xl font-black tracking-widest text-zinc-300"
         in div_ [class_ "flex-1 flex flex-col items-center justify-center p-6 gap-3"] $ do
              div_ [class_ "fixed inset-0 pointer-events-none overflow-hidden z-50"] $
                forM_ confettiPieces $ \(left, delay, duration, size) ->
                  if youWon
                    then
                      div_
                        [ class_ "absolute"
                        , style_ [i|left: #{left}%; top: 110vh; font-size: #{size}px; animation: confettiRise #{duration}ms linear #{delay}ms infinite|]
                        ]
                        "🎉"
                    else
                      div_
                        [ class_ "absolute"
                        , style_ [i|left: #{left}%; top: -10vh; font-size: #{size}px; animation: confettiFall #{duration}ms linear #{delay}ms infinite|]
                        ]
                        "😭"
              div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-zinc-400"] "result"
              div_ [class_ resultClass] (toHtml resultText)
      Lobby ->
        div_ [class_ "flex-1 flex flex-col items-center justify-center p-6 gap-3"] $ do
          div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-zinc-400"] "standby"
          div_ [class_ "text-6xl sm:text-7xl font-black tracking-widest text-zinc-300"] "WAITING"
      Running -> do
        let distToLose = case team of TeamA -> 100 - global; TeamB -> global
            distToWin = case team of TeamA -> global; TeamB -> 100 - global
            pulseDur d = 400 + d * 44 :: Int
            innerStop d = 10 + d * 2 :: Int
            winColor = case team of
              TeamA -> "rgba(245,158,11,0.75)" :: Text
              TeamB -> "rgba(6,182,212,0.75)"

        when (distToLose <= 25) $
          div_
            [ class_ "fixed inset-0 pointer-events-none z-40"
            , style_ [i|background: radial-gradient(ellipse at center, transparent #{innerStop distToLose}%, rgba(220,38,38,0.9) 100%); animation: vignettePulse #{pulseDur distToLose}ms ease-in-out infinite|]
            ]
            mempty

        when (distToWin <= 25) $
          div_
            [ class_ "fixed inset-0 pointer-events-none z-40"
            , style_ [i|background: radial-gradient(ellipse at center, transparent #{innerStop distToWin}%, #{winColor} 100%); animation: vignettePulse #{pulseDur distToWin}ms ease-in-out infinite|]
            ]
            mempty

        let mashAction = [i|ding(880,80); #{post}|] :: Text
            enterAction = [i|evt.key==='Enter' && (evt.preventDefault(), ding(880,80), #{post})|] :: Text

        div_ [class_ "flex-1 flex items-center justify-center p-6"] $
          button_
            [ makeAttributes "data-on:click" mashAction
            , makeAttributes "data-on:keydown__window" enterAction
            , class_ [i|w-full max-w-2xl aspect-[2/1] bg-#{teamColor}-500 hover:bg-#{teamColor}-600 active:bg-#{teamColor}-700 active:scale-[0.97] text-white text-6xl sm:text-7xl font-black tracking-widest rounded-3xl shadow-[0_20px_60px_-15px] shadow-#{teamColor}-500/50 transition-transform|]
            ]
            "MASH"

    footer_ [class_ "px-6 py-3 border-t border-zinc-200 flex justify-between gap-4 text-[10px] text-zinc-400 uppercase tracking-wider tabular-nums truncate"] $ do
      span_ [class_ "truncate"] (toHtml $ "id " <> UUID.toText playerId)
      span_ [] (toHtml $ "pos " <> show global)

renderAdminView :: Text -> AdminSnapshot -> Text
renderAdminView qrCode snap = html
 where
  a = asClicksA snap
  b = asClicksB snap
  g = asGlobal snap
  s = asGameState snap
  t = asTime snap
  feed = asFeed snap
  nrA = asNrA snap
  nrB = asNrB snap

  (stateLabel, stateColor) = case s of
    Lobby -> ("LOBBY" :: Text, "zinc" :: Text)
    Running -> ("RUNNING", "emerald")
    Finished TeamA -> ("TEAM A WINS", "amber")
    Finished TeamB -> ("TEAM B WINS", "cyan")

  stateName :: Text
  stateName = case s of
    Lobby -> "Lobby"
    Running -> "Running"
    Finished TeamA -> "FinishedA"
    Finished TeamB -> "FinishedB"

  dangerName :: Text
  dangerName = if s == Running && (g <= 15 || g >= 85) then "1" else "0"

  html = TL.toStrict $ renderText $ div_ [id_ "admin-main", makeAttributes "data-state" stateName, makeAttributes "data-danger" dangerName, class_ "min-h-screen flex flex-col"] $ do
    div_ [class_ "px-6 pt-4 pb-3 flex items-center justify-center gap-3 text-zinc-400"] $ do
      span_ [class_ "w-1.5 h-1.5 rounded-full bg-emerald-500 animate-pulse"] ""
      span_ [class_ "text-sm tracking-[0.3em] tabular-nums"] (toHtml t)
      span_ [class_ "text-[10px] uppercase tracking-[0.3em]"] "BNE · ADMIN"

    header_ [class_ "px-6 py-6 border-b border-t border-zinc-200 flex flex-col items-center gap-2 text-center"] $ do
      div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-zinc-500"] "game state"
      div_ [class_ [i|text-4xl font-black tracking-wider text-#{stateColor}-600|]] (toHtml stateLabel)

    div_ [class_ "px-6 py-6 border-b border-zinc-200 flex flex-row items-center justify-center gap-10 flex-wrap"] $ do
      div_ [class_ "flex flex-col items-center gap-3"] $ do
        div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-zinc-500"] "scan to join"
        div_ [class_ "w-64 h-64 bg-white p-2 [&>svg]:w-full [&>svg]:h-full"] $
          toHtmlRaw qrCode
      div_ [class_ "flex flex-col items-center gap-3"] $ do
        div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-zinc-500"] "or visit"
        div_ [class_ "text-7xl sm:text-8xl font-black tracking-wider text-zinc-900"] "aorb.lol"

    let playersLabel n = show n <> (if n == 1 then " PLAYER" else " PLAYERS")
    div_ [class_ "grid grid-cols-2 divide-x divide-zinc-200 border-b border-zinc-200"] $ do
      div_ [class_ "p-6 text-center"] $ do
        div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-amber-700/70"] "team a"
        div_ [class_ "text-6xl font-black text-amber-600 tabular-nums leading-none mt-2"] (toHtml $ show a)
        div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-amber-700/70 tabular-nums mt-3"] (toHtml $ playersLabel nrA)
      div_ [class_ "p-6 text-center"] $ do
        div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-cyan-700/70"] "team b"
        div_ [class_ "text-6xl font-black text-cyan-600 tabular-nums leading-none mt-2"] (toHtml $ show b)
        div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-cyan-700/70 tabular-nums mt-3"] (toHtml $ playersLabel nrB)

    div_ [class_ "px-6 py-5 border-b border-zinc-200"] $ do
      div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-zinc-500 text-center mb-2 tabular-nums"] $
        toHtml $
          "tug of war · " <> show g
      div_ [class_ "h-5 flex bg-zinc-100 rounded-full overflow-hidden border border-zinc-200"] $ do
        div_
          [ class_ "bg-amber-500 transition-[width] duration-300 ease-out"
          , style_ [i|width: #{100 - g}%|]
          ]
          mempty
        div_
          [ class_ "bg-cyan-500 transition-[width] duration-300 ease-out"
          , style_ [i|width: #{g}%|]
          ]
          mempty

    div_ [class_ "px-6 py-4 border-b border-zinc-200"] $ do
      div_ [class_ "flex items-center justify-between mb-2"] $ do
        div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-zinc-500"] "live mashes"
        div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-zinc-400 tabular-nums"] $
          toHtml $
            "last " <> show (Prelude.length feed)
      case feed of
        [] ->
          div_ [class_ "text-zinc-300 text-xs text-center py-6 italic tracking-widest uppercase"] "no activity"
        _ ->
          ul_ [class_ "space-y-1 max-h-72 overflow-y-auto pr-1"] $
            forM_ feed $ \evt ->
              let (color, label) = teamStyle (mashTeam evt)
                  shortId = Data.Text.take 8 (UUID.toText (mashPlayer evt))
                  arrow = case mashTeam evt of TeamA -> "←" :: Text; TeamB -> "→"
               in li_
                    [ id_ [i|mash-#{mashSeq evt}|]
                    , makeAttributes "data-team" (pack (show (mashTeam evt)))
                    , class_ [i|flex items-center gap-3 px-3 py-2 bg-#{color}-50 border-l-4 border-#{color}-500 rounded text-sm tabular-nums|]
                    , style_ "animation: mashFlash 600ms ease-out both"
                    ]
                    $ do
                      span_ [class_ "text-zinc-400 text-[11px] tracking-wider"] (toHtml $ mashTime evt)
                      span_ [class_ [i|font-black text-#{color}-700 w-16|]] (toHtml label)
                      span_ [class_ "text-zinc-400 text-[11px] flex-1 truncate"] (toHtml shortId)
                      span_ [class_ [i|text-#{color}-600 font-bold|]] (toHtml arrow)
                      span_ [class_ "text-zinc-700 font-bold w-10 text-right"] (toHtml $ show (mashPos evt))

    div_ [class_ "flex-1 flex flex-col items-center justify-center p-6 gap-4"] $ do
      div_ [class_ "text-[10px] uppercase tracking-[0.3em] text-zinc-500"] "god mode"
      div_ [class_ "grid grid-cols-3 gap-3 w-full max-w-2xl"] $ do
        button_
          [ makeAttributes "data-on:click" "@post('/start')"
          , class_ "py-6 bg-emerald-500 hover:bg-emerald-600 active:bg-emerald-700 active:scale-[0.97] text-white text-2xl font-black tracking-widest rounded-2xl shadow-[0_10px_30px_-10px] shadow-emerald-500/50 transition-transform"
          ]
          "START"
        button_
          [ makeAttributes "data-on:click" "@post('/reset')"
          , class_ "py-6 bg-zinc-500 hover:bg-zinc-600 active:bg-zinc-700 active:scale-[0.97] text-white text-2xl font-black tracking-widest rounded-2xl shadow-[0_10px_30px_-10px] shadow-zinc-500/50 transition-transform"
          ]
          "RESET"
        button_
          [ makeAttributes "data-on:click" "@post('/terminate')"
          , class_ "py-6 bg-rose-500 hover:bg-rose-600 active:bg-rose-700 active:scale-[0.97] text-white text-2xl font-black tracking-widest rounded-2xl shadow-[0_10px_30px_-10px] shadow-rose-500/50 transition-transform"
          ]
          "TERMINATE"

handlePlayer :: (Wai.Response -> IO a) -> IO a
handlePlayer respond = respond $ Wai.responseLBS HTTP.status200 [("Content-Type", "text/html")] (renderBS playerPage)

handleHey :: AppState -> (Wai.Response -> IO a) -> IO a
handleHey state respond = respond $ sseResponse nullLogger $ \gen -> do
  -- Consider this a new player.
  playerId <- UUID.nextRandom
  coin <- Random.randomIO

  -- Distribute players randomly but try to maintain balance.
  let pid = PlayerId playerId
  team <- atomically $ do
    nrA <- HashMap.size <$> readTVar (appTeamA state)
    nrB <- HashMap.size <$> readTVar (appTeamB state)
    let t = case compare nrA nrB of
          LT -> TeamA
          GT -> TeamB
          EQ -> bool TeamA TeamB coin
        tvar = case t of
          TeamA -> appTeamA state
          TeamB -> appTeamB state
    modifyTVar tvar (HashMap.insert pid ())
    pure t

  let teamTVar = case team of
        TeamA -> appTeamA state
        TeamB -> appTeamB state

  snap0 <- atomically $ readPlayerSnapshot state

  -- Each player gets a unique endpoint to post into
  let post = [i|@post('/mash/#{team}/#{playerId}')|] :: Text

  let (teamColor, teamLabel) = teamStyle team

  -- Pre-computed once per player so the morph preserves the same nodes
  -- across re-renders and the CSS animations don't restart on every tick.
  confettiPieces <- replicateM 24 $ do
    left <- Random.randomRIO (0, 100 :: Int)
    delay <- Random.randomRIO (0, 4000 :: Int)
    duration <- Random.randomRIO (3500, 6000 :: Int)
    size <- Random.randomRIO (32, 72 :: Int)
    pure (left, delay, duration, size)

  let ctx =
        PlayerCtx
          { pcTeam = team
          , pcLabel = teamLabel
          , pcColor = teamColor
          , pcPost = post
          , pcPlayerId = playerId
          , pcConfetti = confettiPieces
          }

  let loop old = do
        let html = renderPlayerView ctx old
        let pe = (patchElements html){peSelector = Just "#player-main"}
        sendPatchElements gen pe

        delay <- registerDelay 1_000_000

        next <- atomically $ do
          next <- readPlayerSnapshot state
          timedOut <- readTVar delay
          unless (timedOut || next /= old) retry
          return next

        loop next
   in loop snap0 `finally` atomically (modifyTVar teamTVar (HashMap.delete pid))

handleMash :: AppState -> (Wai.Response -> IO a) -> Text -> Text -> IO a
handleMash state respond teamRaw playerIdRaw = do
  let team' :: Maybe Team
      team' = readMaybe $ unpack teamRaw

      playerId' :: Maybe PlayerId
      playerId' = PlayerId <$> UUID.fromText playerIdRaw

  case (team', playerId') of
    (Nothing, _) -> respond $ Wai.responseLBS HTTP.status400 [("Content-Type", "text/html")] mempty -- invalid team
    (_, Nothing) -> respond $ Wai.responseLBS HTTP.status400 [("Content-Type", "text/html")] mempty -- invalid UUID
    (Just team, Just (PlayerId playerUuid)) -> do
      nowUtc <- getCurrentTime
      let nowText =
            pack $
              formatTime defaultTimeLocale "%H:%M:%S%3Q" $
                utcToLocalTime brisbaneTZ nowUtc
      atomically $ do
        gs <- readTVar $ appGameState state
        case gs of
          Running -> do
            let (clicksTVar, delta) = case team of
                  TeamA -> (appClicksTeamA state, -1)
                  TeamB -> (appClicksTeamB state, 1)
            modifyTVar clicksTVar (+ 1)
            modifyTVar (appGlobal state) $ \g -> max 0 (min 100 (g + delta))
            g' <- readTVar (appGlobal state)
            case g' of
              0 -> writeTVar (appGameState state) (Finished TeamA)
              100 -> writeTVar (appGameState state) (Finished TeamB)
              _ -> pure ()

            n <- readTVar $ appMashSeq state
            writeTVar (appMashSeq state) (n + 1)
            let evt = MashEvent n nowText team playerUuid g'
            modifyTVar (appMashFeed state) (\xs -> Prelude.take 30 (evt : xs))
          _ -> pure ()

      respond $ Wai.responseLBS HTTP.status200 [("Content-Type", "text/html")] mempty

publicApp :: AppState -> Wai.Application
publicApp state req respond = case (Wai.requestMethod req, Wai.pathInfo req) of
  ("GET", []) -> handlePlayer respond
  ("GET", ["hey"]) -> handleHey state respond
  ("POST", ["mash", team, playerId]) -> handleMash state respond team playerId
  _ -> respond $ Wai.responseLBS HTTP.status404 [] "Not Found"

handleAdminPage :: AppState -> Wai.Request -> (Wai.Response -> IO a) -> IO a
handleAdminPage _state _req respond = do
  respond $ Wai.responseLBS HTTP.status200 [("Content-Type", "text/html")] (renderBS adminPage)

handleAdminStream :: AppState -> Wai.Request -> (Wai.Response -> IO a) -> IO a
handleAdminStream state _req respond = respond $ sseResponse nullLogger $ \gen -> do
  let go old = do
        let html = renderAdminView (appQrCode state) old
        let pe = (patchElements html){peSelector = Just "#admin-main"}
        sendPatchElements gen pe

        delay <- registerDelay 1_000_000

        next <- atomically $ do
          next <- readAdminSnapshot state
          timedOut <- readTVar delay
          unless (timedOut || next /= old) retry
          return next

        go next

  snap0 <- atomically $ readAdminSnapshot state
  go snap0

handleAdminReset :: AppState -> Wai.Request -> (Wai.Response -> IO a) -> IO a
handleAdminReset state _req respond = do
  atomically $ do
    writeTVar (appGameState state) Lobby
    writeTVar (appGlobal state) 50
    writeTVar (appClicksTeamA state) 0
    writeTVar (appClicksTeamB state) 0
    writeTVar (appMashFeed state) []
  respond $ Wai.responseLBS HTTP.status200 [("Content-Type", "text/plain")] "ok"

handleAdminStart :: AppState -> Wai.Request -> (Wai.Response -> IO a) -> IO a
handleAdminStart state _req respond = do
  atomically $ do
    writeTVar (appGameState state) Running
    writeTVar (appGlobal state) 50
    writeTVar (appClicksTeamA state) 0
    writeTVar (appClicksTeamB state) 0
    writeTVar (appMashFeed state) []
  respond $ Wai.responseLBS HTTP.status200 [("Content-Type", "text/plain")] "ok"

handleAdminTerminate :: AppState -> Wai.Request -> (Wai.Response -> IO a) -> IO a
handleAdminTerminate state _req respond = do
  g <- readTVarIO (appGlobal state)
  winner <- case compare g 50 of
    LT -> pure TeamA
    GT -> pure TeamB
    EQ -> bool TeamA TeamB <$> Random.randomIO
  atomically $ writeTVar (appGameState state) (Finished winner)
  respond $ Wai.responseLBS HTTP.status200 [("Content-Type", "text/plain")] "ok"

adminApp :: AppState -> Wai.Application
adminApp state req respond = case (Wai.requestMethod req, Wai.pathInfo req) of
  ("GET", ["admin"]) -> handleAdminPage state req respond
  ("GET", ["admin", "stream"]) -> handleAdminStream state req respond
  ("POST", ["reset"]) -> handleAdminReset state req respond
  ("POST", ["start"]) -> handleAdminStart state req respond
  ("POST", ["terminate"]) -> handleAdminTerminate state req respond
  _ -> respond $ Wai.responseLBS HTTP.status404 [] "Not Found"

-- Single-listener mode: serve both public and admin routes from one
-- interface. Fine for local dev; for any deployment that exposes the
-- public side beyond loopback, prefer --admin-host to put admin on a
-- separate network interface.
combinedApp :: AppState -> Wai.Application
combinedApp state req respond = case (Wai.requestMethod req, Wai.pathInfo req) of
  ("GET", []) -> handlePlayer respond
  ("GET", ["hey"]) -> handleHey state respond
  ("POST", ["mash", team, playerId]) -> handleMash state respond team playerId
  ("GET", ["admin"]) -> handleAdminPage state req respond
  ("GET", ["admin", "stream"]) -> handleAdminStream state req respond
  ("POST", ["reset"]) -> handleAdminReset state req respond
  ("POST", ["start"]) -> handleAdminStart state req respond
  ("POST", ["terminate"]) -> handleAdminTerminate state req respond
  _ -> respond $ Wai.responseLBS HTTP.status404 [] "Not Found"

data Args = Args
  { argPort :: !Int
  , argAdminHost :: !(Maybe String)
  }

parseArgs :: [String] -> Either String Args
parseArgs = go (Args 8080 Nothing)
 where
  go a [] = Right a
  go a ("--port" : v : rest) = case readMaybe v of
    Just p -> go a{argPort = p} rest
    Nothing -> Left $ "invalid port: " <> v
  go a ("--admin-host" : v : rest) = go a{argAdminHost = Just v} rest
  go _ (x : _) = Left $ "unknown argument: " <> x

usage :: String
usage = "usage: aorb-game-hs [--port PORT] [--admin-host HOST]"

brisbaneTZ :: TimeZone
brisbaneTZ = TimeZone (10 * 60) False "AEST"

readBrisbaneTime :: IO Text
readBrisbaneTime = do
  utc <- getCurrentTime
  let local = utcToLocalTime brisbaneTZ utc
  pure $ pack $ formatTime defaultTimeLocale "%H:%M:%S" local

brisbaneTicker :: TVar Text -> IO ()
brisbaneTicker t = forever $ do
  s <- readBrisbaneTime
  atomically $ do
    cur <- readTVar t
    when (cur /= s) (writeTVar t s)
  threadDelay 200_000

main :: IO ()
main = do
  rawArgs <- Env.getArgs
  args <- case parseArgs rawArgs of
    Right a -> pure a
    Left err -> die (err <> "\n" <> usage)

  let port = argPort args

  teamA <- newTVarIO HashMap.empty
  teamB <- newTVarIO HashMap.empty
  globalInt <- newTVarIO 50

  clicksA <- newTVarIO 0
  clicksB <- newTVarIO 0

  brisbaneTime <- newTVarIO =<< readBrisbaneTime
  gameState <- newTVarIO Lobby

  mashFeed <- newTVarIO []
  mashSeq <- newTVarIO 0

  qrCode <- TIO.readFile "qrcode.svg"

  let state = AppState teamA teamB globalInt clicksA clicksB brisbaneTime gameState mashFeed mashSeq qrCode

  putStrLn $ "http://localhost:" <> show port

  -- Public listener always binds to loopback. With no --admin-host, the
  -- same listener also serves /admin (single-process local dev). With
  -- --admin-host, the admin routes move to a second listener on that
  -- interface so a reverse proxy in front of loopback can't reach them.
  let publicSettings =
        Warp.setPort port $
          Warp.setHost "127.0.0.1" Warp.defaultSettings

  Async.withAsync (brisbaneTicker brisbaneTime) $ \b -> do
    Async.link b
    case argAdminHost args of
      Nothing ->
        Warp.runSettings publicSettings (combinedApp state)
      Just adminHost -> do
        let adminSettings =
              Warp.setPort port $
                Warp.setHost (fromString adminHost) Warp.defaultSettings
        Async.concurrently_
          (Warp.runSettings publicSettings $ publicApp state)
          (Warp.runSettings adminSettings $ adminApp state)
