-- All shared state lives in TVars (in-memory, transactional).
data AppState = AppState
  { appGlobal      :: TVar Int   -- 0..100, tug-of-war position
  , appClicksTeamA :: TVar Int
  , appClicksTeamB :: TVar Int
  }

-- The slice each SSE loop watches. Deriving Eq lets the
-- loop cheaply detect "nothing changed, keep blocking".
data Snapshot = Snapshot
  { sGlobal  :: !Int
  , sClicksA :: !Int
  , sClicksB :: !Int
  } deriving (Eq)

readSnapshot :: AppState -> STM Snapshot
readSnapshot s = Snapshot
  <$> readTVar (appGlobal s)
  <*> readTVar (appClicksTeamA s)
  <*> readTVar (appClicksTeamB s)

main = do
  state <- AppState
    <$> newTVarIO 50   -- start in the middle
    <*> newTVarIO 0
    <*> newTVarIO 0
  Warp.run 3000 (app state)
