handleMash TeamA _playerId = atomically $
  modifyTVar (appGlobal state) (\g -> max 0 (g - 1))
handleMash TeamB _playerId = atomically $
  modifyTVar (appGlobal state) (\g -> min 100 (g + 1))
