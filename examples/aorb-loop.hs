-- One long-lived SSE stream per connected player.
handleHey state = sseResponse nullLogger $ \gen -> do
  let loop old = do
        let html = renderPlayerView old
        sendPatchElements gen $
          (patchElements html) { peSelector = Just "#player-main" }

        -- No polling!!!
        next <- atomically $ do
          next <- readSnapshot state
          when (next == old) retry -- block until some TVar changes!!!
          pure next

        loop next

  initial <- atomically (readSnapshot state)
  loop initial
