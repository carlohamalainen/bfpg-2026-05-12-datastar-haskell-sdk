import Hypermedia.Datastar
import Network.Wai
import Network.Wai.Handler.Warp qualified as Warp
import Control.Concurrent (threadDelay)

app :: Application
app req respond =
  case (requestMethod req, pathInfo req) of
    ("GET", ["endpoint"]) -> do
      respond $ sseResponse nullLogger $ \gen -> do
        sendPatchElements gen (patchElements "<div id=\"hal\">Just a moment...</div>")
        threadDelay 1_000_000  -- 1 second
        sendPatchElements gen (patchElements "<div id=\"hal\">I’m sorry, Dave. I’m afraid I can’t do that.</div>")
    _ ->
      respond $ responseLBS status404 [] "Not found"

main :: IO ()
main = Warp.run 3000 app
