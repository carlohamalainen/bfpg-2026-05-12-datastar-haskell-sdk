import asyncio
from quart import Quart
from datastar_py import ServerSentEventGenerator as SSE
from datastar_py.quart import datastar_response

app = Quart(__name__)

@app.route("/endpoint")
@datastar_response
async def endpoint():
    yield SSE.patch_elements('<div id="hal">Just a moment...</div>')
    await asyncio.sleep(1)
    yield SSE.patch_elements('<div id="hal">I’m sorry, Dave. I’m afraid I can’t do that.</div>')

if __name__ == "__main__":
    app.run(port=3000)
