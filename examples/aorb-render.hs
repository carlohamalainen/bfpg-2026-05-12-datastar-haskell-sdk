let post = [i|@post('/mash/#{team}/#{playerId}')|] :: Text

button_
  [ makeAttributes "data-on:click" post
  , class_ [i|bg-#{teamColor}-500 ...|]
  ]
  "MASH"

-- A Team A player receives, on the wire:
--   <button data-on:click="@post('/mash/TeamA/3a1f...')"
--           class="bg-amber-500 ...">MASH</button>
--
-- A Team B player receives:
--   <button data-on:click="@post('/mash/TeamB/8c2d...')"
--           class="bg-cyan-500 ...">MASH</button>
