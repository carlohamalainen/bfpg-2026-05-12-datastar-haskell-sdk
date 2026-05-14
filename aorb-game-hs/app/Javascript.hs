-- Inline JavaScript embedded into the served pages. Kept in one module so the
-- crusty bits don't clutter the rendering / wiring code in Main.
module Javascript
  ( reloadOnSilenceScript
  , audioScript
  , musicScript
  , musicWatcherScript
  , adminMashSoundScript
  ) where

import Data.Text (Text)

-- Watchdog: if the main panel hasn't been mutated for 5 seconds, reload the
-- page. Server sends a time-tick patch every second when healthy, so any longer
-- silence means the SSE stream is dead (typically: server restarted).
reloadOnSilenceScript :: Text
reloadOnSilenceScript =
  mconcat
    [ "addEventListener('DOMContentLoaded',()=>{"
    , "let last=Date.now();let probing=false;"
    , "new MutationObserver(()=>{last=Date.now();}).observe(document.body,{childList:true,subtree:true,characterData:true,attributes:true});"
    , "setInterval(()=>{"
    , "if(probing||Date.now()-last<=5000)return;"
    , "probing=true;"
    , "fetch(location.href,{cache:'no-store'}).then(r=>{if(r.ok)location.reload();}).catch(()=>{}).finally(()=>{probing=false;});"
    , "},2000);"
    , "});"
    ]

-- Lazy-init Web Audio. AudioContext must be unlocked by a user gesture
-- (browser autoplay policy), so we resume it on every pointerdown. ding()
-- silently no-ops until the context is running.
audioScript :: Text
audioScript =
  mconcat
    [ "let _actx=null;"
    , "function _getCtx(){if(!_actx){_actx=new(window.AudioContext||window.webkitAudioContext)();}"
    , "if(_actx.state==='suspended')_actx.resume();return _actx;}"
    , "addEventListener('pointerdown',_getCtx);"
    , "function ding(freq,durMs,vol){"
    , "const ctx=_getCtx();if(ctx.state!=='running')return;"
    , "vol=vol||0.2;const t=ctx.currentTime;const dur=durMs/1000;"
    , "const osc=ctx.createOscillator();const g=ctx.createGain();"
    , "osc.type='sine';osc.frequency.value=freq;"
    , "g.gain.setValueAtTime(0.0001,t);"
    , "g.gain.exponentialRampToValueAtTime(vol,t+0.005);"
    , "g.gain.exponentialRampToValueAtTime(0.0001,t+dur);"
    , "osc.connect(g).connect(ctx.destination);"
    , "osc.start(t);osc.stop(t+dur);"
    , "}"
    ]

-- Synthesized music engine. All voices use Web Audio oscillators with
-- exponential gain envelopes, scheduled against ctx.currentTime so timing
-- doesn't drift. switchMusic(state) starts/stops loops and fires stingers.
musicScript :: Text
musicScript =
  mconcat
    [ "function _note(f,when,dur,vol,type){"
    , "const ctx=_getCtx();const o=ctx.createOscillator();const g=ctx.createGain();"
    , "o.type=type||'sine';o.frequency.value=f;"
    , "g.gain.setValueAtTime(0.0001,when);"
    , "g.gain.exponentialRampToValueAtTime(vol,when+0.01);"
    , "g.gain.exponentialRampToValueAtTime(0.0001,when+dur);"
    , "o.connect(g).connect(ctx.destination);o.start(when);o.stop(when+dur+0.05);"
    , "}"
    , "let _music={stop:null,name:null};"
    , "function _loop(stepFn,stepSec,lookahead){"
    , -- Return null (not a no-op fn) so _ensureMusic's `!_music.stop` check
      -- can detect "music wanted but couldn't start yet" and retry post-unlock.
      "const ctx=_getCtx();if(ctx.state!=='running')return null;"
    , "let stopped=false;let next=ctx.currentTime+0.05;let step=0;"
    , "function tick(){if(stopped)return;while(next<ctx.currentTime+lookahead){stepFn(step,next);next+=stepSec;step++;}}"
    , "const id=setInterval(tick,80);tick();"
    , "return()=>{stopped=true;clearInterval(id);};"
    , "}"
    , "function _playLobby(){"
    , -- Cmaj7, Fmaj7, G7, Cmaj7 — arpeggio up then down per chord
      "const chords=[[261.63,329.63,392.00,493.88],[349.23,440.00,523.25,659.25],"
    , "[392.00,493.88,587.33,698.46],[261.63,329.63,392.00,493.88]];"
    , "return _loop((s,t)=>{"
    , "const ch=chords[Math.floor(s/8)%4];"
    , "const ni=s%8;const idx=ni<4?ni:7-ni;"
    , "_note(ch[idx],t,0.45,0.06,'sine');"
    , "if(s%8===0)_note(ch[0]/2,t,1.6,0.05,'sine');"
    , "},0.42,0.4);"
    , "}"
    , "let _danger=false;"
    , "function _playRunning(){"
    , -- A-section (safe): A minor driving ostinato — bass A2/E2 + melody A4 C5 E5 C5 D5 C5 B4 A4
      "const bassA=[110,0,110,0,82.41,0,110,0];"
    , "const melA=[440,523.25,659.25,523.25,587.33,523.25,493.88,440];"
    , -- B-section (danger): pounding A2 + chromatic descent E5->A4 + E6 tremolo
      "const bassB=[110,110,110,110,110,110,110,110];"
    , "const melB=[659.25,622.25,587.33,554.37,523.25,493.88,466.16,440];"
    , "return _loop((s,t)=>{"
    , "const i=s%8;"
    , "if(_danger){"
    , "_note(bassB[i],t,0.09,0.13,'sawtooth');"
    , "_note(melB[i],t,0.09,0.07,'square');"
    , "_note(1318.51,t,0.05,0.03,'square');" -- E6 tremolo (every 16th)
    , "if(i===0||i===4)_note(220,t,0.08,0.16,'square');" -- accented kicks
    , "}else{"
    , "if(bassA[i])_note(bassA[i],t,0.18,0.10,'sawtooth');"
    , "if(melA[i])_note(melA[i],t,0.16,0.05,'square');"
    , "if(i===0)_note(220,t,0.08,0.12,'square');"
    , "if(i===4)_note(220,t,0.08,0.10,'square');"
    , "}"
    , "},0.107,0.35);" -- 16th notes at ~140 BPM
    , "}"
    , "function _playStinger(){"
    , "const ctx=_getCtx();if(ctx.state!=='running')return;"
    , "const t=ctx.currentTime+0.05;"
    , -- I-V-I fanfare in C: C-E-G, G-B-D, C-E-G-C
      "[261.63,329.63,392.00].forEach(f=>_note(f,t,0.28,0.12,'square'));"
    , "[392.00,493.88,587.33].forEach(f=>_note(f,t+0.30,0.28,0.12,'square'));"
    , "[523.25,659.25,783.99,1046.50].forEach(f=>_note(f,t+0.60,1.20,0.15,'square'));"
    , "_note(130.81,t+0.60,1.20,0.10,'sawtooth');" -- bass C
    , "}"
    , "function switchMusic(name){"
    , "if(_music.name===name)return;"
    , "if(_music.stop){_music.stop();_music.stop=null;}"
    , "_music.name=name;"
    , "if(name==='Lobby')_music.stop=_playLobby();"
    , "else if(name==='Running')_music.stop=_playRunning();"
    , "else if(name==='FinishedA'||name==='FinishedB')_playStinger();"
    , "}"
    , -- If switchMusic ran before the AudioContext was unlocked, _playLobby/_playRunning
      -- returned a no-op stop fn. Retry once the context is actually running.
      "function _ensureMusic(){"
    , "if(_music.name==='Lobby'&&!_music.stop)_music.stop=_playLobby();"
    , "else if(_music.name==='Running'&&!_music.stop)_music.stop=_playRunning();"
    , "}"
    , "addEventListener('pointerdown',()=>{"
    , "const ctx=_getCtx();ctx.resume().then(_ensureMusic).catch(()=>{});"
    , "});"
    ]

-- Watch admin-main's data-state attribute and drive music transitions.
musicWatcherScript :: Text
musicWatcherScript =
  mconcat
    [ "addEventListener('DOMContentLoaded',()=>{"
    , "let last=null;"
    , "function check(){"
    , "const m=document.getElementById('admin-main');if(!m)return;"
    , "const s=m.getAttribute('data-state');"
    , "if(s!==last){last=s;switchMusic(s);}"
    , "_danger=(m.getAttribute('data-danger')==='1');"
    , "}"
    , "new MutationObserver(check).observe(document.body,{childList:true,subtree:true,attributes:true,attributeFilter:['data-state','data-danger']});"
    , "check();"
    , "});"
    ]

-- Admin-only: watch for new mash-N entries appearing in the feed and ding
-- per event. Pitch reflects team so the chaotic stream is also informative.
adminMashSoundScript :: Text
adminMashSoundScript =
  mconcat
    [ "addEventListener('DOMContentLoaded',()=>{"
    , "new MutationObserver(ms=>{"
    , "for(const m of ms){for(const n of m.addedNodes){"
    , "if(n.nodeType===1&&n.id&&n.id.startsWith('mash-')){"
    , "const team=n.getAttribute('data-team');"
    , "ding(team==='TeamA'?523:784,60,0.15);"
    , "}}}"
    , "}).observe(document.body,{childList:true,subtree:true});"
    , "});"
    ]
