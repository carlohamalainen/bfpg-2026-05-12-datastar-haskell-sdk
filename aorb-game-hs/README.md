# aorb-game-hs

A two-team tug-of-war button-mashing game. Players join from their phones,
get assigned to Team A or Team B, and mash a button to drag a shared bar
toward their side. First team to push the bar all the way wins.

Server-rendered HTML over SSE using [Lucid][lucid] and
[Datastar][datastar]; state lives in `TVar`s; one player snapshot per SSE
loop drives diff-based patches.

[lucid]: https://hackage.haskell.org/package/lucid2
[datastar]: https://data-star.dev/

## Run it

The binary expects a `qrcode.svg` in its working directory (the admin
page renders it for players to scan). A placeholder is included; regenerate
your own with `qr_code_svg_generator.html`.

```
cabal run aorb-game-hs
```

Single listener on `127.0.0.1:8080` serving everything — player view at
`/`, admin at `/admin`. This is the easy local-run path.

```
cabal run aorb-game-hs -- --port 12500
```

Same, on a different port.

```
cabal run aorb-game-hs -- --port 12500 --admin-host 100.101.189.73
```

Split mode: the public routes stay on loopback, the admin routes move to
a second listener bound to `--admin-host`. Use this any time the public
side is exposed beyond loopback (reverse proxy, public internet) so the
admin endpoints aren't reachable through the public hostname. The IP can
be a Tailscale address, a private LAN interface, or anything else the
operator can reach but the public proxy can't.

## Deploy

`deploy.yml` is an Ansible playbook that cross-compiles the binary in a
Linux Docker image, copies it to a remote host, installs a systemd unit,
and drops a Caddy site config. The unit invokes the binary with
`--port` and `--admin-host`. Adjust `app_port`, `admin_host`, and
`caddy_site` for your own host before running.
