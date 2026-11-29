# Fake lobby

A stand-in for the shared management server (`https://mgmt.dvl.spalx.dev`), used
by every local and CI test so that no test server ever registers in the lobby
other teams use. It speaks the same API (`GET/POST /servers`,
`PUT/DELETE /servers/{id}`, same JSON field names and status codes) and needs
only Python 3 (standard library).

## Start

    python3 tools/fake-lobby/fake_lobby.py --port 8080 --ttl 10

Point a game server at it with `MANAGEMENT_API_URL=http://localhost:8080`
(or `--management.api.url=http://localhost:8080`), then `curl localhost:8080/servers`.

## Flags

- `--port N` (default 8080), `--host H` (default 127.0.0.1)
- `--ttl S` (default 10): an entry disappears after S seconds without a `PUT`,
  like a server that stopped sending heartbeats.
- `--allow-inject`: enables `POST /_inject` with a JSON list of raw entries that
  `GET /servers` returns verbatim and that never expire. For tests that need
  lobby data that lies (spoofed, duplicate or malformed entries). Without the
  flag the endpoint answers 404.
- `--hang`: accept connections and never answer, to test how a game server
  behaves when the lobby stalls.

## Tests

    python3 -m unittest discover -s tools/fake-lobby
