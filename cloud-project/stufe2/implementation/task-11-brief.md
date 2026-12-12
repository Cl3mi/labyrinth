### Task 11: Load and abuse tests

**Files:** Create `loadtest/k6/game.js`, `loadtest/k6/flood.js`, `loadtest/k6/malformed.js`, `loadtest/README.md`. Modify `tests/levels/full.sh` (`game.js GAMES=1` for 60 s; `tests/check.sh full` → PASS before the commit).

**Interfaces:**
- **`game.js`:** `-e TARGET -e PORTS -e GAMES -e PLAYERS -e DURATION -e ROTATIONS`.
  The turn logic follows DESIGN §3.1. `TOGGLE_AI` can't hand over the current turn,
  so it isn't used.
  - **Joining:** one VU = one player. It sends `CONNECT` with username
    `k6-<game>-<i>` and remembers `playerId` from `CONNECT_ACK`.
  - **Starting:** once `LOBBY_STATE` lists `PLAYERS` players, the first player
    (`isAdmin`) sends `START_GAME` with `boardSize: {rows: 7, cols: 7}`,
    `gameDurationInSeconds: DURATION` and `totalBonusCount: 0`.
  - **Own turn:** detected when `GAME_STATE_UPDATE.currentTurnInfo.currentPlayerId`
    equals the own `playerId` and `state == WAITING_FOR_PUSH`.
    1. `ROTATE_TILE` × `ROTATIONS`.
    2. `PUSH_TILE {rowOrColIndex: 1, direction: DOWN}`. Always the same push, so it
       is never the reverse of the previous one.
    3. Wait for `state == WAITING_FOR_MOVE`, then `MOVE_PAWN {targetCoordinates:
       <own currentPosition from players[].currentPosition>}`.
  - **Measurement:** trend `move_response_ms` = time from each of these commands to
    the next `GAME_STATE_UPDATE`.
  - **Fallback:** an `ACTION_ERROR` counts in `turn_errors`; the turn is then left to
    the 120 s timer.
  - Thresholds: `move_response_ms p(95)<200`, `ws_connecting p(95)<1000`, errors
    < 1 %. Summary JSON export.
  - `ROTATIONS` ramp = stress mode (P-04).
- **`flood.js`:** one source opens 200 connections to one port → expect ≤ the
  `inFlightReq` limit accepted, while other ports still serve a normal client.
- **`malformed.js`:** invalid JSON, unknown `type`, a 1 MB message → record what
  happens (expected: `ACTION_ERROR`, or close 1009 for oversized). The container
  stays up; anything else becomes a documented residual risk.

- [ ] **Step 1:** Run all three against the local stack. `game.js GAMES=2` passes its thresholds. Evidence `P-00`, `S-01`, `S-02`.
- [ ] **Step 2: Commit** `"k6 load, stress, flood and malformed-input tests"`

