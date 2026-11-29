// k6 load test: real, legal Labyrinth turns over WebSocket, measuring how fast the
// server answers each command (the move-response SLO, p95 < 200 ms).
//
//   k6 run -e TARGET=127.0.0.1 -e PORTS=9082,9083 -e GAMES=2 loadtest/k6/game.js
//
// One VU is one player. VU n plays player ((n-1) % PLAYERS)+1 of game
// floor((n-1) / PLAYERS)+1; game g uses PORTS[(g-1) % PORTS.length]. Every player
// connects as k6-<game>-<i>; the admin (the first to join) starts the game once the
// lobby lists PLAYERS players. Because the server ends a game only when someone is
// home with all treasures, the game runs until DURATION seconds have passed and
// every VU closes its own socket then.
//
// Turn of a player: ROTATE_TILE x ROTATIONS, PUSH_TILE (column 1, DOWN, always the
// same push so it is never the reverse of the previous one), then MOVE_PAWN onto the
// player's own position (a legal move that goes nowhere). Each command is timed
// until the next GAME_STATE_UPDATE it causes. An ACTION_ERROR counts in
// turn_errors; the player then leaves that turn to the server's turn timer.
//
// Environment (k6 -e KEY=VALUE):
//   TARGET     host name or address (default 127.0.0.1)
//   PORTS      comma separated game ports (default 9082,9083)
//   GAMES      number of games (default 2)
//   PLAYERS    players per game, 2..4 (default 2)
//   DURATION   seconds each game is played (default 60, max 3600)
//   ROTATIONS  ROTATE_TILE commands per turn (default 1); raise it to raise the
//              message rate (stress mode)
//   SCHEME     ws or wss (default ws)
//   WS_PATH    WebSocket path (default /game)
//   START_GAP_MS  pause between the VU starts, so a single source address stays
//              under the proxy's handshake rate (default 250)
//
// Export the result with: k6 run --summary-export out.json ...

import { WebSocket } from 'k6/experimental/websockets';
import { Trend, Counter, Rate } from 'k6/metrics';

const TARGET = __ENV.TARGET || '127.0.0.1';
const PORTS = (__ENV.PORTS || '9082,9083').split(',').map((p) => p.trim()).filter((p) => p);
const GAMES = parseInt(__ENV.GAMES || '2', 10);
const PLAYERS = parseInt(__ENV.PLAYERS || '2', 10);
const DURATION = parseInt(__ENV.DURATION || '60', 10);
const ROTATIONS = parseInt(__ENV.ROTATIONS || '1', 10);
const SCHEME = __ENV.SCHEME || 'ws';
const WS_PATH = __ENV.WS_PATH || '/game';
const START_GAP_MS = parseInt(__ENV.START_GAP_MS || '250', 10);

if (!(PLAYERS >= 2 && PLAYERS <= 4)) throw new Error(`PLAYERS must be 2..4, got ${PLAYERS}`);
if (!(GAMES >= 1)) throw new Error(`GAMES must be >= 1, got ${GAMES}`);
if (!(DURATION >= 5 && DURATION <= 3600)) throw new Error(`DURATION must be 5..3600 seconds, got ${DURATION}`);
if (!(ROTATIONS >= 0)) throw new Error(`ROTATIONS must be >= 0, got ${ROTATIONS}`);
if (PORTS.length === 0) throw new Error('PORTS is empty');

const moveResponse = new Trend('move_response_ms', true);
const turnsPlayed = new Counter('turns_played');
const turnErrors = new Counter('turn_errors');
const errorRate = new Rate('error_rate');

export const options = {
  scenarios: {
    games: {
      executor: 'per-vu-iterations',
      vus: GAMES * PLAYERS,
      iterations: 1,
      maxDuration: `${DURATION + 120}s`,
    },
  },
  thresholds: {
    move_response_ms: ['p(95)<200'],
    ws_connecting: ['p(95)<1000'],
    error_rate: ['rate<0.01'],
    turns_played: ['count>0'],
  },
};

function urlFor(game) {
  const port = PORTS[(game - 1) % PORTS.length];
  return `${SCHEME}://${TARGET}:${port}${WS_PATH}`;
}

export default function () {
  const vu = __VU - 1;
  const game = Math.floor(vu / PLAYERS) + 1;
  const index = (vu % PLAYERS) + 1;
  const name = `k6-${game}-${index}`;
  const url = urlFor(game);

  // Spread the handshakes: one source address may open only a few per second.
  const delay = vu * START_GAP_MS;

  return new Promise((resolve) => {
    let ws = null;
    let finished = false;
    let playerId = null;
    let started = false;
    let pushSent = false;
    let moveSent = false;
    let rotationsLeft = 0;
    let pending = null; // { at, kind } of the command waiting for its answer
    let myTurnOpen = false; // a turn of this player is in progress
    const stop = () => {
      if (finished) return;
      finished = true;
      try { ws.close(); } catch (e) { /* already closed */ }
    };

    const send = (msg, kind) => {
      pending = { at: Date.now(), kind };
      ws.send(JSON.stringify(msg));
    };

    const endTurn = () => {
      myTurnOpen = false;
      pushSent = false;
      moveSent = false;
      pending = null;
    };

    const failTurn = () => {
      turnErrors.add(1);
      errorRate.add(true);
      pending = null;
      // the turn now belongs to the server's turn timer; do not send anything else
      pushSent = true;
      moveSent = true;
      rotationsLeft = 0;
    };

    const nextCommand = (state) => {
      if (rotationsLeft > 0) {
        rotationsLeft--;
        send({ type: 'ROTATE_TILE' }, 'rotate');
      } else {
        pushSent = true;
        send({ type: 'PUSH_TILE', rowOrColIndex: 1, direction: 'DOWN' }, 'push');
      }
    };

    const onState = (state) => {
      const info = state.currentTurnInfo || {};
      const mine = info.currentPlayerId === playerId;
      if (pending) {
        moveResponse.add(Date.now() - pending.at);
        // a pushed or moved turn is a success once the server answered
        if (pending.kind === 'move') {
          turnsPlayed.add(1);
          errorRate.add(false);
        }
        pending = null;
      }
      if (!mine) {
        if (myTurnOpen) endTurn();
        return;
      }
      if (info.state === 'WAITING_FOR_PUSH') {
        if (!myTurnOpen) {
          myTurnOpen = true;
          rotationsLeft = ROTATIONS;
        }
        if (!pushSent && !pending) nextCommand(state);
      } else if (info.state === 'WAITING_FOR_MOVE' && myTurnOpen && !moveSent && !pending) {
        const me = (state.players || []).find((p) => p.playerInfo && p.playerInfo.id === playerId);
        if (!me || !me.currentPosition) {
          failTurn();
          return;
        }
        moveSent = true;
        send({ type: 'MOVE_PAWN', targetCoordinates: { row: me.currentPosition.row, column: me.currentPosition.column } }, 'move');
      }
    };

    const onMessage = (text) => {
      let msg;
      try {
        msg = JSON.parse(text);
      } catch (e) {
        return;
      }
      switch (msg.type) {
        case 'CONNECT_ACK':
          playerId = msg.playerId;
          break;
        case 'LOBBY_STATE': {
          const players = msg.players || [];
          const me = players.find((p) => p.id === playerId);
          if (!started && me && me.isAdmin && players.length >= PLAYERS) {
            started = true;
            ws.send(JSON.stringify({
              type: 'START_GAME',
              boardSize: { rows: 7, cols: 7 },
              treasureCardCount: 24,
              gameDurationInSeconds: DURATION,
              totalBonusCount: 0,
            }));
          }
          break;
        }
        case 'GAME_STARTED':
        case 'GAME_STATE_UPDATE':
          onState(msg);
          break;
        case 'ACTION_ERROR':
          if (pending || myTurnOpen) failTurn();
          else {
            turnErrors.add(1);
            errorRate.add(true);
          }
          break;
        case 'GAME_OVER':
          stop();
          break;
        default:
          break;
      }
    };

    setTimeout(() => {
      ws = new WebSocket(url);
      ws.onopen = () => {
        ws.send(JSON.stringify({ type: 'CONNECT', username: name }));
        // every VU stops DURATION seconds after the last one has joined
        setTimeout(stop, DURATION * 1000);
      };
      ws.onmessage = (e) => onMessage(e.data);
      ws.onerror = (e) => {
        console.error(`${name}: WebSocket error: ${e.error || e}`);
        turnErrors.add(1);
        errorRate.add(true);
      };
      ws.onclose = () => {
        finished = true;
        resolve();
      };
    }, delay);
  });
}
