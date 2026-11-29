// k6 abuse test: sends input the server should not trust and records what happens.
// One connection per case, one case at a time (a single source address may open only
// a few connections per second). Cases:
//   invalid_json         a text frame that is not JSON, after CONNECT
//   unknown_type         valid JSON with a type no command has
//   missing_type         valid JSON without a type
//   oversized_1mb        a 1 MB text frame (a CONNECT with a very long name)
//   invalid_json_early   not JSON as the very first frame, before CONNECT
//
//   k6 run -e TARGET=127.0.0.1 -e PORT=9082 loadtest/k6/malformed.js
//
// The reaction of each case is printed as one line `malformed case=<name>
// outcome=<...> ...` and counted in malformed_outcomes{case,outcome}. The expected
// reaction is an ACTION_ERROR, or a close with code 1009 (message too big) for the
// oversized frame; what else happens is recorded, not judged. The run fails only if
// the server no longer serves a normal client afterwards (server_alive) on the same
// port. Check the container separately (docker ps, restart count).
//
// Environment (k6 -e KEY=VALUE):
//   TARGET   host name or address (default 127.0.0.1)
//   PORT     game port (default 9082)
//   SCHEME   ws or wss (default ws)
//   WS_PATH  WebSocket path (default /game)
//   WAIT_MS  how long to wait for a reaction to each case (default 3000)
//   SIZE     size of the oversized frame in bytes (default 1048576)
//
// Export the result with --summary-export out.json.

import ws from 'k6/ws';
import { sleep } from 'k6';
import { Counter, Rate } from 'k6/metrics';

const TARGET = __ENV.TARGET || '127.0.0.1';
const PORT = __ENV.PORT || '9082';
const SCHEME = __ENV.SCHEME || 'ws';
const WS_PATH = __ENV.WS_PATH || '/game';
const WAIT_MS = parseInt(__ENV.WAIT_MS || '3000', 10);
const SIZE = parseInt(__ENV.SIZE || '1048576', 10);
const URL = `${SCHEME}://${TARGET}:${PORT}${WS_PATH}`;

const outcomes = new Counter('malformed_outcomes');
const serverAlive = new Rate('server_alive');

export const options = {
  scenarios: {
    malformed: { executor: 'per-vu-iterations', vus: 1, iterations: 1, maxDuration: '5m' },
  },
  thresholds: {
    server_alive: ['rate==1'],
  },
};

function oversized() {
  const prefix = '{"type":"CONNECT","username":"';
  const suffix = '"}';
  return prefix + 'A'.repeat(Math.max(0, SIZE - prefix.length - suffix.length)) + suffix;
}

const CASES = [
  { name: 'invalid_json', connect: true, payload: () => '{"type": "PUSH_TILE", "rowOrColIndex": ' },
  { name: 'unknown_type', connect: true, payload: () => JSON.stringify({ type: 'NOT_A_COMMAND', x: 1 }) },
  { name: 'missing_type', connect: true, payload: () => JSON.stringify({ username: 'nobody' }) },
  { name: 'oversized_1mb', connect: true, payload: oversized },
  { name: 'invalid_json_early', connect: false, payload: () => 'this is not json' },
];

function runCase(c, index) {
  const name = `k6-malformed-${index}`;
  let reaction = 'no_reply';
  let detail = '';
  let closeCode = null;
  let acked = !c.connect;
  let sent = false;
  let t0 = 0;
  let error = '';
  let status = 0;
  let byClient = false;
  let closedByServer = false;
  try {
    const res = ws.connect(URL, {}, (socket) => {
      const fire = () => {
        sent = true;
        t0 = Date.now();
        socket.send(c.payload());
        socket.setTimeout(() => { byClient = true; socket.close(); }, WAIT_MS);
      };
      socket.on('open', () => {
        if (c.connect) socket.send(JSON.stringify({ type: 'CONNECT', username: name }));
        else fire();
      });
      socket.on('message', (data) => {
        let msg = {};
        try { msg = JSON.parse(data); } catch (e) { msg = { type: 'NOT_JSON' }; }
        if (!acked && msg.type === 'CONNECT_ACK') {
          acked = true;
          fire();
          return;
        }
        // SERVER_INFO and LOBBY_STATE are the server's own greeting, not a reaction
        if (sent && reaction === 'no_reply' && msg.type !== 'LOBBY_STATE' && msg.type !== 'SERVER_INFO') {
          reaction = msg.type || 'unknown_message';
          detail = msg.errorCode ? `${msg.errorCode}` : '';
          // keep the connection a moment: does the server close it after its answer?
          socket.setTimeout(() => { byClient = true; socket.close(); }, 500);
        }
      });
      socket.on('close', (code) => {
        closeCode = code;
        if (!byClient) closedByServer = true;
      });
      socket.on('error', (e) => { error = String(e && e.error ? e.error() : e); });
      socket.setTimeout(() => socket.close(), WAIT_MS * 3 + 3000);
    });
    status = res ? res.status : 0;
  } catch (e) {
    error = String(e);
  }
  const ms = sent ? Date.now() - t0 : 0;
  // a close by the server before any reply: its code is the reaction
  let outcome = reaction;
  if (reaction === 'no_reply' && sent && closedByServer) {
    outcome = `closed_${closeCode}`;
  } else if (!sent) {
    outcome = status === 101 ? 'no_connect_ack' : `handshake_${status}`;
  }
  outcomes.add(1, { case: c.name, outcome });
  console.log(`malformed case=${c.name} outcome=${outcome}${detail ? ` errorCode=${detail}` : ''} server_closed=${closedByServer}${closedByServer ? `(${closeCode})` : ''} after_ms=${ms}${error ? ` error=${error}` : ''}`);
}

function normalClient() {
  let ok = false;
  try {
    ws.connect(URL, {}, (socket) => {
      socket.on('open', () => socket.send(JSON.stringify({ type: 'CONNECT', username: 'k6-malformed-alive' })));
      socket.on('message', (data) => {
        const msg = JSON.parse(data);
        if (msg.type === 'CONNECT_ACK') {
          ok = true;
          socket.send(JSON.stringify({ type: 'DISCONNECT' }));
          socket.close();
        }
      });
      socket.setTimeout(() => socket.close(), 5000);
    });
  } catch (e) {
    ok = false;
  }
  serverAlive.add(ok);
  console.log(`malformed case=normal_client_afterwards outcome=${ok ? 'served' : 'NOT_SERVED'}`);
}

export default function () {
  CASES.forEach((c, i) => {
    runCase(c, i + 1);
    sleep(0.5);
  });
  normalClient();
}
