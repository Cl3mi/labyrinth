// k6 abuse test: one source address opens CONNECTIONS WebSocket connections to one
// game port at once. The per-IP limit (Traefik inFlightReq, 5 per source address and
// router; a WebSocket stays in flight while it is open) must let at most LIMIT of
// them in, and a normal client on another game port (its own router, its own
// counter) must still be served meanwhile.
//
//   k6 run -e TARGET=127.0.0.1 -e PORT=9082 -e OTHER_PORT=9083 loadtest/k6/flood.js
//
// Environment (k6 -e KEY=VALUE):
//   TARGET       host name or address (default 127.0.0.1)
//   PORT         the flooded game port (default 9082)
//   OTHER_PORT   a second game port for the normal client (default 9083); `none`
//                skips that part where there is only one game port
//   CONNECTIONS  connections of the flood (default 200)
//   LIMIT        the per-IP limit that must hold (default 5)
//   HOLD         seconds an accepted connection is kept open (default 10)
//   SCHEME       ws or wss (default ws)
//   WS_PATH      WebSocket path (default /game)
//
// Everything counts from one source address, so on a laptop run it when nothing
// else talks to that game port. Export the result with --summary-export out.json.

import ws from 'k6/ws';
import { Counter, Rate } from 'k6/metrics';

const TARGET = __ENV.TARGET || '127.0.0.1';
const PORT = __ENV.PORT || '9082';
// OTHER_PORT=none skips the normal client (a deployment with a single game port)
const OTHER_PORT = __ENV.OTHER_PORT || '9083';
const WITH_NORMAL = OTHER_PORT !== 'none';
const CONNECTIONS = parseInt(__ENV.CONNECTIONS || '200', 10);
const LIMIT = parseInt(__ENV.LIMIT || '5', 10);
const HOLD = parseInt(__ENV.HOLD || '10', 10);
const SCHEME = __ENV.SCHEME || 'ws';
const WS_PATH = __ENV.WS_PATH || '/game';

const accepted = new Counter('flood_accepted');
const refused = new Counter('flood_refused');
const refused429 = new Counter('flood_refused_429');
const refusedOther = new Counter('flood_refused_other');
const normalServed = new Rate('normal_client_served');

const scenarios = {
  flood: {
    executor: 'per-vu-iterations',
    exec: 'flood',
    vus: CONNECTIONS,
    iterations: 1,
    maxDuration: `${HOLD + 60}s`,
  },
};
const thresholds = {
  // the flood port let something in (the target is right) but not more than the limit
  flood_accepted: [`count>=1`, `count<=${LIMIT}`],
};
if (WITH_NORMAL) {
  scenarios.normal = {
    executor: 'per-vu-iterations',
    exec: 'normal',
    vus: 1,
    iterations: 1,
    // starts while the flood connections are still open
    startTime: '3s',
    maxDuration: '60s',
  };
  thresholds.normal_client_served = ['rate==1'];
}

export const options = { scenarios, thresholds };

const url = (port) => `${SCHEME}://${TARGET}:${port}${WS_PATH}`;

export function flood() {
  let status = 0;
  try {
    const res = ws.connect(url(PORT), {}, (socket) => {
      socket.on('open', () => {
        accepted.add(1);
        socket.setTimeout(() => socket.close(), HOLD * 1000);
      });
      socket.on('error', () => {});
    });
    status = res ? res.status : 0;
  } catch (e) {
    // a refused handshake (429, 503 ...) can surface as an exception
    status = 0;
  }
  if (status !== 101) {
    refused.add(1);
    // 429 is Traefik's answer to a limit; anything else is a different refusal
    (status === 429 ? refused429 : refusedOther).add(1);
  }
}

export function normal() {
  let served = false;
  try {
    ws.connect(url(OTHER_PORT), {}, (socket) => {
      socket.on('open', () => socket.send(JSON.stringify({ type: 'CONNECT', username: 'k6-flood-ok' })));
      socket.on('message', (data) => {
        const msg = JSON.parse(data);
        if (msg.type === 'CONNECT_ACK') {
          served = true;
          socket.send(JSON.stringify({ type: 'DISCONNECT' }));
          socket.close();
        }
      });
      socket.setTimeout(() => socket.close(), 15000);
    });
  } catch (e) {
    served = false;
  }
  normalServed.add(served);
}
