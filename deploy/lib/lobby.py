"""Parsing and matching of the shared lobby's server list.

The lobby has no authentication: anyone can register entries with any name,
URI, status and player count. Everything here treats the data as untrusted
hints; callers must not use it to decide anything destructive.
"""
import json
from dataclasses import dataclass

_STATUS_RANK = {"IN_GAME": 2, "FINISHED": 1, "LOBBY": 0}


@dataclass(frozen=True)
class LobbyEntry:
    name: str
    uri: str
    status: str
    players: int


@dataclass(frozen=True)
class LobbyView:
    status: str | None
    players: int
    matches: int


def parse_servers(raw: bytes) -> list[LobbyEntry] | None:
    """Parse a `GET /servers` body. None if it is not a JSON list."""
    try:
        data = json.loads(raw)
    except (ValueError, UnicodeDecodeError, RecursionError):
        # RecursionError: deeply nested arrays ("[[[[..."), well inside the body limit
        return None
    if not isinstance(data, list):
        return None
    entries = []
    for item in data:
        if not isinstance(item, dict):
            continue
        name, uri = item.get("name"), item.get("uri")
        status, players = item.get("status"), item.get("currentPlayerCount")
        if (not isinstance(name, str) or not isinstance(uri, str) or not isinstance(status, str)
                or not isinstance(players, int) or isinstance(players, bool)):
            continue
        entries.append(LobbyEntry(name, uri, status, players))
    return entries


def _expected_uri(public_host: str, base_port: int, n: int) -> str:
    return f"ws://{public_host}:{base_port + n - 1}"


def view(entries, name_prefix: str, public_host: str, base_port: int, count: int) -> dict[int, LobbyView]:
    """Per instance 1..count: the busiest matching entry, plus how many matched."""
    result = {}
    for n in range(1, count + 1):
        name, uri = f"{name_prefix}{n}", _expected_uri(public_host, base_port, n)
        found = [e for e in entries if e.name == name and e.uri == uri]
        if not found:
            result[n] = LobbyView(None, 0, 0)
            continue
        best = max(found, key=lambda e: (e.players, _STATUS_RANK.get(e.status, -1)))
        result[n] = LobbyView(best.status, best.players, len(found))
    return result


def foreign_entries(entries, name_prefix: str, public_host: str, base_port: int, count: int) -> int:
    """Entries that carry one of our names but point somewhere else."""
    names = {f"{name_prefix}{n}": _expected_uri(public_host, base_port, n) for n in range(1, count + 1)}
    return sum(1 for e in entries if e.name in names and e.uri != names[e.name])
