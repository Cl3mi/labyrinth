import json
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(__file__))
import lobby
from lobby import LobbyEntry


def raw(*entries):
    return json.dumps(list(entries)).encode()


def e(name, uri, status="LOBBY", players=0):
    return {"name": name, "uri": uri, "status": status, "currentPlayerCount": players,
            "id": "x", "maxPlayers": 6}


class LobbyTest(unittest.TestCase):
    def view(self, entries):
        return lobby.view(entries, "Team02 Prod #", "1.2.3.4", 9082, 3)

    def test_match_requires_name_and_uri(self):
        entries = lobby.parse_servers(raw(
            e("Team02 Prod #1", "ws://1.2.3.4:9082", "IN_GAME", 2),
            e("Team02 Prod #2", "ws://6.6.6.6:9083"),      # right name, foreign uri
            e("Other #3", "ws://1.2.3.4:9084")))           # right uri, other name
        v = self.view(entries)
        self.assertEqual(v[1], lobby.LobbyView("IN_GAME", 2, 1))
        self.assertEqual(v[2], lobby.LobbyView(None, 0, 0))
        self.assertEqual(v[3], lobby.LobbyView(None, 0, 0))

    def test_busiest_of_duplicates_wins(self):
        entries = [LobbyEntry("Team02 Prod #1", "ws://1.2.3.4:9082", "LOBBY", 0),
                   LobbyEntry("Team02 Prod #1", "ws://1.2.3.4:9082", "IN_GAME", 1),
                   LobbyEntry("Team02 Prod #1", "ws://1.2.3.4:9082", "LOBBY", 3),
                   LobbyEntry("Team02 Prod #2", "ws://1.2.3.4:9083", "LOBBY", 1),
                   LobbyEntry("Team02 Prod #2", "ws://1.2.3.4:9083", "FINISHED", 1)]
        v = self.view(entries)
        self.assertEqual(v[1], lobby.LobbyView("LOBBY", 3, 3))
        self.assertEqual(v[2], lobby.LobbyView("FINISHED", 1, 2))

    def test_stage1_names_ignored(self):
        entries = lobby.parse_servers(raw(e("Team02 Cloud / Autoscale #1", "ws://1.2.3.4:9082", "IN_GAME", 4)))
        self.assertEqual(self.view(entries)[1].matches, 0)
        self.assertEqual(lobby.foreign_entries(entries, "Team02 Prod #", "1.2.3.4", 9082, 3), 0)

    def test_malformed_json_is_none(self):
        for bad in (b"", b"{not json", b'{"a": 1}', b'"str"', b"[" * 100000):
            self.assertIsNone(lobby.parse_servers(bad))
        self.assertEqual(lobby.parse_servers(b"[]"), [])
        # items without usable fields are skipped, not fatal
        got = lobby.parse_servers(raw(5, {"name": "n"}, e("a", "ws://h:1", "LOBBY", 1)))
        self.assertEqual(got, [LobbyEntry("a", "ws://h:1", "LOBBY", 1)])

    def test_counts_outside_0_to_1000_are_malformed(self):
        huge = b'[{"name": "Team02 Prod #1", "uri": "ws://1.2.3.4:9082", "status": "LOBBY", "currentPlayerCount": ' \
            + b"9" * 4001 + b', "maxPlayers": 6}]'
        self.assertEqual(lobby.parse_servers(huge), [])
        for players, max_players in ((-1, 6), (1001, 6), (2, -3), (2, 10 ** 30), (2, "6")):
            got = lobby.parse_servers(raw({**e("Team02 Prod #1", "ws://1.2.3.4:9082"),
                                           "currentPlayerCount": players, "maxPlayers": max_players}))
            self.assertEqual(got, [], (players, max_players))
        # the bounds themselves are fine, and maxPlayers is optional
        ok = {**e("Team02 Prod #1", "ws://1.2.3.4:9082", players=1000)}
        del ok["maxPlayers"]
        self.assertEqual(lobby.parse_servers(raw(ok, e("a", "ws://h:1", players=0))),
                         [LobbyEntry("Team02 Prod #1", "ws://1.2.3.4:9082", "LOBBY", 1000),
                          LobbyEntry("a", "ws://h:1", "LOBBY", 0)])

    def test_foreign_entry_counted(self):
        entries = [LobbyEntry("Team02 Prod #1", "ws://1.2.3.4:9082", "LOBBY", 0),
                   LobbyEntry("Team02 Prod #1", "ws://6.6.6.6:9082", "LOBBY", 0),
                   LobbyEntry("Team02 Prod #2", "ws://1.2.3.4:9999", "LOBBY", 0),
                   LobbyEntry("Someone #1", "ws://6.6.6.6:9082", "LOBBY", 0)]
        self.assertEqual(lobby.foreign_entries(entries, "Team02 Prod #", "1.2.3.4", 9082, 3), 2)


if __name__ == "__main__":
    unittest.main()
