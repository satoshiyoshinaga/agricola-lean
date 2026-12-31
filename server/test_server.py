"""E2E tests for Step 2-3A: Waiting Lobby, Invite URL, AuthZ, Reclaim, Wall-Clocks."""

from __future__ import annotations

import json
import sys
import threading
import time
import unittest
import urllib.error
import urllib.request
from pathlib import Path
from urllib.parse import parse_qs, urlparse

SERVER_DIR = Path(__file__).resolve().parent
if str(SERVER_DIR) not in sys.path:
    sys.path.insert(0, str(SERVER_DIR))

from app import AppState, BIN_PATH, LeanEngine, ReusableThreadingHTTPServer, make_handler


def _req(
    base_url: str,
    method: str,
    path: str,
    body: dict | None = None,
    uid: str = "host-1",
) -> tuple[int, dict]:
    data = json.dumps(body).encode("utf-8") if body is not None else None
    headers = {"X-Dev-Uid": uid}
    if data is not None:
        headers["Content-Type"] = "application/json"
    req = urllib.request.Request(f"{base_url}{path}", data=data, headers=headers, method=method)
    try:
        with urllib.request.urlopen(req, timeout=10) as resp:
            return resp.status, json.loads(resp.read().decode("utf-8"))
    except urllib.error.HTTPError as err:
        return err.code, json.loads(err.read().decode("utf-8"))


class ServerE2ETest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.engine = LeanEngine(BIN_PATH)
        cls.app = AppState(cls.engine, auth_mode="dev", storage_mode="memory")
        cls.server = ReusableThreadingHTTPServer(("127.0.0.1", 0), make_handler(cls.app))
        port = cls.server.server_address[1]
        cls.base_url = f"http://127.0.0.1:{port}"
        cls.thread = threading.Thread(target=cls.server.serve_forever, daemon=True)
        cls.thread.start()

    @classmethod
    def tearDownClass(cls) -> None:
        cls.server.shutdown()
        cls.server.server_close()
        cls.engine.close()

    def test_config_and_health(self) -> None:
        status, cfg = _req(self.base_url, "GET", "/api/config")
        self.assertEqual(status, 200)
        self.assertEqual(cfg["authMode"], "dev")
        self.assertEqual(cfg["storageMode"], "memory")

        status, health = _req(self.base_url, "GET", "/api/health")
        self.assertEqual(status, 200)
        self.assertTrue(health["ok"])
        self.assertEqual(health["cards"], 308)

    def test_group_invite_lobby_start_auth_reclaim_and_clock(self) -> None:
        # 1. Create waiting room (group 1-URL invite mode)
        status, created = _req(
            self.base_url,
            "POST",
            "/api/rooms",
            {
                "hostName": "ホスト",
                "seed": 42,
                "withCards": True,
                "useDraft": True,
                "clockMode": "realtime",
                "timeControl": {
                    "enabled": True,
                    "perPlayer": [{"initialSec": 600, "incrementSec": 10}] * 5,
                },
                "demoMode": False,
                "startImmediately": False,
            },
            uid="host-1",
        )
        self.assertEqual(status, 201)
        self.assertEqual(created["status"], "waiting")
        self.assertTrue(created["isHost"])
        room_id = created["roomId"]
        invite_url = created["inviteUrl"]
        invite_token = parse_qs(urlparse(invite_url).query)["invite"][0]

        # 2. Invalid invite token rejected
        status, _ = _req(self.base_url, "GET", f"/api/rooms/{room_id}?invite=wrong", uid="p2")
        self.assertEqual(status, 403)
        status, _ = _req(
            self.base_url,
            "POST",
            f"/api/rooms/{room_id}/join",
            {"inviteToken": "wrong", "name": "侵入者"},
            uid="p2",
        )
        self.assertEqual(status, 403)

        # 3. Four friends join; rename and leave/rejoin
        for i, uid in enumerate(["p2", "p3", "p4", "p5"], start=2):
            status, joined = _req(
                self.base_url,
                "POST",
                f"/api/rooms/{room_id}/join",
                {"inviteToken": invite_token, "name": f"友達{i}"},
                uid=uid,
            )
            self.assertEqual(status, 200)
            self.assertEqual(joined["mySlot"], i - 1)

        # Rename p5
        status, renamed = _req(
            self.base_url,
            "POST",
            f"/api/rooms/{room_id}/join",
            {"inviteToken": invite_token, "name": "友達5改"},
            uid="p5",
        )
        self.assertEqual(status, 200)
        self.assertEqual(renamed["lobbySlots"][4]["name"], "友達5改")

        # Leave and rejoin p5
        status, left = _req(self.base_url, "POST", f"/api/rooms/{room_id}/leave", {}, uid="p5")
        self.assertEqual(status, 200)
        self.assertIsNone(left["lobbySlots"][4]["uid"])

        # Non-host cannot start
        status, _ = _req(self.base_url, "POST", f"/api/rooms/{room_id}/start", {}, uid="p2")
        self.assertEqual(status, 403)

        # Host cannot start with 4/5 unless fillEmpty
        status, _ = _req(self.base_url, "POST", f"/api/rooms/{room_id}/start", {}, uid="host-1")
        self.assertEqual(status, 409)

        # Rejoin p5
        status, _ = _req(
            self.base_url,
            "POST",
            f"/api/rooms/{room_id}/join",
            {"inviteToken": invite_token, "name": "友達5戻"},
            uid="p5",
        )
        self.assertEqual(status, 200)

        # 4. Host starts the game
        status, started = _req(self.base_url, "POST", f"/api/rooms/{room_id}/start", {}, uid="host-1")
        self.assertEqual(status, 200)
        self.assertEqual(started["status"], "playing")
        self.assertEqual(started["phaseKind"], "draft")
        uid_by_seat = started["uidBySeat"]
        self.assertEqual(set(uid_by_seat), {"host-1", "p2", "p3", "p4", "p5"})

        # Host clock check: wall-clock ticks down
        t0 = started["clocks"][started["seat"]]["remainingMs"]
        time.sleep(0.08)
        status, after_tick = _req(self.base_url, "GET", f"/api/rooms/{room_id}", uid="host-1")
        self.assertEqual(status, 200)
        t1 = after_tick["clocks"][after_tick["seat"]]["remainingMs"]
        self.assertLess(t1, t0)

        # Cross-seat read/action forbidden
        p2_seat = uid_by_seat.index("p2")
        p3_seat = uid_by_seat.index("p3")
        status, _ = _req(self.base_url, "GET", f"/api/rooms/{room_id}?seat={p3_seat}", uid="p2")
        self.assertEqual(status, 403)

        status, p2_view = _req(self.base_url, "GET", f"/api/rooms/{room_id}", uid="p2")
        self.assertEqual(status, 200)
        self.assertEqual(p2_view["seat"], p2_seat)
        occ_id = p2_view["privateHand"]["draftOccPack"][0]
        min_id = p2_view["privateHand"]["draftMinorPack"][0]

        status, _ = _req(
            self.base_url,
            "POST",
            f"/api/rooms/{room_id}/action",
            {"action": {"draftPick": {"player": p3_seat, "occupation": occ_id, "minor": min_id}}},
            uid="p2",
        )
        self.assertEqual(status, 403)

        # Valid draft pick for p2
        status, picked = _req(
            self.base_url,
            "POST",
            f"/api/rooms/{room_id}/action",
            {"action": {"draftPick": {"player": p2_seat, "occupation": occ_id, "minor": min_id}}},
            uid="p2",
        )
        self.assertEqual(status, 200)
        self.assertTrue(picked["privateHand"]["draftPicked"])

        # 5. One-time reclaim token flow (simulate p2 switching from LINE WebView to Safari)
        status, _ = _req(
            self.base_url,
            "POST",
            f"/api/rooms/{room_id}/reclaim-token",
            {"seat": p2_seat},
            uid="p3",
        )
        self.assertEqual(status, 403)

        status, tok_res = _req(
            self.base_url,
            "POST",
            f"/api/rooms/{room_id}/reclaim-token",
            {"seat": p2_seat},
            uid="host-1",
        )
        self.assertEqual(status, 200)
        reclaim_tok = tok_res["reclaimToken"]

        # New device reclaims seat
        status, reclaimed = _req(
            self.base_url,
            "POST",
            f"/api/rooms/{room_id}/reclaim",
            {"reclaimToken": reclaim_tok},
            uid="p2-safari",
        )
        self.assertEqual(status, 200)
        self.assertEqual(reclaimed["seat"], p2_seat)

        # Old UID locked out, token reuse rejected, new UID works
        status, _ = _req(self.base_url, "GET", f"/api/rooms/{room_id}", uid="p2")
        self.assertEqual(status, 403)
        status, _ = _req(
            self.base_url,
            "POST",
            f"/api/rooms/{room_id}/reclaim",
            {"reclaimToken": reclaim_tok},
            uid="p2-other",
        )
        self.assertEqual(status, 403)
        status, ok_new = _req(self.base_url, "GET", f"/api/rooms/{room_id}", uid="p2-safari")
        self.assertEqual(status, 200)
        self.assertEqual(ok_new["seat"], p2_seat)


if __name__ == "__main__":
    unittest.main()
