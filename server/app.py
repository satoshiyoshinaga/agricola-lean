#!/usr/bin/env python3
"""HTTP/SSE server wrapping the Lean 4 `agricola stdio` engine.

Supports Step 2-3A:
- `AUTH_MODE=dev|firebase` (Host-only Google Auth + Friend Anonymous Auth)
- `STORAGE_MODE=memory|firestore` (3-tier public/hand/private Firestore layout)
- Group 1-URL invite + Waiting Lobby (`waiting` -> `playing` -> `finished`)
- One-time seat reclaim token flow (device/WebView switch recovery)
- Wall-clock epoch-ms timers surviving stateless Cloud Run scale-to-zero
- Private GCS card text loading via `GCS_CARD_DATA_URI` (local fallback)
"""

from __future__ import annotations

import argparse
import json
import os
import queue
import secrets
import signal
import subprocess
import sys
import threading
from http import HTTPStatus
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from typing import Any
from urllib.parse import parse_qs, urlparse

SERVER_DIR = Path(__file__).resolve().parent
if str(SERVER_DIR) not in sys.path:
    sys.path.insert(0, str(SERVER_DIR))

from auth import AuthError, AuthProvider, AuthUser
from cards import load_card_catalog
from cpu import advance_cpu_turns, make_cpu_uid
from store import (
    SEAT_COUNT,
    FirestoreRoomStore,
    MemoryRoomStore,
    RoomError,
    RoomRecord,
    create_room_store,
    extract_action_actor,
    extract_phase_info,
    find_seat_for_uid,
    find_slot_for_uid,
    init_internal_clocks,
    make_reclaim_token,
    now_ms,
    resolve_seat_for_user,
    view_for_user,
)

ROOT_DIR = SERVER_DIR.parent
BIN_PATH = ROOT_DIR / ".lake" / "build" / "bin" / "agricola"
WEB_DIST_DIR = ROOT_DIR / "web" / "dist"
WEB_DIR = ROOT_DIR / "web"

MIME_TYPES = {
    ".html": "text/html; charset=utf-8",
    ".js": "application/javascript; charset=utf-8",
    ".mjs": "application/javascript; charset=utf-8",
    ".css": "text/css; charset=utf-8",
    ".json": "application/json; charset=utf-8",
    ".webmanifest": "application/manifest+json; charset=utf-8",
    ".svg": "image/svg+xml",
    ".png": "image/png",
    ".jpg": "image/jpeg",
    ".webp": "image/webp",
    ".woff2": "font/woff2",
    ".ico": "image/x-icon",
}

TURN_ADVANCING_ACTIONS = {"draftPick", "placeWorker", "resolveChoice", "confirmFeeding"}


class LeanEngine:
    """Thread-safe wrapper around a persistent `agricola stdio` subprocess."""

    def __init__(self, bin_path: Path) -> None:
        self.bin_path = bin_path
        self._lock = threading.Lock()
        self._proc: subprocess.Popen[str] | None = None
        self._start()

    def _start(self) -> None:
        if not self.bin_path.exists():
            raise FileNotFoundError(
                f"Lean binary not found: {self.bin_path}\nRun `lake build` in {ROOT_DIR} first."
            )
        self._proc = subprocess.Popen(
            [str(self.bin_path), "stdio"],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            bufsize=1,
        )

    def request(self, payload: dict[str, Any]) -> dict[str, Any]:
        line = json.dumps(payload, ensure_ascii=False)
        with self._lock:
            if self._proc is None or self._proc.poll() is not None:
                self._start()
            assert self._proc is not None and self._proc.stdin and self._proc.stdout
            self._proc.stdin.write(line + "\n")
            self._proc.stdin.flush()
            resp_line = self._proc.stdout.readline()
            if not resp_line:
                stderr = self._proc.stderr.read() if self._proc.stderr else ""
                raise RuntimeError(f"Lean engine closed unexpectedly. stderr={stderr}")
            return json.loads(resp_line)

    def close(self) -> None:
        with self._lock:
            if self._proc is not None and self._proc.poll() is None:
                if self._proc.stdin:
                    self._proc.stdin.close()
                self._proc.terminate()
                try:
                    self._proc.wait(timeout=3)
                except subprocess.TimeoutExpired:
                    self._proc.kill()
            self._proc = None


def _load_firebase_web_config() -> dict[str, Any] | None:
    raw = os.environ.get("FIREBASE_WEB_CONFIG_JSON", "").strip()
    if not raw:
        return None
    try:
        parsed = json.loads(raw)
        return parsed if isinstance(parsed, dict) else None
    except Exception as exc:
        print(f"[agricola] WARNING: invalid FIREBASE_WEB_CONFIG_JSON: {exc}")
        return None


class AppState:
    def __init__(
        self,
        engine: LeanEngine,
        auth_mode: str | None = None,
        storage_mode: str | None = None,
    ) -> None:
        self.engine = engine
        self.auth = AuthProvider(auth_mode)
        self.storage_mode = (storage_mode or os.environ.get("STORAGE_MODE", "memory")).strip().lower()
        self.store: MemoryRoomStore | FirestoreRoomStore = create_room_store(self.storage_mode)
        self.firebase_config = _load_firebase_web_config()
        self.cors_origin = os.environ.get("CORS_ALLOW_ORIGIN", "*").strip() or "*"
        self.cards, self.has_local_text = load_card_catalog(engine)


def active_static_dir() -> Path:
    if (WEB_DIST_DIR / "index.html").is_file():
        return WEB_DIST_DIR
    return WEB_DIR


class ReusableThreadingHTTPServer(ThreadingHTTPServer):
    allow_reuse_address = True
    daemon_threads = True


def make_handler(app: AppState) -> type[BaseHTTPRequestHandler]:
    class Handler(BaseHTTPRequestHandler):
        protocol_version = "HTTP/1.1"

        def log_message(self, format: str, *args: Any) -> None:
            pass

        def _base_url(self) -> str:
            host = self.headers.get("X-Forwarded-Host") or self.headers.get("Host", "127.0.0.1:8787")
            proto = self.headers.get("X-Forwarded-Proto", "http")
            return f"{proto}://{host}"

        def _send_cors_headers(self) -> None:
            self.send_header("Access-Control-Allow-Origin", app.cors_origin)
            self.send_header("Access-Control-Allow-Methods", "GET, POST, OPTIONS")
            self.send_header("Access-Control-Allow-Headers", "Content-Type, Authorization, X-Dev-Uid")

        def _send_json(self, status: int, data: dict[str, Any]) -> None:
            body = json.dumps(data, ensure_ascii=False).encode("utf-8")
            self.send_response(status)
            self.send_header("Content-Type", "application/json; charset=utf-8")
            self.send_header("Content-Length", str(len(body)))
            self.send_header("Cache-Control", "no-store")
            self._send_cors_headers()
            self.end_headers()
            self.wfile.write(body)

        def _read_json_body(self) -> dict[str, Any]:
            length = int(self.headers.get("Content-Length", "0"))
            if length <= 0:
                return {}
            raw = self.rfile.read(length).decode("utf-8")
            return json.loads(raw)

        def _auth_user(self) -> AuthUser:
            return app.auth.authenticate(self.headers)

        def _serve_static(self, rel_path: str) -> None:
            root = active_static_dir().resolve()
            clean = rel_path.lstrip("/") or "index.html"
            if ".." in clean.split("/"):
                self._send_json(HTTPStatus.BAD_REQUEST, {"ok": False, "message": "invalid path"})
                return
            target = (root / clean).resolve()
            if not str(target).startswith(str(root)) or not target.is_file():
                target = root / "index.html"
            data = target.read_bytes()
            ctype = MIME_TYPES.get(target.suffix.lower(), "application/octet-stream")
            self.send_response(HTTPStatus.OK)
            self.send_header("Content-Type", ctype)
            self.send_header("Content-Length", str(len(data)))
            cache_ctrl = (
                "no-cache"
                if target.name in ("index.html", "sw.js", "manifest.webmanifest")
                else "max-age=3600"
            )
            self.send_header("Cache-Control", cache_ctrl)
            self.end_headers()
            self.wfile.write(data)

        def _handle_sse(self, room_id: str) -> None:
            try:
                q, version = app.store.subscribe(room_id)
            except RoomError as exc:
                self._send_json(exc.status, {"ok": False, "message": exc.message})
                return
            init_payload = json.dumps({"event": "connected", "version": version})
            self.send_response(HTTPStatus.OK)
            self.send_header("Content-Type", "text/event-stream; charset=utf-8")
            self.send_header("Cache-Control", "no-cache")
            self.send_header("Connection", "keep-alive")
            self.send_header("X-Accel-Buffering", "no")
            self._send_cors_headers()
            self.end_headers()
            try:
                self.wfile.write(f"data: {init_payload}\n\n".encode("utf-8"))
                self.wfile.flush()
                while True:
                    try:
                        msg = q.get(timeout=20)
                        self.wfile.write(f"data: {msg}\n\n".encode("utf-8"))
                    except queue.Empty:
                        self.wfile.write(b": ping\n\n")
                    self.wfile.flush()
            except (BrokenPipeError, ConnectionResetError, OSError):
                pass
            finally:
                app.store.unsubscribe(room_id, q)

        def _parse_int_opt(self, raw: Any) -> int | None:
            if raw is None or str(raw).strip() == "":
                return None
            return int(raw)

        def _build_started_fields(
            self,
            rec: RoomRecord,
            slot_names: list[str],
            slot_uids: list[str | None],
            seed: int,
        ) -> None:
            eng_res = app.engine.request(
                {
                    "cmd": "init",
                    "seed": seed,
                    "withSampleCards": rec.with_cards,
                    "useDraft": rec.use_draft,
                }
            )
            if not eng_res.get("ok"):
                raise RoomError(500, str(eng_res.get("message", "init failed")))

            public_view = eng_res["publicView"]
            raw_seat_order = public_view.get("seatOrder", [0, 1, 2, 3, 4])
            seat_order = [int(x) for x in raw_seat_order]
            seat_names = [
                slot_names[orig_idx] if 0 <= orig_idx < len(slot_names) else f"P{seat + 1}"
                for seat, orig_idx in enumerate(seat_order)
            ]
            uid_by_seat: list[str | None] = [
                slot_uids[orig_idx] if 0 <= orig_idx < len(slot_uids) else None
                for orig_idx in seat_order
            ]
            phase_kind, phase_val = extract_phase_info(public_view.get("phase"))
            ts = now_ms()
            rec.seed = seed
            rec.status = "playing"
            rec.state = eng_res["state"]
            rec.public_view = public_view
            rec.private_hands = eng_res["privateHands"]
            rec.seat_order = seat_order
            rec.seat_names = seat_names
            rec.uid_by_seat = uid_by_seat
            rec.phase_kind = phase_kind
            rec.phase_value = phase_val
            rec.internal_clocks = init_internal_clocks(rec.per_player_clocks, seat_order)
            rec.sync_clocks(ts)
            rec.updated_at_ms = ts

        def _handle_create_room(self, user: AuthUser) -> None:
            if not user.is_host:
                raise RoomError(403, "ルーム作成はホストのみ許可されています")
            body = self._read_json_body()

            raw_names = body.get("playerNames") or []
            names = [
                str(raw_names[i]).strip()[:16] if i < len(raw_names) and str(raw_names[i]).strip() else f"プレイヤー{i + 1}"
                for i in range(SEAT_COUNT)
            ]
            host_name = str(body.get("hostName") or "").strip()[:16]
            if not host_name:
                host_name = user.name[:16] if user.name else names[0]

            seed_raw = body.get("seed")
            if seed_raw is None or str(seed_raw).strip() == "":
                seed: int | None = None
            else:
                try:
                    seed = max(1, int(seed_raw))
                except (TypeError, ValueError):
                    raise RoomError(400, "シード値は自然数で入力してください")

            with_cards = bool(body.get("withCards", True))
            use_draft = bool(body.get("useDraft", with_cards)) if with_cards else False
            clock_mode = str(body.get("clockMode", "realtime"))
            if clock_mode not in ("realtime", "async"):
                clock_mode = "realtime"
            try:
                async_turn_hours = max(1, int(body.get("asyncTurnHours", 24)))
            except (TypeError, ValueError):
                async_turn_hours = 24

            tc = body.get("timeControl") or {}
            time_enabled = bool(tc.get("enabled", True))
            raw_per = tc.get("perPlayer") or []
            per_player: list[dict[str, int]] = []
            for i in range(SEAT_COUNT):
                item = raw_per[i] if i < len(raw_per) and isinstance(raw_per[i], dict) else {}
                per_player.append(
                    {
                        "initialSec": max(0, int(item.get("initialSec", 1200))),
                        "incrementSec": max(0, int(item.get("incrementSec", 15))),
                    }
                )

            demo_mode = bool(body.get("demoMode", False))
            start_immediately = bool(body.get("startImmediately", False))
            room_id = secrets.token_hex(4)
            invite_token = secrets.token_urlsafe(12)
            ts = now_ms()

            if start_immediately:
                slot_uids: list[str | None] = [user.uid] + [None] * (SEAT_COUNT - 1)
                lobby_slots = [
                    {
                        "slot": i,
                        "name": names[i],
                        "uid": slot_uids[i],
                        "isHost": i == 0,
                        "joinedAtMs": ts if i == 0 else None,
                    }
                    for i in range(SEAT_COUNT)
                ]
            else:
                lobby_slots = [
                    {
                        "slot": 0,
                        "name": host_name,
                        "uid": user.uid,
                        "isHost": True,
                        "joinedAtMs": ts,
                    }
                ] + [
                    {
                        "slot": i,
                        "name": "",
                        "uid": None,
                        "isHost": False,
                        "joinedAtMs": None,
                    }
                    for i in range(1, SEAT_COUNT)
                ]

            rec = RoomRecord(
                room_id=room_id,
                status="waiting",
                version=1,
                host_uid=user.uid,
                with_cards=with_cards,
                use_draft=use_draft,
                clock_mode=clock_mode,
                async_turn_hours=async_turn_hours,
                time_enabled=time_enabled,
                demo_mode=demo_mode,
                lobby_slots=lobby_slots,
                seat_order=list(range(SEAT_COUNT)),
                seat_names=[s["name"] or f"プレイヤー{s['slot'] + 1}" for s in lobby_slots],
                uid_by_seat=[None] * SEAT_COUNT,
                phase_kind="waiting",
                phase_value=None,
                public_view=None,
                updated_at_ms=ts,
                seed=seed,
                invite_token=invite_token,
                reclaim_tokens={},
                seat_tokens=[secrets.token_urlsafe(12) for _ in range(SEAT_COUNT)],
                per_player_clocks=per_player,
                internal_clocks=[],
                state=None,
                private_hands=None,
                created_at_ms=ts,
            )

            if start_immediately:
                chosen_seed = seed if seed is not None else (secrets.randbelow(1_000_000) + 1)
                self._build_started_fields(
                    rec,
                    slot_names=names,
                    slot_uids=[user.uid] + [None] * (SEAT_COUNT - 1),
                    seed=chosen_seed,
                )

            app.store.create(rec)
            payload = view_for_user(rec, user, self._base_url(), requested_seat=0)
            extra: dict[str, Any] = {}
            if start_immediately and demo_mode:
                extra["seatTokens"] = rec.seat_tokens
            self._send_json(HTTPStatus.CREATED, {"ok": True, **extra, **payload})

        def _handle_join(self, room_id: str, user: AuthUser) -> None:
            body = self._read_json_body()
            invite_token = str(body.get("inviteToken") or "").strip()
            name = str(body.get("name") or "").strip()[:16]
            if not name:
                raise RoomError(400, "表示名を入力してください")
            req_slot = self._parse_int_opt(body.get("slot"))
            if req_slot is not None and not (0 <= req_slot < SEAT_COUNT):
                raise RoomError(400, "不正な席番号です")

            def _mutate(rec: RoomRecord) -> tuple[str | None, None]:
                if rec.status != "waiting":
                    raise RoomError(409, "すでにゲームが開始されています")
                is_existing_member = find_slot_for_uid(rec, user.uid) is not None
                token_ok = bool(invite_token) and secrets.compare_digest(rec.invite_token, invite_token)
                if not is_existing_member and not token_ok:
                    raise RoomError(403, "招待リンクが無効です")

                cur_slot = find_slot_for_uid(rec, user.uid)
                ts = now_ms()

                if cur_slot is not None:
                    if req_slot is None or req_slot == cur_slot:
                        rec.lobby_slots[cur_slot]["name"] = name
                        rec.lobby_slots[cur_slot]["joinedAtMs"] = ts
                    else:
                        if rec.lobby_slots[req_slot].get("uid") not in (None, user.uid):
                            raise RoomError(409, "その席はすでに埋まっています")
                        old_is_host = bool(rec.lobby_slots[cur_slot].get("isHost"))
                        rec.lobby_slots[cur_slot] = {
                            "slot": cur_slot,
                            "name": "",
                            "uid": None,
                            "isHost": False,
                            "joinedAtMs": None,
                        }
                        rec.lobby_slots[req_slot] = {
                            "slot": req_slot,
                            "name": name,
                            "uid": user.uid,
                            "isHost": old_is_host,
                            "joinedAtMs": ts,
                        }
                else:
                    target_slot: int | None = None
                    if req_slot is not None:
                        if rec.lobby_slots[req_slot].get("uid") is not None:
                            raise RoomError(409, "その席はすでに埋まっています")
                        target_slot = req_slot
                    else:
                        for s in rec.lobby_slots:
                            if s.get("uid") is None:
                                target_slot = int(s["slot"])
                                break
                    if target_slot is None:
                        raise RoomError(409, "満席です（5人揃っています）")
                    rec.lobby_slots[target_slot] = {
                        "slot": target_slot,
                        "name": name,
                        "uid": user.uid,
                        "isHost": user.uid == rec.host_uid,
                        "joinedAtMs": ts,
                    }

                rec.seat_names = [
                    str(s.get("name") or f"プレイヤー{int(s['slot']) + 1}") for s in rec.lobby_slots
                ]
                rec.version += 1
                rec.updated_at_ms = ts
                return ("lobbyUpdated", None)

            rec, _ = app.store.run_in_transaction(room_id, _mutate)
            payload = view_for_user(rec, user, self._base_url(), invite_token=invite_token)
            self._send_json(HTTPStatus.OK, {"ok": True, "event": "lobbyUpdated", **payload})

        def _handle_leave(self, room_id: str, user: AuthUser) -> None:
            def _mutate(rec: RoomRecord) -> tuple[str | None, None]:
                if rec.status != "waiting":
                    raise RoomError(409, "ゲーム開始後は退席できません")
                if user.uid == rec.host_uid:
                    raise RoomError(400, "ホストは着席ロビーから退席できません")
                cur_slot = find_slot_for_uid(rec, user.uid)
                if cur_slot is None:
                    raise RoomError(404, "まだ着席していません")
                rec.lobby_slots[cur_slot] = {
                    "slot": cur_slot,
                    "name": "",
                    "uid": None,
                    "isHost": False,
                    "joinedAtMs": None,
                }
                rec.seat_names = [
                    str(s.get("name") or f"プレイヤー{int(s['slot']) + 1}") for s in rec.lobby_slots
                ]
                rec.version += 1
                rec.updated_at_ms = now_ms()
                return ("lobbyUpdated", None)

            rec, _ = app.store.run_in_transaction(room_id, _mutate)
            payload = view_for_user(rec, user, self._base_url(), invite_token=rec.invite_token)
            self._send_json(HTTPStatus.OK, {"ok": True, "event": "lobbyUpdated", **payload})

        def _handle_start(self, room_id: str, user: AuthUser) -> None:
            body = self._read_json_body()
            fill_empty = bool(body.get("fillEmpty", False))
            fill_with_cpu = bool(body.get("fillWithCpu", False))

            def _mutate(rec: RoomRecord) -> tuple[str | None, None]:
                if user.uid != rec.host_uid:
                    raise RoomError(403, "ゲーム開始はホストのみ実行できます")
                if rec.status != "waiting":
                    raise RoomError(409, "すでにゲームが開始されています")

                occupied = [s for s in rec.lobby_slots if s.get("uid")]
                if len(occupied) < SEAT_COUNT and not (fill_empty or fill_with_cpu):
                    raise RoomError(409, "5人揃ってから開始してください")

                slot_names: list[str] = []
                slot_uids: list[str | None] = []
                cpu_num = 1
                for idx, s in enumerate(rec.lobby_slots):
                    uid = s.get("uid")
                    name = str(s.get("name") or "").strip()
                    if uid:
                        slot_uids.append(str(uid))
                        slot_names.append(name or f"プレイヤー{idx + 1}")
                    elif fill_with_cpu:
                        cpu_uid = make_cpu_uid(idx)
                        cpu_name = name or f"CPU {cpu_num}"
                        cpu_num += 1
                        s["uid"] = cpu_uid
                        s["name"] = cpu_name
                        s["isCpu"] = True
                        slot_uids.append(cpu_uid)
                        slot_names.append(cpu_name)
                    else:
                        slot_uids.append(None)
                        fallback = name or f"プレイヤー{idx + 1}"
                        s["name"] = fallback
                        slot_names.append(fallback)

                chosen_seed = rec.seed if rec.seed is not None else (secrets.randbelow(1_000_000) + 1)
                self._build_started_fields(rec, slot_names=slot_names, slot_uids=slot_uids, seed=chosen_seed)
                advance_cpu_turns(app.engine, rec)
                rec.version += 1
                return ("gameStarted", None)

            rec, _ = app.store.run_in_transaction(room_id, _mutate)
            payload = view_for_user(rec, user, self._base_url())
            self._send_json(HTTPStatus.OK, {"ok": True, "event": "gameStarted", **payload})

        def _handle_reclaim_token(self, room_id: str, user: AuthUser) -> None:
            body = self._read_json_body()
            try:
                seat = int(body["seat"])
            except Exception:
                raise RoomError(400, "seat を指定してください")
            if not (0 <= seat < SEAT_COUNT):
                raise RoomError(400, "不正な席番号です")

            def _mutate(rec: RoomRecord) -> tuple[str | None, dict[str, Any]]:
                if user.uid != rec.host_uid:
                    raise RoomError(403, "再参加リンク発行はホストのみ実行できます")
                if rec.status != "playing":
                    raise RoomError(409, "進行中のルームのみ再参加リンクを発行できます")
                entry = make_reclaim_token()
                rec.reclaim_tokens[str(seat)] = entry
                rec.updated_at_ms = now_ms()
                return (None, entry)

            rec, entry = app.store.run_in_transaction(room_id, _mutate)
            tok = entry["token"]
            reclaim_url = f"{self._base_url()}/?room={rec.room_id}&reclaim={tok}"
            self._send_json(
                HTTPStatus.OK,
                {
                    "ok": True,
                    "seat": seat,
                    "reclaimToken": tok,
                    "expiresAtMs": entry["expiresAtMs"],
                    "reclaimUrl": reclaim_url,
                },
            )

        def _handle_reclaim(self, room_id: str, user: AuthUser) -> None:
            body = self._read_json_body()
            reclaim_token = str(body.get("reclaimToken") or "").strip()
            if not reclaim_token:
                raise RoomError(400, "reclaimToken が必要です")

            def _mutate(rec: RoomRecord) -> tuple[str | None, int]:
                if rec.status != "playing":
                    raise RoomError(409, "進行中のルームではありません")
                ts = now_ms()
                matched_seat: int | None = None
                for seat_key, entry in list(rec.reclaim_tokens.items()):
                    if not isinstance(entry, dict):
                        continue
                    exp = int(entry.get("expiresAtMs", 0))
                    tok = str(entry.get("token") or "")
                    if exp > ts and tok and secrets.compare_digest(tok, reclaim_token):
                        matched_seat = int(seat_key)
                        break
                if matched_seat is None:
                    raise RoomError(403, "再参加リンクが無効または期限切れです")

                existing_seat = find_seat_for_uid(rec, user.uid)
                if existing_seat is not None and existing_seat != matched_seat:
                    raise RoomError(409, "この端末はすでに別の席で参加しています")

                rec.uid_by_seat[matched_seat] = user.uid
                if 0 <= matched_seat < len(rec.seat_order):
                    orig_idx = rec.seat_order[matched_seat]
                    if 0 <= orig_idx < len(rec.lobby_slots):
                        rec.lobby_slots[orig_idx]["uid"] = user.uid
                        rec.lobby_slots[orig_idx]["joinedAtMs"] = ts
                rec.reclaim_tokens.pop(str(matched_seat), None)
                rec.version += 1
                rec.updated_at_ms = ts
                return ("seatReclaimed", matched_seat)

            rec, seat = app.store.run_in_transaction(room_id, _mutate)
            payload = view_for_user(rec, user, self._base_url(), requested_seat=seat)
            self._send_json(HTTPStatus.OK, {"ok": True, "event": "seatReclaimed", **payload})

        def _handle_action(self, room_id: str, user: AuthUser, action: dict[str, Any], req_seat: int | None, seat_token: str | None) -> None:
            action_kind, actor = extract_action_actor(action)
            if action_kind is None or actor is None:
                raise RoomError(400, "action JSON に player が必要です")

            def _mutate(rec: RoomRecord) -> tuple[str | None, tuple[int, str]]:
                if rec.status != "playing" or rec.state is None or rec.public_view is None:
                    raise RoomError(409, "ルームは進行中ではありません")

                seat = resolve_seat_for_user(rec, user, requested_seat=req_seat, seat_token=seat_token)
                if actor != seat:
                    raise RoomError(403, "自分の席以外のアクションは送信できません")

                prev_phase_kind, prev_phase_val = extract_phase_info(rec.public_view.get("phase"))
                ts = now_ms()
                rec.sync_clocks(ts)

                step_res = app.engine.request(
                    {
                        "cmd": "step",
                        "state": rec.state,
                        "action": action,
                    }
                )
                if not step_res.get("ok"):
                    raise RoomError(
                        409,
                        str(step_res.get("message", "アクションを実行できませんでした")),
                        kind=str(step_res.get("kind", "gameError")),
                    )

                if rec.time_enabled and rec.clock_mode == "realtime" and action_kind in TURN_ADVANCING_ACTIONS:
                    rec.internal_clocks[seat]["remainingMs"] += rec.internal_clocks[seat]["incrementSec"] * 1000

                rec.state = step_res["state"]
                rec.public_view = step_res["publicView"]
                rec.private_hands = step_res["privateHands"]
                rec.version += 1
                rec.updated_at_ms = ts
                rec.sync_clocks(ts)

                advance_cpu_turns(app.engine, rec)

                new_phase_kind, new_phase_val = extract_phase_info(rec.public_view.get("phase"))
                rec.phase_kind = new_phase_kind
                rec.phase_value = new_phase_val
                if new_phase_kind == "gameOver":
                    rec.status = "finished"
                    event_name = "gameOver"
                elif prev_phase_kind == "draft" and new_phase_kind == "work":
                    event_name = "draftComplete"
                elif prev_phase_kind == "draft" and new_phase_kind == "draft" and new_phase_val != prev_phase_val:
                    event_name = "rotated"
                elif prev_phase_kind == "draft" and action_kind == "draftPick":
                    event_name = "picked"
                elif prev_phase_kind != "harvestFeeding" and new_phase_kind == "harvestFeeding":
                    event_name = "harvestStarted"
                else:
                    event_name = "stateUpdated"

                return (event_name, (seat, event_name))

            rec, (seat, event_name) = app.store.run_in_transaction(room_id, _mutate)
            payload = view_for_user(rec, user, self._base_url(), requested_seat=seat, seat_token=seat_token)
            self._send_json(HTTPStatus.OK, {"ok": True, "event": event_name, **payload})

        def do_OPTIONS(self) -> None:
            self.send_response(HTTPStatus.NO_CONTENT)
            self._send_cors_headers()
            self.end_headers()

        def do_GET(self) -> None:
            parsed = urlparse(self.path)
            path = parsed.path
            qs = parse_qs(parsed.query)

            try:
                if path == "/api/config":
                    self._send_json(
                        HTTPStatus.OK,
                        {
                            "ok": True,
                            "authMode": app.auth.mode,
                            "storageMode": app.storage_mode,
                            "firebaseConfig": app.firebase_config,
                        },
                    )
                    return

                if path == "/api/health":
                    self._send_json(
                        HTTPStatus.OK,
                        {
                            "ok": True,
                            "cards": len(app.cards),
                            "hasLocalText": app.has_local_text,
                            "servingDir": str(active_static_dir().name),
                            "authMode": app.auth.mode,
                            "storageMode": app.storage_mode,
                        },
                    )
                    return

                if path == "/api/cards":
                    if app.auth.mode == "firebase":
                        self._auth_user()
                    self._send_json(HTTPStatus.OK, {"ok": True, "cards": app.cards, "hasLocalText": app.has_local_text})
                    return

                parts = [p for p in path.split("/") if p]
                if len(parts) == 3 and parts[0] == "api" and parts[1] == "rooms":
                    room_id = parts[2]
                    user = self._auth_user()
                    rec = app.store.get(room_id)
                    seat_raw = (qs.get("seat") or [None])[0]
                    req_seat = int(seat_raw) if seat_raw is not None and seat_raw != "" else None
                    invite_token = (qs.get("invite") or [None])[0]
                    seat_token = (qs.get("token") or [None])[0]
                    payload = view_for_user(
                        rec,
                        user,
                        self._base_url(),
                        requested_seat=req_seat,
                        invite_token=invite_token,
                        seat_token=seat_token,
                    )
                    self._send_json(HTTPStatus.OK, {"ok": True, **payload})
                    return

                if len(parts) == 4 and parts[0] == "api" and parts[1] == "rooms" and parts[3] == "events":
                    self._handle_sse(parts[2])
                    return

                self._serve_static(path)
            except AuthError as exc:
                self._send_json(exc.status, {"ok": False, "message": exc.message})
            except RoomError as exc:
                self._send_json(exc.status, {"ok": False, "kind": exc.kind, "message": exc.message})
            except ValueError as exc:
                self._send_json(HTTPStatus.BAD_REQUEST, {"ok": False, "message": str(exc)})
            except Exception as exc:
                print(f"[agricola] ERROR GET {path}: {exc}")
                self._send_json(HTTPStatus.INTERNAL_SERVER_ERROR, {"ok": False, "message": "internal server error"})

        def do_POST(self) -> None:
            parsed = urlparse(self.path)
            path = parsed.path

            try:
                user = self._auth_user()

                if path == "/api/rooms":
                    self._handle_create_room(user)
                    return

                parts = [p for p in path.split("/") if p]
                if len(parts) == 4 and parts[0] == "api" and parts[1] == "rooms":
                    room_id, op = parts[2], parts[3]
                    if op == "join":
                        self._handle_join(room_id, user)
                        return
                    if op == "leave":
                        self._handle_leave(room_id, user)
                        return
                    if op == "start":
                        self._handle_start(room_id, user)
                        return
                    if op == "reclaim-token":
                        self._handle_reclaim_token(room_id, user)
                        return
                    if op == "reclaim":
                        self._handle_reclaim(room_id, user)
                        return
                    if op == "action":
                        body = self._read_json_body()
                        req_seat = self._parse_int_opt(body.get("seat"))
                        seat_token = body.get("token")
                        action = body.get("action")
                        if not isinstance(action, dict):
                            raise RoomError(400, "action が必要です")
                        self._handle_action(room_id, user, action, req_seat, seat_token)
                        return
                    if op == "draft-pick":
                        body = self._read_json_body()
                        req_seat = int(body["seat"])
                        occupation = int(body["occupation"])
                        minor = int(body["minor"])
                        seat_token = body.get("token")
                        action = {"draftPick": {"player": req_seat, "occupation": occupation, "minor": minor}}
                        self._handle_action(room_id, user, action, req_seat, seat_token)
                        return

                self._send_json(HTTPStatus.NOT_FOUND, {"ok": False, "message": "not found"})
            except AuthError as exc:
                self._send_json(exc.status, {"ok": False, "message": exc.message})
            except RoomError as exc:
                self._send_json(exc.status, {"ok": False, "kind": exc.kind, "message": exc.message})
            except (KeyError, TypeError, ValueError, json.JSONDecodeError) as exc:
                self._send_json(HTTPStatus.BAD_REQUEST, {"ok": False, "message": f"invalid request: {exc}"})
            except Exception as exc:
                print(f"[agricola] ERROR POST {path}: {exc}")
                self._send_json(HTTPStatus.INTERNAL_SERVER_ERROR, {"ok": False, "message": "internal server error"})

    return Handler


def main() -> None:
    default_host = os.environ.get("HOST", "127.0.0.1")
    default_port = int(os.environ.get("PORT", "8787"))

    parser = argparse.ArgumentParser(description="Agricola Lean 4 HTTP/SSE server")
    parser.add_argument("--host", default=default_host, help="Bind host (env HOST)")
    parser.add_argument("--port", type=int, default=default_port, help="Bind port (env PORT)")
    args = parser.parse_args()

    engine = LeanEngine(BIN_PATH)
    app = AppState(engine)
    server = ReusableThreadingHTTPServer((args.host, args.port), make_handler(app))

    def _shutdown(_signum: int, _frame: Any) -> None:
        threading.Thread(target=server.shutdown, daemon=True).start()

    signal.signal(signal.SIGTERM, _shutdown)

    print(
        f"[agricola] Loaded {len(app.cards)} cards (localText={app.has_local_text}, "
        f"auth={app.auth.mode}, storage={app.storage_mode})"
    )
    print(f"[agricola] Static dir: {active_static_dir()}")
    print(f"[agricola] Serving PWA at http://{args.host}:{args.port}")
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        print("\n[agricola] Shutting down...")
    finally:
        server.server_close()
        engine.close()


if __name__ == "__main__":
    main()
