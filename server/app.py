#!/usr/bin/env python3
"""Zero-dependency HTTP/SSE server wrapping the Lean 4 `agricola stdio` engine.

Supports Step 2-2A:
- Room setup with random seating, card/cardless modes, realtime Fisher clocks
  and async turn-deadline clocks
- 5-player 7-card draft & full 14-round gameplay via generic `/action` endpoint
- Serves built Vite React+TS PWA assets from `web/dist` (fallback: `web/`)
"""

from __future__ import annotations

import argparse
import json
import queue
import secrets
import subprocess
import threading
import time
from http import HTTPStatus
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from typing import Any
from urllib.parse import parse_qs, urlparse

ROOT_DIR = Path(__file__).resolve().parent.parent
BIN_PATH = ROOT_DIR / ".lake" / "build" / "bin" / "agricola"
WEB_DIST_DIR = ROOT_DIR / "web" / "dist"
WEB_DIR = ROOT_DIR / "web"
LOCAL_CARD_DATA_PATH = ROOT_DIR / "data" / "eik_cards.json"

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


def load_card_catalog(engine: LeanEngine) -> tuple[list[dict[str, Any]], bool]:
    """Load 308 public card entries from Lean; optionally enrich in-memory from local JSON."""
    res = engine.request({"cmd": "cards"})
    if not res.get("ok"):
        raise RuntimeError(f"Failed to load card catalog from Lean: {res}")
    cards: list[dict[str, Any]] = res["cards"]
    has_local_text = False

    if LOCAL_CARD_DATA_PATH.exists():
        try:
            raw_data = json.loads(LOCAL_CARD_DATA_PATH.read_text(encoding="utf-8"))
            extras: dict[int, dict[str, Any]] = {}
            for item in raw_data.get("cards", []):
                pid = item.get("printedId")
                digits = "".join(ch for ch in str(pid) if ch.isdigit()) if pid is not None else ""
                if not digits:
                    continue
                extras[int(digits)] = {
                    "prerequisite": item.get("prerequisite"),
                    "cost": item.get("cost"),
                    "description": item.get("description"),
                    "isOfficialJa": item.get("isOfficialJa", True),
                    "specialVictoryPoint": item.get("specialVictoryPoint"),
                }
            for c in cards:
                ext = extras.get(int(c["id"]))
                if ext:
                    c.update(ext)
            has_local_text = True
        except Exception:
            has_local_text = False

    return cards, has_local_text


def extract_phase_info(phase: Any) -> tuple[str, Any]:
    """Normalize Lean's JSON encoding of `Phase` into `(kind, value)`."""
    if isinstance(phase, str):
        return (phase, None)
    if isinstance(phase, dict) and len(phase) == 1:
        k, v = next(iter(phase.items()))
        if k == "draft" and isinstance(v, dict) and "pickRound" in v:
            return (k, v["pickRound"])
        if k in ("work", "harvestFeeding") and isinstance(v, dict) and "activePlayer" in v:
            return (k, v["activePlayer"])
        if k == "awaitingChoice" and isinstance(v, dict) and "prompt" in v:
            return (k, v["prompt"])
        return (k, v)
    return ("unknown", phase)


def extract_action_actor(action: Any) -> tuple[str | None, int | None]:
    """Extract `(actionKind, playerSeat)` from a Lean `Action` JSON object."""
    if not isinstance(action, dict) or len(action) != 1:
        return (None, None)
    kind, inner = next(iter(action.items()))
    if not isinstance(inner, dict):
        return (kind, None)
    player = inner.get("player")
    if isinstance(player, bool) or not isinstance(player, int):
        return (kind, None)
    return (kind, player)


class Room:
    """Authoritative in-memory room state with per-seat tokens, clocks, and SSE subscribers."""

    def __init__(
        self,
        room_id: str,
        seed: int,
        player_names: list[str],
        with_cards: bool,
        use_draft: bool,
        clock_mode: str,
        async_turn_hours: int,
        time_enabled: bool,
        per_player_clocks: list[dict[str, int]],
        demo_mode: bool,
        engine_res: dict[str, Any],
    ) -> None:
        self.room_id = room_id
        self.seed = seed
        self.with_cards = with_cards
        self.use_draft = use_draft
        self.clock_mode = clock_mode  # "realtime" | "async"
        self.async_turn_hours = max(1, int(async_turn_hours))
        self.demo_mode = demo_mode
        self.lock = threading.Lock()
        self.created_at = time.time()
        self.updated_at = self.created_at
        self.version = 1

        self.state: dict[str, Any] = engine_res["state"]
        self.public_view: dict[str, Any] = engine_res["publicView"]
        self.private_hands: list[dict[str, Any]] = engine_res["privateHands"]

        raw_seat_order = self.public_view.get("seatOrder", [0, 1, 2, 3, 4])
        self.seat_order: list[int] = [int(x) for x in raw_seat_order]
        self.seat_names: list[str] = [
            player_names[orig_idx] if 0 <= orig_idx < len(player_names) else f"P{seat + 1}"
            for seat, orig_idx in enumerate(self.seat_order)
        ]
        self.seat_tokens: list[str] = [secrets.token_urlsafe(12) for _ in range(5)]

        self.time_enabled = time_enabled
        self.clocks: list[dict[str, Any]] = []
        now_mono = time.monotonic()
        now_wall_ms = int(time.time() * 1000)
        for seat, orig_idx in enumerate(self.seat_order):
            cfg = (
                per_player_clocks[orig_idx]
                if 0 <= orig_idx < len(per_player_clocks)
                else {"initialSec": 1200, "incrementSec": 15}
            )
            init_sec = max(0, int(cfg.get("initialSec", 1200)))
            inc_sec = max(0, int(cfg.get("incrementSec", 15)))
            self.clocks.append(
                {
                    "initialSec": init_sec,
                    "incrementSec": inc_sec,
                    "remainingMs": init_sec * 1000,
                    "runningSince": None,
                    "deadlineMs": None,
                }
            )
        self.subscribers: list[queue.Queue[str]] = []
        self._sync_clocks_locked(now_mono, now_wall_ms)

    def _running_seats_locked(self) -> set[int]:
        phase_kind, phase_val = extract_phase_info(self.public_view.get("phase"))
        running: set[int] = set()
        if phase_kind == "draft":
            for seat, pv in enumerate(self.public_view.get("playerViews", [])):
                if not pv.get("draftPicked", False):
                    running.add(seat)
        elif phase_kind in ("work", "harvestFeeding"):
            if isinstance(phase_val, int) and 0 <= phase_val < 5:
                running.add(phase_val)
        elif phase_kind == "awaitingChoice" and isinstance(phase_val, dict):
            target = phase_val.get("player")
            if isinstance(target, int) and 0 <= target < 5:
                running.add(target)
        return running

    def _sync_clocks_locked(self, now_mono: float, now_wall_ms: int) -> None:
        if not self.time_enabled:
            for c in self.clocks:
                c["runningSince"] = None
                c["deadlineMs"] = None
            return

        running_seats = self._running_seats_locked()
        if self.clock_mode == "async":
            for seat, c in enumerate(self.clocks):
                c["runningSince"] = None
                if seat in running_seats:
                    if c["deadlineMs"] is None:
                        c["deadlineMs"] = now_wall_ms + self.async_turn_hours * 3600 * 1000
                else:
                    c["deadlineMs"] = None
            return

        for seat, c in enumerate(self.clocks):
            c["deadlineMs"] = None
            since = c["runningSince"]
            if since is not None:
                elapsed_ms = max(0, int((now_mono - since) * 1000))
                c["remainingMs"] = max(0, c["remainingMs"] - elapsed_ms)
            c["runningSince"] = now_mono if seat in running_seats else None

    def _clocks_snapshot_locked(self, now_mono: float, now_wall_ms: int) -> list[dict[str, Any]]:
        running_seats = self._running_seats_locked() if self.time_enabled else set()
        snaps: list[dict[str, Any]] = []
        for seat, c in enumerate(self.clocks):
            if self.clock_mode == "async":
                running = self.time_enabled and seat in running_seats
                dl = c["deadlineMs"]
                rem = max(0, dl - now_wall_ms) if (running and dl is not None) else 0
                snaps.append(
                    {
                        "initialSec": self.async_turn_hours * 3600,
                        "incrementSec": 0,
                        "remainingMs": rem,
                        "deadlineMs": dl,
                        "running": running,
                    }
                )
            else:
                rem = c["remainingMs"]
                running = self.time_enabled and c["runningSince"] is not None
                if running:
                    rem = max(0, rem - max(0, int((now_mono - c["runningSince"]) * 1000)))
                snaps.append(
                    {
                        "initialSec": c["initialSec"],
                        "incrementSec": c["incrementSec"],
                        "remainingMs": rem,
                        "deadlineMs": None,
                        "running": running,
                    }
                )
        return snaps

    def authorize_locked(self, seat: int, token: str | None) -> bool:
        if not (0 <= seat < 5):
            return False
        if self.demo_mode:
            return True
        return bool(token) and secrets.compare_digest(self.seat_tokens[seat], token)

    def view_for_seat(self, seat: int, base_url: str) -> dict[str, Any]:
        with self.lock:
            now_mono = time.monotonic()
            now_wall_ms = int(time.time() * 1000)
            phase_kind, phase_val = extract_phase_info(self.public_view.get("phase"))
            clocks_snap = self._clocks_snapshot_locked(now_mono, now_wall_ms)
            share_urls = [
                f"{base_url}/?room={self.room_id}&seat={s}&token={self.seat_tokens[s]}"
                for s in range(5)
            ]
            return {
                "roomId": self.room_id,
                "seed": self.seed,
                "version": self.version,
                "withCards": self.with_cards,
                "useDraft": self.use_draft,
                "clockMode": self.clock_mode,
                "asyncTurnHours": self.async_turn_hours,
                "demoMode": self.demo_mode,
                "timeEnabled": self.time_enabled,
                "phaseKind": phase_kind,
                "phaseValue": phase_val,
                "seatOrder": self.seat_order,
                "seatNames": self.seat_names,
                "seat": seat,
                "clocks": clocks_snap,
                "publicView": self.public_view,
                "privateHand": self.private_hands[seat],
                "shareUrls": share_urls if self.demo_mode or seat == 0 else [],
                "serverTimeMs": now_wall_ms,
            }

    def broadcast_locked(self, event_name: str) -> None:
        msg = json.dumps({"event": event_name, "version": self.version, "ts": int(time.time() * 1000)})
        dead: list[queue.Queue[str]] = []
        for q in self.subscribers:
            try:
                q.put_nowait(msg)
            except queue.Full:
                dead.append(q)
        for q in dead:
            if q in self.subscribers:
                self.subscribers.remove(q)


class AppState:
    def __init__(self, engine: LeanEngine) -> None:
        self.engine = engine
        self.cards, self.has_local_text = load_card_catalog(engine)
        self.rooms: dict[str, Room] = {}
        self.rooms_lock = threading.Lock()


def active_static_dir() -> Path:
    if (WEB_DIST_DIR / "index.html").is_file():
        return WEB_DIST_DIR
    return WEB_DIR


def make_handler(app: AppState) -> type[BaseHTTPRequestHandler]:
    class Handler(BaseHTTPRequestHandler):
        protocol_version = "HTTP/1.1"

        def log_message(self, format: str, *args: Any) -> None:
            pass

        def _base_url(self) -> str:
            host = self.headers.get("Host", "127.0.0.1:8787")
            proto = self.headers.get("X-Forwarded-Proto", "http")
            return f"{proto}://{host}"

        def _send_cors_headers(self) -> None:
            self.send_header("Access-Control-Allow-Origin", "*")
            self.send_header("Access-Control-Allow-Methods", "GET, POST, OPTIONS")
            self.send_header("Access-Control-Allow-Headers", "Content-Type")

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

        def _handle_sse(self, room: Room) -> None:
            q: queue.Queue[str] = queue.Queue(maxsize=32)
            with room.lock:
                room.subscribers.append(q)
                init_payload = json.dumps({"event": "connected", "version": room.version})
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
                with room.lock:
                    if q in room.subscribers:
                        room.subscribers.remove(q)

        def _apply_room_action(self, room: Room, seat: int, token: str | None, action: dict[str, Any]) -> None:
            action_kind, actor = extract_action_actor(action)
            if action_kind is None or actor is None:
                self._send_json(HTTPStatus.BAD_REQUEST, {"ok": False, "message": "action JSON に player が必要です"})
                return
            if actor != seat:
                self._send_json(HTTPStatus.FORBIDDEN, {"ok": False, "message": "自分の席以外のアクションは送信できません"})
                return

            with room.lock:
                if not room.authorize_locked(seat, token):
                    self._send_json(HTTPStatus.FORBIDDEN, {"ok": False, "message": "この席のアクセストークンが一致しません"})
                    return
                prev_phase_kind, prev_phase_val = extract_phase_info(room.public_view.get("phase"))
                now_mono = time.monotonic()
                now_wall_ms = int(time.time() * 1000)
                room._sync_clocks_locked(now_mono, now_wall_ms)

                step_res = app.engine.request(
                    {
                        "cmd": "step",
                        "state": room.state,
                        "action": action,
                    }
                )
                if not step_res.get("ok"):
                    self._send_json(
                        HTTPStatus.CONFLICT,
                        {
                            "ok": False,
                            "kind": step_res.get("kind", "gameError"),
                            "message": step_res.get("message", "アクションを実行できませんでした"),
                        },
                    )
                    return

                if room.time_enabled and room.clock_mode == "realtime" and action_kind in TURN_ADVANCING_ACTIONS:
                    room.clocks[seat]["remainingMs"] += room.clocks[seat]["incrementSec"] * 1000

                room.state = step_res["state"]
                room.public_view = step_res["publicView"]
                room.private_hands = step_res["privateHands"]
                room.version += 1
                room.updated_at = time.time()
                room._sync_clocks_locked(now_mono, now_wall_ms)

                new_phase_kind, new_phase_val = extract_phase_info(room.public_view.get("phase"))
                if new_phase_kind == "gameOver":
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

                room.broadcast_locked(event_name)

            payload = room.view_for_seat(seat, self._base_url())
            self._send_json(HTTPStatus.OK, {"ok": True, "event": event_name, **payload})

        def do_OPTIONS(self) -> None:
            self.send_response(HTTPStatus.NO_CONTENT)
            self._send_cors_headers()
            self.end_headers()

        def do_GET(self) -> None:
            parsed = urlparse(self.path)
            path = parsed.path
            qs = parse_qs(parsed.query)

            if path == "/api/health":
                self._send_json(
                    HTTPStatus.OK,
                    {
                        "ok": True,
                        "cards": len(app.cards),
                        "hasLocalText": app.has_local_text,
                        "servingDir": str(active_static_dir().name),
                    },
                )
                return

            if path == "/api/cards":
                self._send_json(HTTPStatus.OK, {"ok": True, "cards": app.cards, "hasLocalText": app.has_local_text})
                return

            parts = [p for p in path.split("/") if p]
            if len(parts) == 3 and parts[0] == "api" and parts[1] == "rooms":
                room_id = parts[2]
                with app.rooms_lock:
                    room = app.rooms.get(room_id)
                if room is None:
                    self._send_json(HTTPStatus.NOT_FOUND, {"ok": False, "message": "ルームが見つかりません"})
                    return
                seat_raw = (qs.get("seat") or ["0"])[0]
                token = (qs.get("token") or [None])[0]
                try:
                    seat = int(seat_raw)
                except ValueError:
                    self._send_json(HTTPStatus.BAD_REQUEST, {"ok": False, "message": "invalid seat"})
                    return
                with room.lock:
                    if not room.authorize_locked(seat, token):
                        self._send_json(HTTPStatus.FORBIDDEN, {"ok": False, "message": "この席のアクセストークンが一致しません"})
                        return
                payload = room.view_for_seat(seat, self._base_url())
                self._send_json(HTTPStatus.OK, {"ok": True, **payload})
                return

            if len(parts) == 4 and parts[0] == "api" and parts[1] == "rooms" and parts[3] == "events":
                room_id = parts[2]
                with app.rooms_lock:
                    room = app.rooms.get(room_id)
                if room is None:
                    self._send_json(HTTPStatus.NOT_FOUND, {"ok": False, "message": "room not found"})
                    return
                self._handle_sse(room)
                return

            self._serve_static(path)

        def do_POST(self) -> None:
            parsed = urlparse(self.path)
            path = parsed.path

            if path == "/api/rooms":
                try:
                    body = self._read_json_body()
                except Exception as exc:
                    self._send_json(HTTPStatus.BAD_REQUEST, {"ok": False, "message": str(exc)})
                    return

                raw_names = body.get("playerNames") or []
                names = [
                    str(raw_names[i]).strip() if i < len(raw_names) and str(raw_names[i]).strip() else f"プレイヤー{i + 1}"
                    for i in range(5)
                ]

                seed_raw = body.get("seed")
                if seed_raw is None or str(seed_raw).strip() == "":
                    seed = secrets.randbelow(1_000_000) + 1
                else:
                    try:
                        seed = max(1, int(seed_raw))
                    except (TypeError, ValueError):
                        self._send_json(HTTPStatus.BAD_REQUEST, {"ok": False, "message": "シード値は自然数で入力してください"})
                        return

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
                for i in range(5):
                    item = raw_per[i] if i < len(raw_per) and isinstance(raw_per[i], dict) else {}
                    per_player.append(
                        {
                            "initialSec": max(0, int(item.get("initialSec", 1200))),
                            "incrementSec": max(0, int(item.get("incrementSec", 15))),
                        }
                    )

                demo_mode = bool(body.get("demoMode", True))
                eng_res = app.engine.request(
                    {
                        "cmd": "init",
                        "seed": seed,
                        "withSampleCards": with_cards,
                        "useDraft": use_draft,
                    }
                )
                if not eng_res.get("ok"):
                    self._send_json(HTTPStatus.INTERNAL_SERVER_ERROR, {"ok": False, "message": eng_res.get("message", "init failed")})
                    return

                room_id = secrets.token_hex(4)
                room = Room(
                    room_id=room_id,
                    seed=seed,
                    player_names=names,
                    with_cards=with_cards,
                    use_draft=use_draft,
                    clock_mode=clock_mode,
                    async_turn_hours=async_turn_hours,
                    time_enabled=time_enabled,
                    per_player_clocks=per_player,
                    demo_mode=demo_mode,
                    engine_res=eng_res,
                )
                with app.rooms_lock:
                    app.rooms[room_id] = room

                base = self._base_url()
                view = room.view_for_seat(0, base)
                self._send_json(
                    HTTPStatus.CREATED,
                    {
                        "ok": True,
                        "roomId": room_id,
                        "seatTokens": room.seat_tokens,
                        "shareUrls": [f"{base}/?room={room_id}&seat={s}&token={room.seat_tokens[s]}" for s in range(5)],
                        **view,
                    },
                )
                return

            parts = [p for p in path.split("/") if p]
            if len(parts) == 4 and parts[0] == "api" and parts[1] == "rooms" and parts[3] == "action":
                room_id = parts[2]
                with app.rooms_lock:
                    room = app.rooms.get(room_id)
                if room is None:
                    self._send_json(HTTPStatus.NOT_FOUND, {"ok": False, "message": "ルームが見つかりません"})
                    return
                try:
                    body = self._read_json_body()
                    seat = int(body["seat"])
                    token = body.get("token")
                    action = body["action"]
                except Exception as exc:
                    self._send_json(HTTPStatus.BAD_REQUEST, {"ok": False, "message": f"invalid request: {exc}"})
                    return
                self._apply_room_action(room, seat, token, action)
                return

            if len(parts) == 4 and parts[0] == "api" and parts[1] == "rooms" and parts[3] == "draft-pick":
                room_id = parts[2]
                with app.rooms_lock:
                    room = app.rooms.get(room_id)
                if room is None:
                    self._send_json(HTTPStatus.NOT_FOUND, {"ok": False, "message": "ルームが見つかりません"})
                    return
                try:
                    body = self._read_json_body()
                    seat = int(body["seat"])
                    occupation = int(body["occupation"])
                    minor = int(body["minor"])
                    token = body.get("token")
                except Exception as exc:
                    self._send_json(HTTPStatus.BAD_REQUEST, {"ok": False, "message": f"invalid request: {exc}"})
                    return
                action = {"draftPick": {"player": seat, "occupation": occupation, "minor": minor}}
                self._apply_room_action(room, seat, token, action)
                return

            self._send_json(HTTPStatus.NOT_FOUND, {"ok": False, "message": "not found"})

    return Handler


def main() -> None:
    parser = argparse.ArgumentParser(description="Agricola Lean 4 local HTTP/SSE server")
    parser.add_argument("--host", default="127.0.0.1", help="Bind host (use 0.0.0.0 for LAN/phone access)")
    parser.add_argument("--port", type=int, default=8787, help="Bind port (default: 8787)")
    args = parser.parse_args()

    engine = LeanEngine(BIN_PATH)
    app = AppState(engine)
    server = ThreadingHTTPServer((args.host, args.port), make_handler(app))
    print(f"[agricola] Loaded {len(app.cards)} cards (localText={app.has_local_text})")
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
