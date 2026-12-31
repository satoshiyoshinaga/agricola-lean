"""Room record model, wall-clock helpers, and Memory/Firestore room stores."""

from __future__ import annotations

import copy
import queue
import secrets
import threading
import time
from dataclasses import dataclass, field
from typing import Any, Callable

from auth import AuthUser

RECLAIM_TOKEN_TTL_MS = 24 * 3600 * 1000
SEAT_COUNT = 5


def now_ms() -> int:
    return int(time.time() * 1000)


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


class RoomError(Exception):
    def __init__(self, status: int, message: str, kind: str = "roomError") -> None:
        super().__init__(message)
        self.status = status
        self.message = message
        self.kind = kind


@dataclass
class RoomRecord:
    """Complete room state split cleanly into public, per-UID hand, and server-private tiers."""

    room_id: str
    status: str  # "waiting" | "playing" | "finished"
    version: int
    host_uid: str
    with_cards: bool
    use_draft: bool
    clock_mode: str  # "realtime" | "async"
    async_turn_hours: int
    time_enabled: bool
    demo_mode: bool
    lobby_slots: list[dict[str, Any]]
    seat_order: list[int]
    seat_names: list[str]
    uid_by_seat: list[str | None]
    phase_kind: str
    phase_value: Any
    public_view: dict[str, Any] | None
    updated_at_ms: int
    # Server-only private fields
    seed: int | None
    invite_token: str
    reclaim_tokens: dict[str, dict[str, Any]]
    seat_tokens: list[str]
    per_player_clocks: list[dict[str, int]]
    internal_clocks: list[dict[str, Any]]
    state: dict[str, Any] | None
    private_hands: list[dict[str, Any]] | None
    created_at_ms: int = field(default_factory=now_ms)

    def member_uids(self) -> list[str]:
        uids: set[str] = {self.host_uid} if self.host_uid else set()
        for slot in self.lobby_slots:
            u = slot.get("uid")
            if u:
                uids.add(str(u))
        for u in self.uid_by_seat:
            if u:
                uids.add(str(u))
        return sorted(uids)

    def running_seats(self) -> set[int]:
        if self.status != "playing" or not self.public_view:
            return set()
        phase_kind, phase_val = extract_phase_info(self.public_view.get("phase"))
        running: set[int] = set()
        if phase_kind == "draft":
            for seat, pv in enumerate(self.public_view.get("playerViews", [])):
                if not pv.get("draftPicked", False):
                    running.add(seat)
        elif phase_kind in ("work", "harvestFeeding"):
            if isinstance(phase_val, int) and 0 <= phase_val < SEAT_COUNT:
                running.add(phase_val)
        elif phase_kind == "awaitingChoice" and isinstance(phase_val, dict):
            target = phase_val.get("player")
            if isinstance(target, int) and 0 <= target < SEAT_COUNT:
                running.add(target)
        return running

    def sync_clocks(self, current_ms: int | None = None) -> None:
        ts = now_ms() if current_ms is None else current_ms
        if not self.time_enabled or not self.internal_clocks:
            for c in self.internal_clocks:
                c["runningSinceMs"] = None
                c["deadlineMs"] = None
            return

        running_seats = self.running_seats()
        if self.clock_mode == "async":
            for seat, c in enumerate(self.internal_clocks):
                c["runningSinceMs"] = None
                if seat in running_seats:
                    if c.get("deadlineMs") is None:
                        c["deadlineMs"] = ts + self.async_turn_hours * 3600 * 1000
                else:
                    c["deadlineMs"] = None
            return

        for seat, c in enumerate(self.internal_clocks):
            c["deadlineMs"] = None
            since = c.get("runningSinceMs")
            if since is not None:
                elapsed_ms = max(0, ts - int(since))
                c["remainingMs"] = max(0, int(c["remainingMs"]) - elapsed_ms)
            c["runningSinceMs"] = ts if seat in running_seats else None

    def clocks_snapshot(self, current_ms: int | None = None) -> list[dict[str, Any]]:
        ts = now_ms() if current_ms is None else current_ms
        if not self.internal_clocks:
            return []
        running_seats = self.running_seats() if self.time_enabled else set()
        snaps: list[dict[str, Any]] = []
        for seat, c in enumerate(self.internal_clocks):
            if self.clock_mode == "async":
                running = self.time_enabled and seat in running_seats
                dl = c.get("deadlineMs")
                rem = max(0, int(dl) - ts) if (running and dl is not None) else 0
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
                rem = int(c.get("remainingMs", 0))
                since = c.get("runningSinceMs")
                running = self.time_enabled and since is not None
                if running and since is not None:
                    rem = max(0, rem - max(0, ts - int(since)))
                snaps.append(
                    {
                        "initialSec": int(c.get("initialSec", 0)),
                        "incrementSec": int(c.get("incrementSec", 0)),
                        "remainingMs": rem,
                        "deadlineMs": None,
                        "running": running,
                    }
                )
        return snaps

    def to_public_doc(self, current_ms: int | None = None) -> dict[str, Any]:
        ts = now_ms() if current_ms is None else current_ms
        return {
            "roomId": self.room_id,
            "status": self.status,
            "version": self.version,
            "hostUid": self.host_uid,
            "memberUids": self.member_uids(),
            "withCards": self.with_cards,
            "useDraft": self.use_draft,
            "clockMode": self.clock_mode,
            "asyncTurnHours": self.async_turn_hours,
            "timeEnabled": self.time_enabled,
            "demoMode": self.demo_mode,
            "lobbySlots": self.lobby_slots,
            "seatOrder": self.seat_order,
            "seatNames": self.seat_names,
            "uidBySeat": self.uid_by_seat,
            "phaseKind": self.phase_kind,
            "phaseValue": self.phase_value,
            "clocks": self.clocks_snapshot(ts),
            "publicView": self.public_view,
            "serverTimeMs": ts,
            "createdAtMs": self.created_at_ms,
            "updatedAtMs": self.updated_at_ms,
        }

    def to_private_doc(self) -> dict[str, Any]:
        return {
            "seed": self.seed,
            "inviteToken": self.invite_token,
            "reclaimTokens": self.reclaim_tokens,
            "seatTokens": self.seat_tokens,
            "perPlayerClocks": self.per_player_clocks,
            "internalClocks": self.internal_clocks,
            "state": self.state,
            "privateHands": self.private_hands,
        }

    def hand_docs(self) -> dict[str, dict[str, Any]]:
        docs: dict[str, dict[str, Any]] = {}
        if self.private_hands is None:
            return docs
        for seat, uid in enumerate(self.uid_by_seat):
            if uid and 0 <= seat < len(self.private_hands):
                docs[uid] = {
                    "seat": seat,
                    "version": self.version,
                    "privateHand": self.private_hands[seat],
                    "updatedAtMs": self.updated_at_ms,
                }
        return docs

    @classmethod
    def from_docs(cls, pub: dict[str, Any], priv: dict[str, Any]) -> RoomRecord:
        return cls(
            room_id=str(pub["roomId"]),
            status=str(pub["status"]),
            version=int(pub.get("version", 1)),
            host_uid=str(pub.get("hostUid", "")),
            with_cards=bool(pub.get("withCards", True)),
            use_draft=bool(pub.get("useDraft", True)),
            clock_mode=str(pub.get("clockMode", "realtime")),
            async_turn_hours=int(pub.get("asyncTurnHours", 24)),
            time_enabled=bool(pub.get("timeEnabled", True)),
            demo_mode=bool(pub.get("demoMode", False)),
            lobby_slots=list(pub.get("lobbySlots", [])),
            seat_order=[int(x) for x in pub.get("seatOrder", [0, 1, 2, 3, 4])],
            seat_names=list(pub.get("seatNames", [])),
            uid_by_seat=list(pub.get("uidBySeat", [None] * SEAT_COUNT)),
            phase_kind=str(pub.get("phaseKind", "waiting")),
            phase_value=pub.get("phaseValue"),
            public_view=pub.get("publicView"),
            created_at_ms=int(pub.get("createdAtMs", now_ms())),
            updated_at_ms=int(pub.get("updatedAtMs", now_ms())),
            seed=priv.get("seed"),
            invite_token=str(priv.get("inviteToken", "")),
            reclaim_tokens=dict(priv.get("reclaimTokens") or {}),
            seat_tokens=list(priv.get("seatTokens", [])),
            per_player_clocks=list(priv.get("perPlayerClocks", [])),
            internal_clocks=list(priv.get("internalClocks", [])),
            state=priv.get("state"),
            private_hands=priv.get("privateHands"),
        )


def init_internal_clocks(
    per_player_clocks: list[dict[str, int]],
    seat_order: list[int],
) -> list[dict[str, Any]]:
    clocks: list[dict[str, Any]] = []
    for seat, orig_idx in enumerate(seat_order):
        cfg = (
            per_player_clocks[orig_idx]
            if 0 <= orig_idx < len(per_player_clocks)
            else {"initialSec": 1200, "incrementSec": 15}
        )
        init_sec = max(0, int(cfg.get("initialSec", 1200)))
        inc_sec = max(0, int(cfg.get("incrementSec", 15)))
        clocks.append(
            {
                "initialSec": init_sec,
                "incrementSec": inc_sec,
                "remainingMs": init_sec * 1000,
                "runningSinceMs": None,
                "deadlineMs": None,
            }
        )
    return clocks


def find_slot_for_uid(record: RoomRecord, uid: str) -> int | None:
    for s in record.lobby_slots:
        if s.get("uid") == uid:
            return int(s["slot"])
    return None


def find_seat_for_uid(record: RoomRecord, uid: str) -> int | None:
    for idx, u in enumerate(record.uid_by_seat):
        if u == uid:
            return idx
    return None


def resolve_seat_for_user(
    record: RoomRecord,
    user: AuthUser,
    requested_seat: int | None = None,
    seat_token: str | None = None,
) -> int:
    """Resolve authoritative seat for a playing/finished room, or raise RoomError(403)."""
    if record.demo_mode and user.uid == record.host_uid:
        target = 0 if requested_seat is None else requested_seat
        if not (0 <= target < SEAT_COUNT):
            raise RoomError(400, "不正な席番号です")
        return target

    own_seat = find_seat_for_uid(record, user.uid)
    if own_seat is not None:
        if requested_seat is not None and requested_seat != own_seat:
            raise RoomError(403, "自分の席以外の情報は取得・操作できません")
        return own_seat

    # Legacy seat-token fallback only if demo/local link was explicitly used.
    if (
        seat_token
        and requested_seat is not None
        and 0 <= requested_seat < len(record.seat_tokens)
        and secrets.compare_digest(record.seat_tokens[requested_seat], seat_token)
    ):
        return requested_seat

    raise RoomError(403, "このルームの席が割り当てられていません")


def view_for_user(
    record: RoomRecord,
    user: AuthUser,
    base_url: str,
    requested_seat: int | None = None,
    invite_token: str | None = None,
    seat_token: str | None = None,
) -> dict[str, Any]:
    """Build client `RoomPayload` strictly enforcing visibility boundaries."""
    ts = now_ms()
    is_host_user = user.uid == record.host_uid
    invite_valid = bool(invite_token) and secrets.compare_digest(record.invite_token, invite_token)
    invite_url = f"{base_url}/?room={record.room_id}&invite={record.invite_token}"

    if record.status == "waiting":
        my_slot = find_slot_for_uid(record, user.uid)
        if not (is_host_user or my_slot is not None or invite_valid):
            raise RoomError(403, "招待リンクから参加してください")
        return {
            "roomId": record.room_id,
            "status": record.status,
            "version": record.version,
            "hostUid": record.host_uid,
            "isHost": is_host_user,
            "mySlot": my_slot,
            "lobbySlots": record.lobby_slots,
            "withCards": record.with_cards,
            "useDraft": record.use_draft,
            "clockMode": record.clock_mode,
            "asyncTurnHours": record.async_turn_hours,
            "timeEnabled": record.time_enabled,
            "demoMode": record.demo_mode,
            "phaseKind": "waiting",
            "phaseValue": None,
            "seatOrder": record.seat_order,
            "seatNames": [str(s.get("name") or f"プレイヤー{s['slot'] + 1}") for s in record.lobby_slots],
            "uidBySeat": record.uid_by_seat,
            "seat": my_slot if my_slot is not None else 0,
            "clocks": [],
            "publicView": None,
            "privateHand": None,
            "shareUrls": [],
            "inviteUrl": invite_url if (is_host_user or invite_valid) else None,
            "serverTimeMs": ts,
        }

    # Playing or finished
    seat = resolve_seat_for_user(record, user, requested_seat=requested_seat, seat_token=seat_token)
    phase_kind, phase_val = extract_phase_info(record.public_view.get("phase")) if record.public_view else ("unknown", None)
    share_urls = (
        [f"{base_url}/?room={record.room_id}&seat={s}&token={record.seat_tokens[s]}" for s in range(SEAT_COUNT)]
        if record.demo_mode and is_host_user
        else []
    )
    private_hand = record.private_hands[seat] if (record.private_hands and 0 <= seat < len(record.private_hands)) else None
    return {
        "roomId": record.room_id,
        "status": record.status,
        "seed": record.seed if is_host_user or record.demo_mode else None,
        "version": record.version,
        "hostUid": record.host_uid,
        "isHost": is_host_user,
        "mySlot": find_slot_for_uid(record, user.uid),
        "lobbySlots": record.lobby_slots,
        "withCards": record.with_cards,
        "useDraft": record.use_draft,
        "clockMode": record.clock_mode,
        "asyncTurnHours": record.async_turn_hours,
        "demoMode": record.demo_mode,
        "timeEnabled": record.time_enabled,
        "phaseKind": phase_kind,
        "phaseValue": phase_val,
        "seatOrder": record.seat_order,
        "seatNames": record.seat_names,
        "uidBySeat": record.uid_by_seat,
        "seat": seat,
        "clocks": record.clocks_snapshot(ts),
        "publicView": record.public_view,
        "privateHand": private_hand,
        "shareUrls": share_urls,
        "inviteUrl": None,
        "serverTimeMs": ts,
    }


def make_reclaim_token(ttl_ms: int = RECLAIM_TOKEN_TTL_MS) -> dict[str, Any]:
    return {
        "token": secrets.token_urlsafe(16),
        "expiresAtMs": now_ms() + ttl_ms,
    }


class MemoryRoomStore:
    """Thread-safe in-memory room store with SSE pub/sub for local dev."""

    def __init__(self) -> None:
        self._rooms: dict[str, RoomRecord] = {}
        self._locks: dict[str, threading.Lock] = {}
        self._subs: dict[str, list[queue.Queue[str]]] = {}
        self._global_lock = threading.Lock()

    def _room_lock(self, room_id: str) -> threading.Lock:
        with self._global_lock:
            lock = self._locks.get(room_id)
            if lock is None:
                lock = threading.Lock()
                self._locks[room_id] = lock
            return lock

    def create(self, record: RoomRecord) -> RoomRecord:
        with self._global_lock:
            self._rooms[record.room_id] = copy.deepcopy(record)
            self._locks[record.room_id] = threading.Lock()
            self._subs[record.room_id] = []
        return record

    def get(self, room_id: str) -> RoomRecord:
        with self._global_lock:
            rec = self._rooms.get(room_id)
            if rec is None:
                raise RoomError(404, "ルームが見つかりません")
            return copy.deepcopy(rec)

    def run_in_transaction(
        self,
        room_id: str,
        mutate_fn: Callable[[RoomRecord], tuple[str | None, Any]],
    ) -> tuple[RoomRecord, Any]:
        with self._global_lock:
            if room_id not in self._rooms:
                raise RoomError(404, "ルームが見つかりません")
            lock = self._locks[room_id]
        with lock:
            rec = copy.deepcopy(self._rooms[room_id])
            event_name, result = mutate_fn(rec)
            self._rooms[room_id] = copy.deepcopy(rec)
            if event_name:
                self.broadcast(room_id, event_name, rec.version)
            return rec, result

    def subscribe(self, room_id: str) -> tuple[queue.Queue[str], int]:
        q: queue.Queue[str] = queue.Queue(maxsize=32)
        with self._global_lock:
            rec = self._rooms.get(room_id)
            if rec is None:
                raise RoomError(404, "ルームが見つかりません")
            self._subs.setdefault(room_id, []).append(q)
            version = rec.version
        return q, version

    def unsubscribe(self, room_id: str, q: queue.Queue[str]) -> None:
        with self._global_lock:
            subs = self._subs.get(room_id)
            if subs and q in subs:
                subs.remove(q)

    def broadcast(self, room_id: str, event_name: str, version: int) -> None:
        import json

        msg = json.dumps({"event": event_name, "version": version, "ts": now_ms()})
        with self._global_lock:
            subs = list(self._subs.get(room_id, []))
        dead: list[queue.Queue[str]] = []
        for q in subs:
            try:
                q.put_nowait(msg)
            except queue.Full:
                dead.append(q)
        if dead:
            with self._global_lock:
                cur = self._subs.get(room_id, [])
                for q in dead:
                    if q in cur:
                        cur.remove(q)


class FirestoreRoomStore:
    """Transactional Firestore room store using 3-tier public/hand/private layout."""

    def __init__(self) -> None:
        # Lazy import so local dev runs with Python stdlib only.
        from google.cloud import firestore  # type: ignore[import-untyped]

        self._firestore = firestore
        self._client = firestore.Client()

    def _room_ref(self, room_id: str) -> Any:
        return self._client.collection("rooms").document(room_id)

    def _private_ref(self, room_id: str) -> Any:
        return self._room_ref(room_id).collection("private").document("engine")

    def _hand_ref(self, room_id: str, uid: str) -> Any:
        return self._room_ref(room_id).collection("hands").document(uid)

    def create(self, record: RoomRecord) -> RoomRecord:
        batch = self._client.batch()
        batch.set(self._room_ref(record.room_id), record.to_public_doc())
        batch.set(self._private_ref(record.room_id), record.to_private_doc())
        for uid, hand_doc in record.hand_docs().items():
            batch.set(self._hand_ref(record.room_id, uid), hand_doc)
        batch.commit()
        return record

    def get(self, room_id: str) -> RoomRecord:
        pub_snap = self._room_ref(room_id).get()
        if not pub_snap.exists:
            raise RoomError(404, "ルームが見つかりません")
        priv_snap = self._private_ref(room_id).get()
        if not priv_snap.exists:
            raise RoomError(500, "ルームの内部状態が見つかりません")
        return RoomRecord.from_docs(pub_snap.to_dict(), priv_snap.to_dict())

    def run_in_transaction(
        self,
        room_id: str,
        mutate_fn: Callable[[RoomRecord], tuple[str | None, Any]],
    ) -> tuple[RoomRecord, Any]:
        room_ref = self._room_ref(room_id)
        priv_ref = self._private_ref(room_id)

        @self._firestore.transactional
        def _txn_body(txn: Any) -> tuple[RoomRecord, Any]:
            pub_snap = room_ref.get(transaction=txn)
            if not pub_snap.exists:
                raise RoomError(404, "ルームが見つかりません")
            priv_snap = priv_ref.get(transaction=txn)
            if not priv_snap.exists:
                raise RoomError(500, "ルームの内部状態が見つかりません")

            rec = RoomRecord.from_docs(pub_snap.to_dict(), priv_snap.to_dict())
            old_uids = {u for u in rec.uid_by_seat if u}
            _event_name, result = mutate_fn(rec)
            new_hands = rec.hand_docs()
            new_uids = set(new_hands.keys())

            txn.set(room_ref, rec.to_public_doc())
            txn.set(priv_ref, rec.to_private_doc())
            for uid, hand_doc in new_hands.items():
                txn.set(self._hand_ref(room_id, uid), hand_doc)
            for stale_uid in old_uids - new_uids:
                txn.delete(self._hand_ref(room_id, stale_uid))
            return rec, result

        txn = self._client.transaction()
        return _txn_body(txn)

    def subscribe(self, room_id: str) -> tuple[queue.Queue[str], int]:
        raise RoomError(501, "FirestoreモードではSSEは使用しません（onSnapshotを利用）")

    def unsubscribe(self, room_id: str, q: queue.Queue[str]) -> None:
        return

    def broadcast(self, room_id: str, event_name: str, version: int) -> None:
        return


def create_room_store(mode: str | None = None) -> MemoryRoomStore | FirestoreRoomStore:
    chosen = (mode or "memory").strip().lower()
    if chosen == "memory":
        return MemoryRoomStore()
    if chosen == "firestore":
        return FirestoreRoomStore()
    raise ValueError(f"Unsupported STORAGE_MODE: {chosen}")
