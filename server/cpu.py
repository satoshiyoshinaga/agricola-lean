"""Simple rule-based CPU player for filling empty seats in 5-player Agricola games.

Relies on the Lean 4 engine (`step`) to validate every candidate action so CPU seats
never violate game rules and always keep the game moving through draft, work,
harvest feeding, and card choice prompts.
"""

from __future__ import annotations

import random
from typing import Any

from store import RoomRecord, extract_phase_info, now_ms

CPU_UID_PREFIX = "cpu:"


def is_cpu_uid(uid: str | None) -> bool:
    return bool(uid) and str(uid).startswith(CPU_UID_PREFIX)


def make_cpu_uid(slot_index: int) -> str:
    return f"{CPU_UID_PREFIX}{slot_index + 1}"


def _empty_farm_coords(player_view: dict[str, Any]) -> list[dict[str, int]]:
    farm = player_view.get("farm") or {}
    cells = farm.get("cells") or []
    coords: list[dict[str, int]] = []
    for idx, cell in enumerate(cells):
        if isinstance(cell, dict) and cell.get("tile") == "empty" and not cell.get("hasStable"):
            coords.append({"row": idx // 5, "col": idx % 5})
    return coords


def _adjacent_room_coords(player_view: dict[str, Any]) -> list[dict[str, int]]:
    farm = player_view.get("farm") or {}
    cells = farm.get("cells") or []
    rooms: set[tuple[int, int]] = set()
    empties: list[tuple[int, int]] = []
    for idx, cell in enumerate(cells):
        if not isinstance(cell, dict):
            continue
        r, c = idx // 5, idx % 5
        tile = cell.get("tile")
        if tile == "room":
            rooms.add((r, c))
        elif tile == "empty" and not cell.get("hasStable"):
            empties.append((r, c))
    adj: list[dict[str, int]] = []
    for r, c in empties:
        if any((r + dr, c + dc) in rooms for dr, dc in ((-1, 0), (1, 0), (0, -1), (0, 1))):
            adj.append({"row": r, "col": c})
    return adj


def _draft_candidates(rec: RoomRecord, seat: int, rng: random.Random) -> list[dict[str, Any]]:
    if not rec.private_hands or not (0 <= seat < len(rec.private_hands)):
        return []
    hand = rec.private_hands[seat]
    if hand.get("draftPicked"):
        return []
    occ_pack = list(hand.get("draftOccPack") or [])
    min_pack = list(hand.get("draftMinorPack") or [])
    if not occ_pack or not min_pack:
        return []
    occ = rng.choice(occ_pack)
    minor = rng.choice(min_pack)
    return [{"draftPick": {"player": seat, "occupation": int(occ), "minor": int(minor)}}]


def _default_options_for_space(
    space_id: Any,
    player_view: dict[str, Any],
    pub: dict[str, Any],
    rng: random.Random,
) -> list[Any]:
    if not isinstance(space_id, str):
        return ["none"]

    empties = _empty_farm_coords(player_view)
    adj_rooms = _adjacent_room_coords(player_view)
    rng.shuffle(empties)

    if space_id in (
        "wood3",
        "wood4",
        "clay1",
        "clay3",
        "reed1",
        "reedStoneWood",
        "fishing",
        "dayLaborer",
        "take1Grain",
        "roundVegetable",
        "roundStone1",
        "roundStone2",
        "roundSheep",
        "roundBoar",
        "roundCattle",
    ):
        return ["none"]

    if space_id == "startingPlayerAndMinor":
        return [{"startingPlayer": {"minor": None, "majorAsMinor": None}}]

    if space_id == "build1RoomOrTravelingPlayers":
        opts: list[Any] = []
        if adj_rooms:
            opts.append(
                {"build1RoomOrFood": {"room": adj_rooms[0], "clayForReed": 0, "useClaySupports": False}}
            )
        opts.append({"build1RoomOrFood": {"room": None, "clayForReed": 0, "useClaySupports": False}})
        return opts

    if space_id == "plow1Field":
        return [{"plowField": {"coord": c, "extraCoords": []}} for c in empties[:3]]

    if space_id == "roundPlowAndSow":
        return [
            {"plowAndSow": {"plow": c, "sows": [], "sowCards": [], "extraPlows": []}}
            for c in empties[:2]
        ]

    if space_id in ("roundFamilyGrowth", "roundFamilyNoRoom"):
        return [{"familyAndMinor": {"minor": None, "majorAsMinor": None}}]

    if space_id == "occupationOrFamilyFromR5":
        return ["familyGrowth"]

    if space_id == "buildRoomsOrStables":
        opts = []
        if adj_rooms:
            opts.append(
                {
                    "buildRoomsAndStables": {
                        "rooms": [adj_rooms[0]],
                        "stables": [],
                        "clayForReed": 0,
                        "useClaySupports": False,
                    }
                }
            )
        if empties:
            opts.append(
                {
                    "buildRoomsAndStables": {
                        "rooms": [],
                        "stables": [empties[0]],
                        "clayForReed": 0,
                        "useClaySupports": False,
                    }
                }
            )
        return opts

    if space_id == "roundMajorOrMinor":
        avail = list(pub.get("availableMajors") or [])
        preferred = ["fireplace2", "fireplace3", "cookingHearth4", "cookingHearth5", "well"]
        ordered = [m for m in preferred if m in avail] + [m for m in avail if m not in preferred]
        return [
            {
                "buyMajor": {
                    "purchase": {
                        "id": m,
                        "upgradeFrom": None,
                        "immediateBake": [],
                        "discountRes": None,
                        "discountRes2": [],
                    }
                }
            }
            for m in ordered[:4]
        ]

    if space_id == "animalMarket5p":
        return [
            {"animalMarket": {"choice": "sheep"}},
            {"animalMarket": {"choice": "boar"}},
            {"animalMarket": {"choice": "cattle"}},
        ]

    if space_id == "roundRenovation1":
        return [{"renovateAndMajor": {"purchase": None, "clayForReed": 0, "skipToStone": False}}]

    if space_id == "roundRenovation2":
        return [{"renovateAndFences": {"fences": [], "clayForReed": 0, "skipToStone": False}}]

    if space_id == "roundSowAndBake":
        return [
            {
                "sowAndBake": {
                    "sows": [],
                    "bakes": [],
                    "sowCards": [],
                    "cardBakes": [],
                    "serfTradeToVeg": False,
                }
            }
        ]

    return ["none"]


def _space_priority(sp: dict[str, Any], player_view: dict[str, Any], rng: random.Random) -> float:
    sid = sp.get("id")
    accum = int(sp.get("accumulated") or 0)
    supply = player_view.get("supply") or {}
    food = int(supply.get("food") or 0)
    req_food = int(player_view.get("requiredFood") or 4)
    jitter = rng.random() * 1.5

    if not isinstance(sid, str):
        return 1.0 + jitter

    # Prioritize family growth and major improvements when available
    if sid in ("roundFamilyGrowth", "roundFamilyNoRoom", "occupationOrFamilyFromR5"):
        return 14.0 + jitter
    if sid == "roundMajorOrMinor":
        return 11.0 + jitter
    if sid in ("buildRoomsOrStables",):
        return 10.5 + jitter

    # Prioritize food when running low
    if sid in ("fishing", "dayLaborer", "build1RoomOrTravelingPlayers"):
        base = 8.0 + accum * 1.2 if food < req_food + 2 else 4.0 + accum * 0.8
        return base + jitter

    # Accumulated resource spaces scale with stockpile
    if sid in ("wood4", "wood3", "clay3", "clay1", "reedStoneWood", "reed1", "roundStone1", "roundStone2"):
        return 5.5 + accum * 1.1 + jitter

    if sid in ("plow1Field", "roundPlowAndSow", "take1Grain", "roundVegetable"):
        return 6.5 + jitter

    if sid == "startingPlayerAndMinor":
        return 5.0 + jitter

    if sid in ("roundSheep", "roundBoar", "roundCattle", "animalMarket5p"):
        return 4.5 + accum * 0.7 + jitter

    return 2.0 + jitter


def _work_candidates(rec: RoomRecord, seat: int, rng: random.Random) -> list[dict[str, Any]]:
    pub = rec.public_view
    if not pub:
        return []
    pviews = pub.get("playerViews") or []
    if not (0 <= seat < len(pviews)):
        return []
    pv = pviews[seat]
    spaces = [sp for sp in (pub.get("spaces") or []) if not (sp.get("occupants") or [])]
    spaces.sort(key=lambda sp: _space_priority(sp, pv, rng), reverse=True)

    candidates: list[dict[str, Any]] = []
    for sp in spaces:
        sid = sp.get("id")
        for opt in _default_options_for_space(sid, pv, pub, rng):
            candidates.append({"placeWorker": {"player": seat, "space": sid, "opt": opt}})
    return candidates


def _feeding_candidates(rec: RoomRecord, seat: int) -> list[dict[str, Any]]:
    pub = rec.public_view
    if not pub:
        return [{"confirmFeeding": {"player": seat}}]
    pviews = pub.get("playerViews") or []
    if not (0 <= seat < len(pviews)):
        return [{"confirmFeeding": {"player": seat}}]
    pv = pviews[seat]
    supply = pv.get("supply") or {}
    food = int(supply.get("food") or 0)
    req = int(pv.get("requiredFood") or 0)
    shortfall = max(0, req - food)

    candidates: list[dict[str, Any]] = []
    if shortfall > 0:
        grain = int(supply.get("grain") or 0)
        if grain > 0:
            candidates.append(
                {"convertToFood": {"player": seat, "conv": "rawGrain", "count": min(shortfall, grain)}}
            )
        veg = int(supply.get("vegetable") or 0)
        if veg > 0:
            candidates.append(
                {"convertToFood": {"player": seat, "conv": "rawVegetable", "count": min(shortfall, veg)}}
            )
    candidates.append({"confirmFeeding": {"player": seat}})
    return candidates


def _choice_candidates(rec: RoomRecord, seat: int) -> list[dict[str, Any]]:
    prompt = rec.phase_value if isinstance(rec.phase_value, dict) else None
    if not prompt:
        return []
    options = list(prompt.get("options") or [])
    if not options:
        return []
    # Prefer pass/confirm first so CPU never gets stuck on optional card prompts
    preferred: list[Any] = []
    others: list[Any] = []
    for opt in options:
        if opt in ("pass", "confirm"):
            preferred.append(opt)
        else:
            others.append(opt)
    return [{"resolveChoice": {"player": seat, "choice": opt}} for opt in (preferred + others)]


def advance_cpu_turns(
    engine: Any,
    rec: RoomRecord,
    *,
    max_steps: int = 80,
) -> int:
    """Auto-play consecutive CPU turns in-place until a human seat is active or game ends.

    Returns the number of engine steps successfully executed.
    """
    if rec.status != "playing" or rec.state is None or rec.public_view is None:
        return 0

    rng = random.Random((rec.seed or 1) + rec.version * 31)
    steps_taken = 0

    for _ in range(max_steps):
        if rec.status != "playing" or rec.public_view is None:
            break
        phase_kind, phase_val = extract_phase_info(rec.public_view.get("phase"))
        rec.phase_kind = phase_kind
        rec.phase_value = phase_val
        if phase_kind == "gameOver":
            rec.status = "finished"
            break

        running = sorted(rec.running_seats())
        cpu_seats = [
            s
            for s in running
            if 0 <= s < len(rec.uid_by_seat) and is_cpu_uid(rec.uid_by_seat[s])
        ]
        if not cpu_seats:
            break

        seat = cpu_seats[0]
        if phase_kind == "draft":
            candidates = _draft_candidates(rec, seat, rng)
        elif phase_kind == "work":
            candidates = _work_candidates(rec, seat, rng)
        elif phase_kind == "harvestFeeding":
            candidates = _feeding_candidates(rec, seat)
        elif phase_kind == "awaitingChoice":
            candidates = _choice_candidates(rec, seat)
        else:
            break

        applied = False
        for action in candidates:
            step_res = engine.request(
                {
                    "cmd": "step",
                    "state": rec.state,
                    "action": action,
                }
            )
            if step_res.get("ok"):
                ts = now_ms()
                rec.state = step_res["state"]
                rec.public_view = step_res["publicView"]
                rec.private_hands = step_res["privateHands"]
                rec.version += 1
                rec.updated_at_ms = ts
                new_phase_kind, new_phase_val = extract_phase_info(rec.public_view.get("phase"))
                rec.phase_kind = new_phase_kind
                rec.phase_value = new_phase_val
                if new_phase_kind == "gameOver":
                    rec.status = "finished"
                rec.sync_clocks(ts)
                steps_taken += 1
                applied = True
                break

        if not applied:
            print(
                f"[agricola] WARNING: CPU seat {seat} found no legal move in phase={phase_kind} "
                f"(tried {len(candidates)} candidates)"
            )
            break

    return steps_taken
