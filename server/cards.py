"""Card catalog loader with optional private GCS or local JSON text enrichment."""

from __future__ import annotations

import json
import os
from pathlib import Path
from typing import Any

ROOT_DIR = Path(__file__).resolve().parent.parent
LOCAL_CARD_DATA_PATH = ROOT_DIR / "data" / "eik_cards.json"


def _apply_local_extras(cards: list[dict[str, Any]], raw_data: dict[str, Any]) -> None:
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


def _load_json_from_gcs(uri: str) -> dict[str, Any]:
    if not uri.startswith("gs://"):
        raise ValueError(f"GCS_CARD_DATA_URI must start with gs://, got: {uri}")
    rest = uri[len("gs://") :]
    if "/" not in rest:
        raise ValueError(f"GCS_CARD_DATA_URI missing object path: {uri}")
    bucket_name, object_name = rest.split("/", 1)
    # Lazy import so stdlib-only local dev works without google-cloud-storage installed.
    from google.cloud import storage  # type: ignore[import-untyped]

    client = storage.Client()
    blob = client.bucket(bucket_name).blob(object_name)
    text = blob.download_as_text(encoding="utf-8")
    return json.loads(text)


def load_card_catalog(engine: Any) -> tuple[list[dict[str, Any]], bool]:
    """Load 308 public card entries from Lean; enrich in-memory from private GCS or local JSON."""
    res = engine.request({"cmd": "cards"})
    if not res.get("ok"):
        raise RuntimeError(f"Failed to load card catalog from Lean: {res}")
    cards: list[dict[str, Any]] = res["cards"]
    has_local_text = False

    gcs_uri = os.environ.get("GCS_CARD_DATA_URI", "").strip()
    if gcs_uri:
        try:
            raw_data = _load_json_from_gcs(gcs_uri)
            _apply_local_extras(cards, raw_data)
            has_local_text = True
            return cards, has_local_text
        except Exception as exc:
            print(f"[agricola] WARNING: failed to load GCS card data from {gcs_uri}: {exc}")

    if LOCAL_CARD_DATA_PATH.exists():
        try:
            raw_data = json.loads(LOCAL_CARD_DATA_PATH.read_text(encoding="utf-8"))
            _apply_local_extras(cards, raw_data)
            has_local_text = True
        except Exception as exc:
            print(f"[agricola] WARNING: failed to load local card data: {exc}")
            has_local_text = False

    return cards, has_local_text
