"""Authentication provider supporting zero-dep dev mode and Firebase Auth."""

from __future__ import annotations

import os
from dataclasses import dataclass
from typing import Mapping


@dataclass(frozen=True)
class AuthUser:
    uid: str
    email: str | None
    name: str | None
    is_anonymous: bool
    is_host: bool


class AuthError(Exception):
    def __init__(self, status: int, message: str) -> None:
        super().__init__(message)
        self.status = status
        self.message = message


def _parse_csv_env(name: str, lower: bool = False) -> set[str]:
    raw = os.environ.get(name, "")
    items = [part.strip() for part in raw.split(",") if part.strip()]
    return {item.lower() if lower else item for item in items}


class AuthProvider:
    """Authenticates incoming requests under `AUTH_MODE=dev|firebase`."""

    def __init__(self, mode: str | None = None) -> None:
        self.mode = (mode or os.environ.get("AUTH_MODE", "dev")).strip().lower()
        if self.mode not in ("dev", "firebase"):
            raise ValueError(f"Unsupported AUTH_MODE: {self.mode}")
        self.dev_host_uid = os.environ.get("DEV_HOST_UID", "").strip()
        self.host_allowed_emails = _parse_csv_env("HOST_ALLOWED_EMAILS", lower=True)
        self.host_allowed_uids = _parse_csv_env("HOST_ALLOWED_UIDS", lower=False)
        self._firebase_ready = False

    def _ensure_firebase(self) -> None:
        if self._firebase_ready:
            return
        # Lazy import so local dev mode needs zero external pip dependencies.
        import firebase_admin  # type: ignore[import-untyped]

        if not firebase_admin._apps:
            firebase_admin.initialize_app()
        self._firebase_ready = True

    def authenticate(self, headers: Mapping[str, str]) -> AuthUser:
        if self.mode == "dev":
            uid = (headers.get("X-Dev-Uid") or "").strip() or "dev-host"
            is_host = True if not self.dev_host_uid else (uid == self.dev_host_uid)
            return AuthUser(
                uid=uid,
                email=None,
                name=None,
                is_anonymous=False,
                is_host=is_host,
            )

        # Firebase mode: require Authorization: Bearer <ID Token>
        auth_header = (headers.get("Authorization") or "").strip()
        if not auth_header.startswith("Bearer "):
            raise AuthError(401, "認証トークンが必要です")
        token = auth_header[len("Bearer ") :].strip()
        if not token:
            raise AuthError(401, "認証トークンが空です")

        self._ensure_firebase()
        from firebase_admin import auth as fb_auth  # type: ignore[import-untyped]

        try:
            decoded = fb_auth.verify_id_token(token)
        except Exception:
            raise AuthError(401, "認証トークンの検証に失敗しました")

        uid = str(decoded.get("uid") or "")
        if not uid:
            raise AuthError(401, "認証トークンに UID がありません")
        email_raw = decoded.get("email")
        email = str(email_raw).strip() if email_raw else None
        name_raw = decoded.get("name")
        name = str(name_raw).strip() if name_raw else None
        firebase_info = decoded.get("firebase") or {}
        sign_in_provider = str(firebase_info.get("sign_in_provider") or "")
        is_anonymous = sign_in_provider == "anonymous"

        email_allowed = bool(email) and email.lower() in self.host_allowed_emails
        uid_allowed = uid in self.host_allowed_uids
        is_host = (not is_anonymous) and (email_allowed or uid_allowed)

        return AuthUser(
            uid=uid,
            email=email,
            name=name,
            is_anonymous=is_anonymous,
            is_host=is_host,
        )
