import type { CardCatalogEntry, GameAction, RoomPayload, RuntimeConfig } from "../types/agricola";
import { getIdToken } from "./firebase";

export interface CardsResponse {
  ok: boolean;
  cards: CardCatalogEntry[];
  hasLocalText: boolean;
}

export interface CreateRoomInput {
  hostName?: string;
  playerNames: string[];
  seed: number | null;
  withCards: boolean;
  useDraft: boolean;
  clockMode: "realtime" | "async";
  asyncTurnHours: number;
  timeControl: {
    enabled: boolean;
    perPlayer: { initialSec: number; incrementSec: number }[];
  };
  demoMode: boolean;
  startImmediately?: boolean;
}

export interface ReclaimTokenResponse {
  ok: boolean;
  seat?: number;
  reclaimToken?: string;
  expiresAtMs?: number;
  reclaimUrl?: string;
  message?: string;
}

let currentAuthMode: "dev" | "firebase" = "dev";

export function setApiAuthMode(mode: "dev" | "firebase"): void {
  currentAuthMode = mode;
}

export function getDevUid(): string {
  const key = "agricola_dev_uid";
  let existing = window.sessionStorage.getItem(key);
  if (!existing) {
    existing =
      typeof crypto !== "undefined" && "randomUUID" in crypto
        ? `dev-${crypto.randomUUID().slice(0, 8)}`
        : `dev-${Math.random().toString(36).slice(2, 10)}`;
    window.sessionStorage.setItem(key, existing);
  }
  return existing;
}

async function authHeaders(extra?: Record<string, string>): Promise<Record<string, string>> {
  const headers: Record<string, string> = { ...extra };
  if (currentAuthMode === "firebase") {
    const token = await getIdToken();
    if (token) headers["Authorization"] = `Bearer ${token}`;
  } else {
    headers["X-Dev-Uid"] = getDevUid();
  }
  return headers;
}

export async function fetchConfig(): Promise<RuntimeConfig> {
  const res = await fetch("/api/config");
  return res.json();
}

export async function fetchCards(): Promise<CardsResponse> {
  const res = await fetch("/api/cards", { headers: await authHeaders() });
  return res.json();
}

export async function createRoom(input: CreateRoomInput): Promise<RoomPayload> {
  const res = await fetch("/api/rooms", {
    method: "POST",
    headers: await authHeaders({ "Content-Type": "application/json" }),
    body: JSON.stringify(input),
  });
  return res.json();
}

export async function fetchRoom(
  roomId: string,
  opts?: { seat?: number | null; token?: string | null; invite?: string | null }
): Promise<{ status: number; data: RoomPayload }> {
  const q = new URLSearchParams();
  if (opts?.seat !== undefined && opts.seat !== null) q.set("seat", String(opts.seat));
  if (opts?.token) q.set("token", opts.token);
  if (opts?.invite) q.set("invite", opts.invite);
  const qs = q.toString();
  const res = await fetch(`/api/rooms/${encodeURIComponent(roomId)}${qs ? `?${qs}` : ""}`, {
    headers: await authHeaders(),
  });
  const data = (await res.json()) as RoomPayload;
  return { status: res.status, data };
}

export async function joinRoom(
  roomId: string,
  inviteToken: string,
  name: string,
  slot?: number | null
): Promise<{ status: number; data: RoomPayload }> {
  const res = await fetch(`/api/rooms/${encodeURIComponent(roomId)}/join`, {
    method: "POST",
    headers: await authHeaders({ "Content-Type": "application/json" }),
    body: JSON.stringify({ inviteToken, name, slot: slot ?? null }),
  });
  const data = (await res.json()) as RoomPayload;
  return { status: res.status, data };
}

export async function leaveRoom(roomId: string): Promise<{ status: number; data: RoomPayload }> {
  const res = await fetch(`/api/rooms/${encodeURIComponent(roomId)}/leave`, {
    method: "POST",
    headers: await authHeaders({ "Content-Type": "application/json" }),
    body: JSON.stringify({}),
  });
  const data = (await res.json()) as RoomPayload;
  return { status: res.status, data };
}

export async function startRoom(
  roomId: string,
  opts: { fillEmpty?: boolean; fillWithCpu?: boolean } = {}
): Promise<{ status: number; data: RoomPayload }> {
  const res = await fetch(`/api/rooms/${encodeURIComponent(roomId)}/start`, {
    method: "POST",
    headers: await authHeaders({ "Content-Type": "application/json" }),
    body: JSON.stringify({
      fillEmpty: Boolean(opts.fillEmpty),
      fillWithCpu: Boolean(opts.fillWithCpu),
    }),
  });
  const data = (await res.json()) as RoomPayload;
  return { status: res.status, data };
}

export async function createReclaimToken(
  roomId: string,
  seat: number
): Promise<{ status: number; data: ReclaimTokenResponse }> {
  const res = await fetch(`/api/rooms/${encodeURIComponent(roomId)}/reclaim-token`, {
    method: "POST",
    headers: await authHeaders({ "Content-Type": "application/json" }),
    body: JSON.stringify({ seat }),
  });
  const data = (await res.json()) as ReclaimTokenResponse;
  return { status: res.status, data };
}

export async function reclaimSeat(
  roomId: string,
  reclaimToken: string
): Promise<{ status: number; data: RoomPayload }> {
  const res = await fetch(`/api/rooms/${encodeURIComponent(roomId)}/reclaim`, {
    method: "POST",
    headers: await authHeaders({ "Content-Type": "application/json" }),
    body: JSON.stringify({ reclaimToken }),
  });
  const data = (await res.json()) as RoomPayload;
  return { status: res.status, data };
}

export async function sendAction(
  roomId: string,
  seat: number,
  token: string | null,
  action: GameAction
): Promise<{ status: number; data: RoomPayload }> {
  const res = await fetch(`/api/rooms/${encodeURIComponent(roomId)}/action`, {
    method: "POST",
    headers: await authHeaders({ "Content-Type": "application/json" }),
    body: JSON.stringify({ seat, token, action }),
  });
  const data = (await res.json()) as RoomPayload;
  return { status: res.status, data };
}

export function openRoomEvents(roomId: string, onEvent: (ev: { event: string; version: number }) => void): EventSource {
  const es = new EventSource(`/api/rooms/${encodeURIComponent(roomId)}/events`);
  es.onmessage = (ev) => {
    try {
      const msg = JSON.parse(ev.data);
      if (msg && msg.event && msg.event !== "connected") {
        onEvent(msg);
      }
    } catch {
      // ignore keep-alive or malformed lines
    }
  };
  return es;
}
