import type { CardCatalogEntry, GameAction, RoomPayload } from "../types/agricola";

export interface CardsResponse {
  ok: boolean;
  cards: CardCatalogEntry[];
  hasLocalText: boolean;
}

export interface CreateRoomInput {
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
}

export async function fetchCards(): Promise<CardsResponse> {
  const res = await fetch("/api/cards");
  return res.json();
}

export async function createRoom(input: CreateRoomInput): Promise<RoomPayload> {
  const res = await fetch("/api/rooms", {
    method: "POST",
    headers: { "Content-Type": "application/json" },
    body: JSON.stringify(input),
  });
  return res.json();
}

export async function fetchRoom(roomId: string, seat: number, token: string | null): Promise<{ status: number; data: RoomPayload }> {
  const q = new URLSearchParams({ seat: String(seat) });
  if (token) q.set("token", token);
  const res = await fetch(`/api/rooms/${encodeURIComponent(roomId)}?${q.toString()}`);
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
    headers: { "Content-Type": "application/json" },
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
