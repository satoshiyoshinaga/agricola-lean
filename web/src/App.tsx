import { useCallback, useEffect, useRef, useState } from "react";
import { createRoom, fetchCards, fetchRoom, openRoomEvents, sendAction, type CreateRoomInput } from "./api/client";
import { DraftView } from "./components/DraftView";
import { GameScreen } from "./components/GameScreen";
import { LobbyScreen } from "./components/LobbyScreen";
import { ShareModal } from "./components/ShareModal";
import type { CardCatalogEntry, GameAction, RoomPayload } from "./types/agricola";

function formatDuration(ms: number, asyncMode: boolean): string {
  const totalSec = Math.max(0, Math.ceil(ms / 1000));
  if (asyncMode) {
    const h = Math.floor(totalSec / 3600);
    const m = Math.floor((totalSec % 3600) / 60);
    return h > 0 ? `残${h}h` : `残${m}m`;
  }
  const h = Math.floor(totalSec / 3600);
  const m = Math.floor((totalSec % 3600) / 60);
  const s = totalSec % 60;
  const pad = (n: number) => String(n).padStart(2, "0");
  return h > 0 ? `${h}:${pad(m)}:${pad(s)}` : `${pad(m)}:${pad(s)}`;
}

export function App() {
  const [cardsById, setCardsById] = useState<Map<number, CardCatalogEntry>>(new Map());
  const [hasLocalText, setHasLocalText] = useState(false);
  const [room, setRoom] = useState<RoomPayload | null>(null);
  const [seat, setSeat] = useState(0);
  const [token, setToken] = useState<string | null>(null);
  const [fetchedAtMs, setFetchedAtMs] = useState(0);
  const [nowMs, setNowMs] = useState(Date.now());
  const [creating, setCreating] = useState(false);
  const [submitting, setSubmitting] = useState(false);
  const [showShare, setShowShare] = useState(false);
  const [toast, setToast] = useState<string | null>(null);

  const toastTimer = useRef<number | null>(null);
  const roomRef = useRef<RoomPayload | null>(null);
  roomRef.current = room;

  const showToast = useCallback((msg: string, ms = 2600) => {
    setToast(msg);
    if (toastTimer.current) window.clearTimeout(toastTimer.current);
    toastTimer.current = window.setTimeout(() => setToast(null), ms);
  }, []);

  const syncUrl = useCallback((roomId: string | null, s: number, tok: string | null) => {
    if (!roomId) {
      window.history.replaceState(null, "", "/");
      return;
    }
    const q = new URLSearchParams({ room: roomId, seat: String(s) });
    if (tok) q.set("token", tok);
    window.history.replaceState(null, "", `/?${q.toString()}`);
  }, []);

  const loadRoom = useCallback(
    async (roomId: string, targetSeat: number, tok: string | null) => {
      const { status, data } = await fetchRoom(roomId, targetSeat, tok);
      if (!data.ok) {
        showToast(data.message ?? "ルーム取得に失敗しました");
        if (status === 404 || status === 403) {
          setRoom(null);
          syncUrl(null, 0, null);
        }
        return;
      }
      setRoom(data);
      setSeat(targetSeat);
      setToken(tok);
      setFetchedAtMs(Date.now());
    },
    [showToast, syncUrl]
  );

  // Initial card load + URL resume
  useEffect(() => {
    if ("serviceWorker" in navigator) {
      navigator.serviceWorker.register("/sw.js").catch(() => {});
    }
    fetchCards()
      .then((res) => {
        if (res.ok) {
          setHasLocalText(res.hasLocalText);
          setCardsById(new Map(res.cards.map((c) => [c.id, c])));
        }
      })
      .catch(() => {});

    const q = new URLSearchParams(window.location.search);
    const rid = q.get("room");
    if (rid) {
      const s = Number(q.get("seat") || "0");
      const tok = q.get("token");
      loadRoom(rid, s, tok);
    }
  }, [loadRoom]);

  // SSE subscription for current room
  const roomId = room?.roomId ?? null;
  useEffect(() => {
    if (!roomId) return;
    const es = openRoomEvents(roomId, async (ev) => {
      const prev = roomRef.current;
      await loadRoom(roomId, prev?.seat ?? seat, token);
      if (ev.event === "rotated") showToast("全員選択完了！残りのカードを左隣へ渡しました");
      else if (ev.event === "draftComplete") showToast("7枚ドラフト完了！ラウンド1開始です", 3600);
      else if (ev.event === "harvestStarted") showToast("収穫フェーズ：食料供給を開始します");
      else if (ev.event === "gameOver") showToast("14ラウンド終了！最終結果が出ました", 4000);
    });
    return () => es.close();
  }, [roomId, seat, token, loadRoom, showToast]);

  // Local clock ticker
  useEffect(() => {
    const id = window.setInterval(() => setNowMs(Date.now()), 500);
    return () => window.clearInterval(id);
  }, []);

  async function handleCreateRoom(input: CreateRoomInput) {
    setCreating(true);
    try {
      const data = await createRoom(input);
      if (!data.ok) {
        showToast(data.message ?? "ルーム作成に失敗しました");
        return;
      }
      const firstTok = data.seatTokens?.[0] ?? null;
      setRoom(data);
      setSeat(0);
      setToken(firstTok);
      setFetchedAtMs(Date.now());
      syncUrl(data.roomId, 0, firstTok);
      window.scrollTo(0, 0);
      showToast(
        input.withCards
          ? "席順をランダム決定してドラフトを開始しました！"
          : "席順をランダム決定して本戦R1を開始しました！"
      );
    } finally {
      setCreating(false);
    }
  }

  async function dispatchAction(action: GameAction) {
    if (!room || submitting) return;
    setSubmitting(true);
    try {
      const { data } = await sendAction(room.roomId, seat, token, action);
      if (!data.ok) {
        showToast(data.message ?? "操作を実行できませんでした", 3200);
        return;
      }
      setRoom(data);
      setFetchedAtMs(Date.now());
      if (data.event === "rotated") showToast("全員確定！残りのカードを左隣へ渡しました");
      else if (data.event === "draftComplete") showToast("7枚ドラフト完了！本戦R1開始です", 3600);
      else if (data.event === "harvestStarted") showToast("収穫フェーズ：食料供給を開始します");
      else if (data.event === "gameOver") showToast("14ラウンド終了！最終順位が確定しました", 4000);
    } finally {
      setSubmitting(false);
    }
  }

  function handleSwitchSeat(nextSeat: number) {
    if (!room || !room.demoMode) return;
    syncUrl(room.roomId, nextSeat, token);
    loadRoom(room.roomId, nextSeat, token);
  }

  function handleBackToLobby() {
    setRoom(null);
    setShowShare(false);
    syncUrl(null, 0, null);
  }

  function formatClock(idx: number): { text: string; low: boolean } {
    if (!room || !room.timeEnabled) return { text: "∞", low: false };
    const clk = room.clocks[idx];
    if (!clk) return { text: "--:--", low: false };
    const asyncMode = room.clockMode === "async";
    if (asyncMode) {
      if (!clk.running) return { text: "待機", low: false };
      const rem = clk.deadlineMs !== null ? Math.max(0, clk.deadlineMs - nowMs) : clk.remainingMs;
      return { text: formatDuration(rem, true), low: rem < 3600 * 1000 };
    }
    const rem = clk.running
      ? Math.max(0, clk.remainingMs - Math.max(0, nowMs - fetchedAtMs))
      : clk.remainingMs;
    return { text: formatDuration(rem, false), low: rem < 120 * 1000 };
  }

  return (
    <>
      {!room ? (
        <LobbyScreen
          cardCount={cardsById.size}
          hasLocalText={hasLocalText}
          creating={creating}
          onCreate={handleCreateRoom}
        />
      ) : room.phaseKind === "draft" ? (
        <DraftView
          room={room}
          cardsById={cardsById}
          submitting={submitting}
          onDraftPick={(occupation, minor) =>
            dispatchAction({ draftPick: { player: seat, occupation, minor } })
          }
          onSwitchSeat={handleSwitchSeat}
          onOpenShare={() => setShowShare(true)}
          onBackToLobby={handleBackToLobby}
          formatClock={formatClock}
        />
      ) : (
        <GameScreen
          room={room}
          cardsById={cardsById}
          submitting={submitting}
          onPlaceWorker={(space, opt) =>
            dispatchAction({ placeWorker: { player: seat, space, opt } })
          }
          onResolveChoice={(choice) =>
            dispatchAction({ resolveChoice: { player: seat, choice } })
          }
          onConvertToFood={(conv, count) =>
            dispatchAction({ convertToFood: { player: seat, conv, count } })
          }
          onReleaseAnimal={(anim, count) =>
            dispatchAction({ releaseAnimal: { player: seat, anim, count } })
          }
          onUseCardAbility={(cardId, arg) =>
            dispatchAction({ useCardAbility: { player: seat, cardId, arg } })
          }
          onUseHarvestCard={(cardId, arg) =>
            dispatchAction({ useHarvestCard: { player: seat, cardId, arg } })
          }
          onUseWorkshop={(workshop, planeExtraWood) =>
            dispatchAction({
              useWorkshopHarvest: { player: seat, workshop, planeExtraWood },
            })
          }
          onConfirmFeeding={() => dispatchAction({ confirmFeeding: { player: seat } })}
          onSwitchSeat={handleSwitchSeat}
          onOpenShare={() => setShowShare(true)}
          onBackToLobby={handleBackToLobby}
          formatClock={formatClock}
        />
      )}

      {showShare && room && (
        <ShareModal room={room} onClose={() => setShowShare(false)} onToast={showToast} />
      )}
      {toast && (
        <div className="toast" role="status" aria-live="polite">
          {toast}
        </div>
      )}
    </>
  );
}
