import { useCallback, useEffect, useRef, useState } from "react";
import type { User } from "firebase/auth";
import {
  createRoom,
  fetchCards,
  fetchConfig,
  fetchRoom,
  joinRoom,
  leaveRoom,
  openRoomEvents,
  reclaimSeat,
  sendAction,
  setApiAuthMode,
  startRoom,
  type CreateRoomInput,
} from "./api/client";
import {
  ensureAnonymousSignIn,
  initFirebase,
  isFirebaseReady,
  onAuthState,
  signInHostWithGoogle,
  signOutAuth,
  subscribeRoomFirestore,
} from "./api/firebase";
import { DraftView } from "./components/DraftView";
import { GameScreen } from "./components/GameScreen";
import { InAppBrowserBanner } from "./components/InAppBrowserBanner";
import { LobbyScreen } from "./components/LobbyScreen";
import { ShareModal } from "./components/ShareModal";
import { WaitingRoom } from "./components/WaitingRoom";
import type {
  CardCatalogEntry,
  GameAction,
  PlayingRoomPayload,
  RoomPayload,
} from "./types/agricola";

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

function isPlayingPayload(r: RoomPayload): r is PlayingRoomPayload {
  return r.status !== "waiting" && r.publicView !== null && r.privateHand !== null;
}

export function App() {
  const [configReady, setConfigReady] = useState(false);
  const [authMode, setAuthMode] = useState<"dev" | "firebase">("dev");
  const [storageMode, setStorageMode] = useState<"memory" | "firestore">("memory");
  const [authUser, setAuthUser] = useState<User | null>(null);
  const [authBusy, setAuthBusy] = useState(false);

  const [cardsById, setCardsById] = useState<Map<number, CardCatalogEntry>>(new Map());
  const [hasLocalText, setHasLocalText] = useState(false);
  const [room, setRoom] = useState<RoomPayload | null>(null);
  const [inviteToken, setInviteToken] = useState<string | null>(null);
  const [seat, setSeat] = useState(0);
  const [legacyToken, setLegacyToken] = useState<string | null>(null);
  const [fetchedAtMs, setFetchedAtMs] = useState(0);
  const [nowMs, setNowMs] = useState(Date.now());
  const [creating, setCreating] = useState(false);
  const [submitting, setSubmitting] = useState(false);
  const [showShare, setShowShare] = useState(false);
  const [toast, setToast] = useState<string | null>(null);

  const toastTimer = useRef<number | null>(null);
  const roomRef = useRef<RoomPayload | null>(null);
  roomRef.current = room;
  const initDoneRef = useRef(false);

  const showToast = useCallback((msg: string, ms = 2600) => {
    setToast(msg);
    if (toastTimer.current) window.clearTimeout(toastTimer.current);
    toastTimer.current = window.setTimeout(() => setToast(null), ms);
  }, []);

  const syncUrl = useCallback(
    (
      roomId: string | null,
      opts?: { seat?: number | null; token?: string | null; invite?: string | null }
    ) => {
      if (!roomId) {
        window.history.replaceState(null, "", "/");
        return;
      }
      const q = new URLSearchParams({ room: roomId });
      if (opts?.invite) q.set("invite", opts.invite);
      if (opts?.seat !== undefined && opts?.seat !== null && opts?.token) {
        q.set("seat", String(opts.seat));
        q.set("token", opts.token);
      }
      window.history.replaceState(null, "", `/?${q.toString()}`);
    },
    []
  );

  const loadCards = useCallback(() => {
    fetchCards()
      .then((res) => {
        if (res.ok) {
          setHasLocalText(res.hasLocalText);
          setCardsById(new Map(res.cards.map((c) => [c.id, c])));
        }
      })
      .catch(() => {});
  }, []);

  const loadRoom = useCallback(
    async (
      roomId: string,
      opts?: { seat?: number | null; token?: string | null; invite?: string | null }
    ) => {
      const { status, data } = await fetchRoom(roomId, opts);
      if (!data.ok) {
        showToast(data.message ?? "ルーム取得に失敗しました");
        if (status === 404 || status === 403) {
          setRoom(null);
          syncUrl(null);
        }
        return;
      }
      setRoom(data);
      setSeat(data.seat);
      if (opts?.token !== undefined) setLegacyToken(opts.token);
      if (opts?.invite !== undefined) setInviteToken(opts.invite);
      setFetchedAtMs(Date.now());
    },
    [showToast, syncUrl]
  );

  // Initial config, Firebase init, cards, and URL entry handling
  useEffect(() => {
    if (initDoneRef.current) return;
    initDoneRef.current = true;

    if ("serviceWorker" in navigator) {
      navigator.serviceWorker.register("/sw.js").catch(() => {});
    }

    (async () => {
      let mode: "dev" | "firebase" = "dev";
      let store: "memory" | "firestore" = "memory";
      try {
        const cfg = await fetchConfig();
        if (cfg.ok) {
          mode = cfg.authMode;
          store = cfg.storageMode;
          setAuthMode(mode);
          setStorageMode(store);
          setApiAuthMode(mode);
          if (mode === "firebase") {
            initFirebase(cfg.firebaseConfig);
          }
        }
      } catch {
        // fallback to dev/memory
      }

      const q = new URLSearchParams(window.location.search);
      const rid = q.get("room");
      const inv = q.get("invite");
      const reclaim = q.get("reclaim");
      const legacySeat = q.get("seat");
      const tok = q.get("token");

      if (mode === "firebase" && isFirebaseReady()) {
        onAuthState((u) => {
          setAuthUser(u);
          if (u) loadCards();
        });
        if (rid && (inv || reclaim)) {
          try {
            await ensureAnonymousSignIn();
          } catch (err) {
            showToast(`認証の初期化に失敗しました: ${String(err)}`, 4000);
          }
        }
      } else {
        loadCards();
      }

      if (rid && reclaim) {
        const { data } = await reclaimSeat(rid, reclaim);
        if (!data.ok) {
          showToast(data.message ?? "再参加リンクが無効または期限切れです", 3600);
          syncUrl(null);
        } else {
          setRoom(data);
          setSeat(data.seat);
          setFetchedAtMs(Date.now());
          syncUrl(rid);
          showToast(`席${data.seat + 1}に再接続しました！`);
        }
      } else if (rid) {
        if (inv) setInviteToken(inv);
        await loadRoom(rid, {
          seat: legacySeat !== null ? Number(legacySeat) : null,
          token: tok,
          invite: inv,
        });
      }

      setConfigReady(true);
    })();
  }, [loadCards, loadRoom, showToast, syncUrl]);

  // Real-time sync: Firestore onSnapshot (production) or SSE (local memory mode)
  const roomId = room?.roomId ?? null;
  const roomStatus = room?.status ?? null;
  const isRoomMember = Boolean(room?.isHost || (room?.mySlot !== null && room?.mySlot !== undefined) || roomStatus !== "waiting");
  const activeUid = authUser?.uid ?? null;

  useEffect(() => {
    if (!roomId || !configReady) return;

    if (storageMode === "firestore" && isFirebaseReady() && activeUid && isRoomMember) {
      return subscribeRoomFirestore(
        roomId,
        activeUid,
        (pubUpdate) => {
          setRoom((prev) => {
            if (!prev || prev.roomId !== roomId) return prev;
            if (pubUpdate.version < prev.version) return prev;
            const nextMySlot =
              pubUpdate.lobbySlots?.find((s) => s.uid === activeUid)?.slot ?? prev.mySlot;
            if (prev.status === "waiting" && pubUpdate.status === "playing") {
              showToast("ゲームが開始されました！", 3000);
            }
            return {
              ...prev,
              ...pubUpdate,
              mySlot: nextMySlot,
            };
          });
          setFetchedAtMs(Date.now());
        },
        (handUpdate) => {
          setRoom((prev) => {
            if (!prev || prev.roomId !== roomId) return prev;
            return {
              ...prev,
              seat: handUpdate.seat,
              privateHand: handUpdate.privateHand,
            };
          });
          setSeat(handUpdate.seat);
        }
      );
    }

    if (storageMode === "memory") {
      const es = openRoomEvents(roomId, async (ev) => {
        const prev = roomRef.current;
        await loadRoom(roomId, {
          seat: prev?.demoMode ? prev.seat : null,
          token: legacyToken,
          invite: inviteToken,
        });
        if (ev.event === "lobbyUpdated") showToast("着席状況が更新されました", 1800);
        else if (ev.event === "gameStarted") showToast("ゲームが開始されました！", 3000);
        else if (ev.event === "rotated") showToast("全員選択完了！残りのカードを左隣へ渡しました");
        else if (ev.event === "draftComplete") showToast("7枚ドラフト完了！ラウンド1開始です", 3600);
        else if (ev.event === "harvestStarted") showToast("収穫フェーズ：食料供給を開始します");
        else if (ev.event === "gameOver") showToast("14ラウンド終了！最終結果が出ました", 4000);
      });
      return () => es.close();
    }
    return undefined;
  }, [roomId, roomStatus, isRoomMember, storageMode, configReady, activeUid, legacyToken, inviteToken, loadRoom, showToast]);

  // Local clock ticker
  useEffect(() => {
    const id = window.setInterval(() => setNowMs(Date.now()), 500);
    return () => window.clearInterval(id);
  }, []);

  async function handleGoogleSignIn() {
    setAuthBusy(true);
    try {
      const u = await signInHostWithGoogle();
      setAuthUser(u);
      loadCards();
      showToast(`${u.email ?? "Googleアカウント"} でログインしました`);
    } catch (err) {
      showToast(`ログインに失敗しました: ${String(err)}`, 3600);
    } finally {
      setAuthBusy(false);
    }
  }

  async function handleSignOut() {
    setAuthBusy(true);
    try {
      await signOutAuth();
      setAuthUser(null);
      setRoom(null);
      syncUrl(null);
      showToast("ログアウトしました");
    } finally {
      setAuthBusy(false);
    }
  }

  async function handleCreateRoom(input: CreateRoomInput) {
    setCreating(true);
    try {
      const data = await createRoom(input);
      if (!data.ok) {
        showToast(data.message ?? "ルーム作成に失敗しました");
        return;
      }
      setRoom(data);
      setSeat(data.seat);
      const firstTok = data.seatTokens?.[0] ?? null;
      setLegacyToken(firstTok);
      setInviteToken(null);
      setFetchedAtMs(Date.now());
      if (data.status === "waiting") {
        syncUrl(data.roomId);
        showToast("着席ロビーを作成しました！招待リンクをグループに共有してください");
      } else {
        syncUrl(data.roomId, { seat: 0, token: firstTok });
        showToast(
          input.withCards
            ? "席順をランダム決定してドラフトを開始しました！"
            : "席順をランダム決定して本戦R1を開始しました！"
        );
      }
      window.scrollTo(0, 0);
    } finally {
      setCreating(false);
    }
  }

  async function handleJoinLobby(name: string, slot: number | null) {
    if (!room || submitting) return;
    setSubmitting(true);
    try {
      if (authMode === "firebase" && isFirebaseReady() && !authUser) {
        await ensureAnonymousSignIn();
      }
      const { data } = await joinRoom(room.roomId, inviteToken ?? "", name, slot);
      if (!data.ok) {
        showToast(data.message ?? "着席に失敗しました", 3200);
        return;
      }
      setRoom(data);
      setSeat(data.seat);
      showToast("着席情報を更新しました");
    } finally {
      setSubmitting(false);
    }
  }

  async function handleLeaveLobby() {
    if (!room || submitting) return;
    setSubmitting(true);
    try {
      const { data } = await leaveRoom(room.roomId);
      if (!data.ok) {
        showToast(data.message ?? "退席に失敗しました", 3200);
        return;
      }
      setRoom(data);
      showToast("席を離れました");
    } finally {
      setSubmitting(false);
    }
  }

  async function handleStartRoom(opts: { fillEmpty: boolean; fillWithCpu: boolean }) {
    if (!room || submitting) return;
    setSubmitting(true);
    try {
      const { data } = await startRoom(room.roomId, opts);
      if (!data.ok) {
        showToast(data.message ?? "ゲーム開始に失敗しました", 3200);
        return;
      }
      setRoom(data);
      setSeat(data.seat);
      setFetchedAtMs(Date.now());
      syncUrl(data.roomId);
      window.scrollTo(0, 0);
      showToast(
        data.withCards
          ? "席順をランダム決定して7枚ドラフトを開始しました！"
          : "席順をランダム決定して本戦R1を開始しました！"
      );
    } finally {
      setSubmitting(false);
    }
  }

  async function dispatchAction(action: GameAction) {
    if (!room || submitting) return;
    setSubmitting(true);
    try {
      const { data } = await sendAction(room.roomId, seat, legacyToken, action);
      if (!data.ok) {
        showToast(data.message ?? "操作を実行できませんでした", 3200);
        return;
      }
      setRoom(data);
      setSeat(data.seat);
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
    syncUrl(room.roomId, { seat: nextSeat, token: legacyToken });
    loadRoom(room.roomId, { seat: nextSeat, token: legacyToken });
  }

  function handleBackToLobby() {
    setRoom(null);
    setInviteToken(null);
    setLegacyToken(null);
    setShowShare(false);
    syncUrl(null);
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
      <InAppBrowserBanner />

      {!configReady ? (
        <div className="container">
          <div className="empty-state">読み込み中...</div>
        </div>
      ) : !room ? (
        <LobbyScreen
          cardCount={cardsById.size}
          hasLocalText={hasLocalText}
          authMode={authMode}
          authUser={authUser}
          authBusy={authBusy}
          creating={creating}
          onGoogleSignIn={handleGoogleSignIn}
          onSignOut={handleSignOut}
          onCreate={handleCreateRoom}
        />
      ) : room.status === "waiting" ? (
        <WaitingRoom
          room={room}
          submitting={submitting}
          onJoin={handleJoinLobby}
          onLeave={handleLeaveLobby}
          onStart={handleStartRoom}
          onBackToLobby={handleBackToLobby}
          onToast={showToast}
        />
      ) : isPlayingPayload(room) && room.phaseKind === "draft" ? (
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
      ) : isPlayingPayload(room) ? (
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
      ) : null}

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
