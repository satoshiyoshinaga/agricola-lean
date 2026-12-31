import { useState } from "react";
import type { RoomPayload } from "../types/agricola";

interface WaitingRoomProps {
  room: RoomPayload;
  submitting: boolean;
  onJoin: (name: string, slot: number | null) => void;
  onLeave: () => void;
  onStart: (opts: { fillEmpty: boolean; fillWithCpu: boolean }) => void;
  onBackToLobby: () => void;
  onToast: (msg: string) => void;
}

export function WaitingRoom({
  room,
  submitting,
  onJoin,
  onLeave,
  onStart,
  onBackToLobby,
  onToast,
}: WaitingRoomProps) {
  const slots = room.lobbySlots ?? [];
  const occupiedCount = slots.filter((s) => s.uid !== null).length;
  const mySlot = room.mySlot ?? null;
  const myCurrentName = mySlot !== null ? slots[mySlot]?.name ?? "" : "";

  const [name, setName] = useState(myCurrentName);
  const [selectedSlot, setSelectedSlot] = useState<number | null>(mySlot);
  const [fillEmpty, setFillEmpty] = useState(room.demoMode);
  const [fillWithCpu, setFillWithCpu] = useState(false);

  async function copyInvite() {
    const url = room.inviteUrl;
    if (!url) return;
    try {
      await navigator.clipboard.writeText(url);
      onToast("グループ招待リンクをコピーしました");
    } catch {
      window.prompt("このURLをコピーしてください", url);
    }
  }

  const modeLabel = room.withCards ? "E/I/K 7枚ドラフト" : "カードなし本戦";
  const timeLabel = !room.timeEnabled
    ? "時間無制限"
    : room.clockMode === "async"
    ? `非同期（1手${room.asyncTurnHours}時間）`
    : "持ち時間制";

  const emptyCount = Math.max(0, 5 - occupiedCount);
  const canStart = room.isHost && !submitting && (occupiedCount >= 5 || fillEmpty || fillWithCpu);

  return (
    <div className="container">
      <header className="lobby-header">
        <h1>着席ロビー</h1>
        <p>
          ルーム #{room.roomId} ・ {modeLabel} ・ {timeLabel}
        </p>
      </header>

      {room.inviteUrl && (
        <section className="panel">
          <h2 className="panel-title">グループ招待リンク（1本）</h2>
          <p className="muted xsmall" style={{ margin: "0 0 8px" }}>
            LINE や X のグループにこのリンクを1回貼るだけで参加できます（ログイン不要）。
          </p>
          <div className="share-url" style={{ marginBottom: 8 }}>
            {room.inviteUrl}
          </div>
          <button type="button" className="btn btn-primary" onClick={copyInvite}>
            招待リンクをコピー
          </button>
        </section>
      )}

      <section className="panel">
        <h2 className="panel-title">
          <span>着席状況（{occupiedCount}/5人）</span>
          <button type="button" className="btn btn-secondary btn-small" onClick={onBackToLobby}>
            ロビー
          </button>
        </h2>
        <div className="card-list">
          {slots.map((s) => {
            const occupied = s.uid !== null;
            const isMine = mySlot === s.slot;
            const canPick = !occupied || isMine;
            return (
              <button
                key={s.slot}
                type="button"
                className={`player-card ${selectedSlot === s.slot ? "selected" : ""}`}
                disabled={!canPick}
                onClick={() => canPick && setSelectedSlot(s.slot)}
                style={{ cursor: canPick ? "pointer" : "default", opacity: occupied && !isMine ? 0.9 : 1 }}
              >
                <div style={{ display: "flex", justifyContent: "space-between", alignItems: "center", gap: 6 }}>
                  <div>
                    <strong>席枠 {s.slot + 1}</strong>{" "}
                    {occupied ? (
                      <span>{s.name}</span>
                    ) : (
                      <span className="muted">空き</span>
                    )}
                  </div>
                  <div className="card-badges">
                    {s.isHost && <span className="badge deck-E">ホスト</span>}
                    {isMine && <span className="badge vp">あなた</span>}
                    {!occupied && selectedSlot === s.slot && <span className="badge pick">選択中</span>}
                  </div>
                </div>
              </button>
            );
          })}
        </div>
      </section>

      <section className="panel">
        <h2 className="panel-title">{mySlot !== null ? "表示名の変更・席移動" : "参加して着席する"}</h2>
        <div className="field-row">
          <label className="field-label" htmlFor="join-player-name">
            名前
          </label>
          <input
            id="join-player-name"
            name="joinPlayerName"
            type="text"
            maxLength={16}
            placeholder="例: さとし"
            value={name}
            onChange={(e) => setName(e.target.value)}
          />
        </div>
        <div className="btn-row" style={{ marginTop: 8 }}>
          <button
            type="button"
            className="btn btn-primary"
            disabled={submitting || name.trim().length === 0}
            onClick={() => onJoin(name.trim(), selectedSlot)}
          >
            {mySlot !== null ? "更新する" : "着席する"}
          </button>
          {mySlot !== null && !room.isHost ? (
            <button
              type="button"
              className="btn btn-secondary"
              disabled={submitting}
              onClick={onLeave}
            >
              席を離れる
            </button>
          ) : (
            <button type="button" className="btn btn-secondary" disabled onClick={() => {}}>
              {room.isHost ? "ホスト着席済" : "席枠は自動"}
            </button>
          )}
        </div>
      </section>

      {room.isHost ? (
        <section className="panel">
          <h2 className="panel-title">ゲーム開始（ホスト操作）</h2>
          {occupiedCount < 5 && (
            <>
              <label className="toggle-row" htmlFor="fill-with-cpu" style={{ marginBottom: 8 }}>
                <span className="small">空き枠を CPU 席（自動プレイ）にして開始（+{emptyCount}席）</span>
                <input
                  id="fill-with-cpu"
                  name="fillWithCpu"
                  type="checkbox"
                  checked={fillWithCpu}
                  onChange={(e) => {
                    setFillWithCpu(e.target.checked);
                    if (e.target.checked) setFillEmpty(false);
                  }}
                />
              </label>
              {room.demoMode && (
                <label className="toggle-row" htmlFor="fill-empty-slots" style={{ marginBottom: 10 }}>
                  <span className="small">空き枠を手動テスト席（プレイヤーN）にして開始</span>
                  <input
                    id="fill-empty-slots"
                    name="fillEmptySlots"
                    type="checkbox"
                    checked={fillEmpty}
                    onChange={(e) => {
                      setFillEmpty(e.target.checked);
                      if (e.target.checked) setFillWithCpu(false);
                    }}
                  />
                </label>
              )}
            </>
          )}
          <button
            type="button"
            className="btn btn-primary"
            disabled={!canStart}
            onClick={() => onStart({ fillEmpty, fillWithCpu })}
          >
            {submitting
              ? "開始中..."
              : occupiedCount < 5 && fillWithCpu
              ? `席順シャッフル＆ゲーム開始 (${occupiedCount}人 + CPU ${emptyCount})`
              : `席順シャッフル＆ゲーム開始 (${occupiedCount}/5人)`}
          </button>
        </section>
      ) : (
        <div className="banner">
          <strong>ホストの開始待ちです</strong>
          5人揃ってホストが開始すると、席順をランダム決定して自動で画面が切り替わります。
        </div>
      )}
    </div>
  );
}
