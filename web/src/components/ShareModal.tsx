import { useState } from "react";
import { createReclaimToken } from "../api/client";
import type { RoomPayload } from "../types/agricola";

interface ShareModalProps {
  room: RoomPayload;
  onClose: () => void;
  onToast: (msg: string) => void;
}

export function ShareModal({ room, onClose, onToast }: ShareModalProps) {
  const urls = room.shareUrls || [];
  const [issued, setIssued] = useState<Record<number, string>>({});
  const [issuingSeat, setIssuingSeat] = useState<number | null>(null);

  async function copy(url: string, label = "リンクをコピーしました") {
    try {
      await navigator.clipboard.writeText(url);
      onToast(label);
    } catch {
      window.prompt("このURLをコピーしてください", url);
    }
  }

  async function issueReclaim(seat: number) {
    setIssuingSeat(seat);
    try {
      const { data } = await createReclaimToken(room.roomId, seat);
      if (!data.ok || !data.reclaimUrl) {
        onToast(data.message ?? "再参加リンクの発行に失敗しました");
        return;
      }
      setIssued((prev) => ({ ...prev, [seat]: data.reclaimUrl! }));
      await copy(data.reclaimUrl, `席${seat + 1}の再参加リンクをコピーしました`);
    } finally {
      setIssuingSeat(null);
    }
  }

  return (
    <div
      className="modal-backdrop"
      onClick={(e) => {
        if (e.target === e.currentTarget) onClose();
      }}
    >
      <div className="modal-sheet">
        <div className="panel-title">
          <span>招待・再参加リンク（ルーム #{room.roomId}）</span>
          <button type="button" className="btn btn-secondary btn-small" onClick={onClose}>
            閉じる
          </button>
        </div>

        {room.status === "waiting" && room.inviteUrl && (
          <div>
            <p className="muted xsmall" style={{ margin: "0 0 6px" }}>
              グループチャットへ1回貼るだけで参加できます。
            </p>
            <div className="share-url" style={{ marginBottom: 8 }}>
              {room.inviteUrl}
            </div>
            <button
              type="button"
              className="btn btn-primary"
              onClick={() => copy(room.inviteUrl!, "グループ招待リンクをコピーしました")}
            >
              招待リンクをコピー
            </button>
          </div>
        )}

        {room.status !== "waiting" && room.isHost && (
          <>
            <p className="muted xsmall" style={{ margin: 0 }}>
              端末変更や LINE/X アプリ内ブラウザ→Safari 移行時は、該当席の「再参加リンク発行」（1回限り・24h有効）を個別DMで送ってください。
            </p>
            {room.seatNames.map((name, idx) => (
              <div className="share-row" key={idx}>
                <div style={{ minWidth: 0, flex: 1 }}>
                  <div>
                    <strong>
                      席{idx + 1}: {name}
                    </strong>{" "}
                    {idx === 0 && <span className="muted xsmall">（スタP）</span>}
                  </div>
                  {issued[idx] && <div className="share-url">{issued[idx]}</div>}
                </div>
                <div style={{ display: "flex", flexDirection: "column", gap: 4, flexShrink: 0 }}>
                  {issued[idx] && (
                    <button
                      type="button"
                      className="btn btn-primary btn-small"
                      style={{ width: "auto" }}
                      onClick={() => copy(issued[idx], `席${idx + 1}の再参加リンクをコピーしました`)}
                    >
                      コピー
                    </button>
                  )}
                  <button
                    type="button"
                    className="btn btn-secondary btn-small"
                    disabled={issuingSeat === idx}
                    onClick={() => issueReclaim(idx)}
                  >
                    {issuingSeat === idx ? "発行中" : issued[idx] ? "再発行" : "再参加リンク発行"}
                  </button>
                </div>
              </div>
            ))}
          </>
        )}

        {urls.length > 0 && (
          <>
            <div className="section-label">ローカル試遊用（席直接リンク）</div>
            {urls.map((url, idx) => (
              <div className="share-row" key={`legacy-${idx}`}>
                <div style={{ minWidth: 0, flex: 1 }}>
                  <strong>
                    席{idx + 1}: {room.seatNames[idx]}
                  </strong>
                  <div className="share-url">{url}</div>
                </div>
                <button
                  type="button"
                  className="btn btn-secondary btn-small"
                  onClick={() => copy(url, "招待リンクをコピーしました")}
                >
                  コピー
                </button>
              </div>
            ))}
          </>
        )}

        {room.status !== "waiting" && !room.isHost && urls.length === 0 && (
          <p className="muted small">再参加リンクの発行はホストのみ実行できます。</p>
        )}
      </div>
    </div>
  );
}
