import type { RoomPayload } from "../types/agricola";

interface ShareModalProps {
  room: RoomPayload;
  onClose: () => void;
  onToast: (msg: string) => void;
}

export function ShareModal({ room, onClose, onToast }: ShareModalProps) {
  const urls = room.shareUrls || [];

  async function copy(url: string) {
    try {
      await navigator.clipboard.writeText(url);
      onToast("招待リンクをコピーしました");
    } catch {
      window.prompt("このURLをコピーしてください", url);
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
          <span>各席の招待リンク（ルーム #{room.roomId}）</span>
          <button type="button" className="btn btn-secondary btn-small" onClick={onClose}>
            閉じる
          </button>
        </div>
        {urls.length === 0 ? (
          <p className="muted small">招待リンクはホストまたは試遊モードのみ表示できます。</p>
        ) : (
          <>
            <p className="muted xsmall" style={{ margin: 0 }}>
              同じWi-Fi内のスマホで開く場合は、起動時に <code>--host 0.0.0.0</code> を使い、MacのローカルIPアドレスでアクセスしてください。
            </p>
            {urls.map((url, idx) => (
              <div className="share-row" key={idx}>
                <div style={{ minWidth: 0, flex: 1 }}>
                  <div>
                    <strong>
                      席{idx + 1}: {room.seatNames[idx]}
                    </strong>{" "}
                    {idx === 0 && <span className="muted xsmall">（スタP）</span>}
                  </div>
                  <div className="share-url">{url}</div>
                </div>
                <button
                  type="button"
                  className="btn btn-secondary btn-small"
                  onClick={() => copy(url)}
                >
                  コピー
                </button>
              </div>
            ))}
          </>
        )}
      </div>
    </div>
  );
}
