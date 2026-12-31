import { useState } from "react";
import { shortSeatLabel, type CardCatalogEntry, type PlayingRoomPayload } from "../types/agricola";
import { CardItem } from "./CardItem";

interface DraftViewProps {
  room: PlayingRoomPayload;
  cardsById: Map<number, CardCatalogEntry>;
  submitting: boolean;
  onDraftPick: (occId: number, minorId: number) => void;
  onSwitchSeat: (seat: number) => void;
  onOpenShare: () => void;
  onBackToLobby: () => void;
  formatClock: (idx: number) => { text: string; low: boolean };
}

export function DraftView({
  room,
  cardsById,
  submitting,
  onDraftPick,
  onSwitchSeat,
  onOpenShare,
  onBackToLobby,
  formatClock,
}: DraftViewProps) {
  const [tab, setTab] = useState<"occ" | "minor" | "hand" | "table">("occ");
  const [selectedOcc, setSelectedOcc] = useState<number | null>(null);
  const [selectedMinor, setSelectedMinor] = useState<number | null>(null);

  const draftRound = typeof room.phaseValue === "number" ? room.phaseValue : 1;
  const pv = room.privateHand;
  const pubPlayers = room.publicView.playerViews;
  const alreadyPicked = pv.draftPicked;
  const myName = room.seatNames[room.seat];

  const validOcc = selectedOcc !== null && pv.draftOccPack.includes(selectedOcc) ? selectedOcc : null;
  const validMinor =
    selectedMinor !== null && pv.draftMinorPack.includes(selectedMinor) ? selectedMinor : null;
  const canSubmit = !alreadyPicked && validOcc !== null && validMinor !== null && !submitting;

  const selOccName = validOcc !== null ? cardsById.get(validOcc)?.nameJa ?? `#${validOcc}` : "未選択";
  const selMinName =
    validMinor !== null ? cardsById.get(validMinor)?.nameJa ?? `#${validMinor}` : "未選択";

  return (
    <>
      <header className="room-header">
        <div className="room-header-inner">
          <div className="header-top">
            <span className="phase-badge">ドラフト {draftRound}/6巡（7枚目は自動）</span>
            <div className="header-actions">
              <button type="button" className="btn btn-secondary" onClick={onOpenShare}>
                招待
              </button>
              <button type="button" className="btn btn-secondary" onClick={onBackToLobby}>
                ロビー
              </button>
            </div>
          </div>
          <div className="clocks-strip">
            {room.clocks.map((_, idx) => {
              const ppv = pubPlayers[idx];
              const clk = formatClock(idx);
              return (
                <button
                  key={idx}
                  type="button"
                  className={`seat-chip ${idx === room.seat ? "current" : ""} ${
                    ppv.draftPicked ? "picked" : ""
                  } ${room.demoMode ? "clickable" : ""}`}
                  title={`${idx + 1}:${room.seatNames[idx]}`}
                  onClick={() => room.demoMode && onSwitchSeat(idx)}
                >
                  <div className="seat-chip-name">
                    {idx + 1}:{shortSeatLabel(room.seatNames[idx])}
                  </div>
                  <div className={`seat-chip-time ${clk.low ? "low" : ""}`}>{clk.text}</div>
                  <div className="seat-chip-status">{ppv.draftPicked ? "済" : "選択中"}</div>
                </button>
              );
            })}
          </div>
        </div>
      </header>

      <main className="room-main draft-pad">
        {alreadyPicked && (
          <div className="banner">
            <strong>{myName} の選択は確定済みです</strong>
            他家 {pubPlayers.filter((p) => !p.draftPicked).length}人 の選択待ちです
            {room.demoMode ? "（上部の席タブで他家へ切替可能）" : "（全員確定すると自動で次の巡へ進みます）"}
          </div>
        )}

        <div className="tabs">
          <button
            type="button"
            className={`tab-btn ${tab === "occ" ? "active" : ""}`}
            onClick={() => setTab("occ")}
          >
            職業 ({pv.draftOccPack.length})
          </button>
          <button
            type="button"
            className={`tab-btn ${tab === "minor" ? "active" : ""}`}
            onClick={() => setTab("minor")}
          >
            小進歩 ({pv.draftMinorPack.length})
          </button>
          <button
            type="button"
            className={`tab-btn ${tab === "hand" ? "active" : ""}`}
            onClick={() => setTab("hand")}
          >
            獲得 ({pv.handOccupations.length + pv.handMinors.length})
          </button>
          <button
            type="button"
            className={`tab-btn ${tab === "table" ? "active" : ""}`}
            onClick={() => setTab("table")}
          >
            卓状況
          </button>
        </div>

        {tab === "occ" && (
          <div className="card-list">
            {pv.draftOccPack.map((cid) => (
              <CardItem
                key={cid}
                cardId={cid}
                card={cardsById.get(cid)}
                kindClass="occ"
                selected={validOcc === cid}
                interactive={!alreadyPicked}
                badgeLabel={validOcc === cid ? "選択中" : undefined}
                onClick={() => {
                  const next = validOcc === cid ? null : cid;
                  setSelectedOcc(next);
                  if (next !== null && validMinor === null) setTab("minor");
                }}
              />
            ))}
          </div>
        )}

        {tab === "minor" && (
          <div className="card-list">
            {pv.draftMinorPack.map((cid) => (
              <CardItem
                key={cid}
                cardId={cid}
                card={cardsById.get(cid)}
                kindClass="minor"
                selected={validMinor === cid}
                interactive={!alreadyPicked}
                badgeLabel={validMinor === cid ? "選択中" : undefined}
                onClick={() => setSelectedMinor(validMinor === cid ? null : cid)}
              />
            ))}
          </div>
        )}

        {tab === "hand" && (
          <>
            <div className="section-label">獲得済みの職業（{pv.handOccupations.length}/7）</div>
            {pv.handOccupations.length === 0 ? (
              <div className="empty-state">まだ獲得していません</div>
            ) : (
              <div className="card-list">
                {pv.handOccupations.map((cid) => (
                  <CardItem key={cid} cardId={cid} card={cardsById.get(cid)} kindClass="occ" />
                ))}
              </div>
            )}
            <div className="section-label">獲得済みの小さい進歩（{pv.handMinors.length}/7）</div>
            {pv.handMinors.length === 0 ? (
              <div className="empty-state">まだ獲得していません</div>
            ) : (
              <div className="card-list">
                {pv.handMinors.map((cid) => (
                  <CardItem key={cid} cardId={cid} card={cardsById.get(cid)} kindClass="minor" />
                ))}
              </div>
            )}
          </>
        )}

        {tab === "table" && (
          <div className="card-list">
            {room.seatNames.map((nm, idx) => {
              const ppv = pubPlayers[idx];
              const clk = formatClock(idx);
              return (
                <div className="panel" style={{ marginBottom: 0, display: "flex", justifyContent: "space-between", alignItems: "center" }} key={idx}>
                  <div>
                    <div>
                      <strong>
                        席{idx + 1}: {nm}
                      </strong>{" "}
                      <span className={`badge ${idx === 0 ? "vp" : ""}`}>
                        {idx === 0 ? "スタP（飯2）" : "飯3"}
                      </span>
                    </div>
                    <div className="muted xsmall">
                      手札: 職{ppv.handOccupationCount} / 進{ppv.handMinorCount} ・ 残パック:{" "}
                      {ppv.draftOccCount}+{ppv.draftMinorCount}
                    </div>
                  </div>
                  <div style={{ textAlign: "right" }}>
                    <div className="mono" style={{ fontWeight: 700 }}>
                      {clk.text}
                    </div>
                    <div className="muted xsmall">{ppv.draftPicked ? "選択済み" : "思考中"}</div>
                  </div>
                </div>
              );
            })}
            <p className="muted xsmall" style={{ margin: "4px 2px 0" }}>
              シード: {room.seed} / 残りパックは全員確定後に左隣（席1→2→3→4→5→1）へ渡ります。
            </p>
          </div>
        )}
      </main>

      <footer className="bottom-bar">
        <div className="bottom-bar-inner">
          <div className="selection-summary">
            <div className={`sel-pill occ ${validOcc !== null ? "ready" : ""}`}>
              職: {selOccName}
            </div>
            <div className={`sel-pill minor ${validMinor !== null ? "ready" : ""}`}>
              進: {selMinName}
            </div>
          </div>
          <button
            type="button"
            className="btn btn-primary"
            disabled={!canSubmit}
            onClick={() => {
              if (validOcc !== null && validMinor !== null) {
                onDraftPick(validOcc, validMinor);
                setSelectedOcc(null);
                setSelectedMinor(null);
              }
            }}
          >
            {alreadyPicked
              ? "選択確定済み（他家待ち）"
              : submitting
              ? "送信中..."
              : "この2枚で確定"}
          </button>
        </div>
      </footer>
    </>
  );
}
