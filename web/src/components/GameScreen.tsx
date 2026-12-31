import { useState } from "react";
import {
  ALL_MAJORS,
  HARVEST_ROUNDS,
  HOUSE_JA,
  MAJOR_META,
  getSpaceMeta,
  shortSeatLabel,
  spaceKey,
  scoreBoar,
  scoreCattle,
  scoreFields,
  scoreGrainOrSheep,
  scorePastures,
  scoreRoom,
  scoreVeg,
  type ActionSpaceId,
  type Animal,
  type CardAbilityArg,
  type CardCatalogEntry,
  type ChoiceOption,
  type FoodConversion,
  type HarvestCardArg,
  type MajorImprovementId,
  type PendingPrompt,
  type PlacementOption,
  type PlayingRoomPayload,
  type SpaceState,
} from "../types/agricola";
import { ActionSheet } from "./ActionSheet";
import { CardAbilitiesPanel } from "./CardAbilitiesPanel";
import { CardItem } from "./CardItem";
import { CardRuntimePanel } from "./CardRuntimePanel";
import { ChoiceSheet } from "./ChoiceSheet";
import { FarmGrid } from "./FarmGrid";
import { HarvestModal } from "./HarvestModal";

interface GameScreenProps {
  room: PlayingRoomPayload;
  cardsById: Map<number, CardCatalogEntry>;
  submitting: boolean;
  onPlaceWorker: (space: ActionSpaceId, opt: PlacementOption) => void;
  onResolveChoice: (choice: ChoiceOption) => void;
  onConvertToFood: (conv: FoodConversion, count: number) => void;
  onReleaseAnimal: (anim: Animal, count: number) => void;
  onUseCardAbility: (cardId: number, arg: CardAbilityArg) => void;
  onUseHarvestCard: (cardId: number, arg: HarvestCardArg) => void;
  onUseWorkshop: (ws: MajorImprovementId, planeExtraWood: boolean) => void;
  onConfirmFeeding: () => void;
  onSwitchSeat: (seat: number) => void;
  onOpenShare: () => void;
  onBackToLobby: () => void;
  formatClock: (idx: number) => { text: string; low: boolean };
}

function WorkerDots({ total, left }: { total: number; left: number }) {
  return (
    <span className="worker-dots" title={`残${left} / 計${total}人`}>
      {Array.from({ length: total }, (_, i) => (
        <span key={i} className={`worker-dot ${i < left ? "left" : ""}`} />
      ))}
    </span>
  );
}

export function GameScreen({
  room,
  cardsById,
  submitting,
  onPlaceWorker,
  onResolveChoice,
  onConvertToFood,
  onReleaseAnimal,
  onUseCardAbility,
  onUseHarvestCard,
  onUseWorkshop,
  onConfirmFeeding,
  onSwitchSeat,
  onOpenShare,
  onBackToLobby,
  formatClock,
}: GameScreenProps) {
  const [tab, setTab] = useState<"board" | "farm" | "hand" | "others">("board");
  const [selectedSpace, setSelectedSpace] = useState<SpaceState | null>(null);
  const [inspectedSeat, setInspectedSeat] = useState<number>((room.seat + 1) % 5);

  const pub = room.publicView;
  const players = pub.playerViews;
  const me = players[room.seat];
  const myHand = room.privateHand;
  const isHarvestRound = HARVEST_ROUNDS.has(pub.round);

  const activeSeat =
    room.phaseKind === "work" || room.phaseKind === "harvestFeeding"
      ? (room.phaseValue as number)
      : room.phaseKind === "awaitingChoice" && room.phaseValue && typeof room.phaseValue === "object"
      ? (room.phaseValue as PendingPrompt).player
      : null;

  const isMyTurn = activeSeat === room.seat;

  let badgeLabel = `R${pub.round}/14`;
  let badgeClass = "phase-badge";
  if (room.phaseKind === "work") {
    badgeLabel = `R${pub.round}${isHarvestRound ? "★" : ""} ・ ${isMyTurn ? "あなたの手番" : `${room.seatNames[activeSeat ?? 0]}待ち`}`;
  } else if (room.phaseKind === "awaitingChoice") {
    badgeClass = "phase-badge choice";
    badgeLabel = `割込: ${isMyTurn ? "あなたの選択" : `${room.seatNames[activeSeat ?? 0]}待ち`}`;
  } else if (room.phaseKind === "harvestFeeding") {
    badgeClass = "phase-badge harvest";
    badgeLabel = `R${pub.round} 収穫供給`;
  } else if (room.phaseKind === "gameOver") {
    badgeClass = "phase-badge complete";
    badgeLabel = "ゲーム終了";
  }

  const baseSpaces = pub.spaces.filter((s) => typeof s.id === "string" && getSpaceMeta(s.id).group !== "round");
  const roundSpaces = pub.spaces.filter((s) => typeof s.id === "string" && getSpaceMeta(s.id).group === "round");
  const cardSpaces = pub.spaces.filter((s) => typeof s.id !== "string");

  const inspected = players[inspectedSeat] ?? players[0];
  const mySum = me.scoreSummary;

  function renderSpaceGroup(title: string, list: SpaceState[]) {
    if (list.length === 0) return null;
    return (
      <>
        <div className="section-label">{title}</div>
        <div className="space-grid">
          {list.map((sp) => {
            const meta = getSpaceMeta(sp.id);
            const occupied = sp.occupants.length > 0;
            const occNames = sp.occupants
              .map((o) => `席${o + 1}(${room.seatNames[o] ?? ""})`)
              .join(", ");
            return (
              <button
                key={spaceKey(sp.id)}
                type="button"
                className={`space-card ${meta.group} ${occupied ? "occupied" : ""}`}
                onClick={() => {
                  if (room.phaseKind !== "work" || !isMyTurn) return;
                  setSelectedSpace(sp);
                }}
              >
                <div className="space-top">
                  <span className="space-name">{meta.nameJa}</span>
                  {meta.accumLabel && sp.accumulated > 0 && (
                    <span className="space-acc">
                      {meta.accumLabel}+{sp.accumulated}
                    </span>
                  )}
                </div>
                <div className="space-desc">
                  {occupied ? `占有: ${occNames}` : meta.desc}
                  {sp.bonusFood > 0 ? ` [飯+${sp.bonusFood}]` : ""}
                  {sp.bonusWood > 0 ? ` [木+${sp.bonusWood}]` : ""}
                </div>
              </button>
            );
          })}
        </div>
      </>
    );
  }

  const rankings = [...players]
    .map((p, idx) => ({
      idx,
      name: room.seatNames[idx],
      score: p.totalScore,
      house: p.farm.houseType,
      fam: p.familyMembers,
    }))
    .sort((a, b) => b.score - a.score);

  const switchTab = (next: "board" | "farm" | "hand" | "others") => {
    setTab(next);
    window.scrollTo(0, 0);
  };

  return (
    <>
      <header className="room-header">
        <div className="room-header-inner">
          <div className="header-top">
            <span className={badgeClass}>{badgeLabel}</span>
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
            {players.map((p, idx) => {
              const clk = formatClock(idx);
              const isAct = activeSeat === idx;
              return (
                <button
                  key={idx}
                  type="button"
                  className={`seat-chip ${idx === room.seat ? "current" : ""} ${
                    isAct ? "active-turn" : ""
                  } ${room.demoMode ? "clickable" : ""}`}
                  title={`${idx + 1}:${room.seatNames[idx]}`}
                  onClick={() => room.demoMode && onSwitchSeat(idx)}
                >
                  <div className="seat-chip-name">
                    {idx + 1}:{shortSeatLabel(room.seatNames[idx])}
                  </div>
                  <div className={`seat-chip-time ${clk.low ? "low" : ""}`}>{clk.text}</div>
                  <div className="seat-chip-status">
                    残{p.availableWorkers}/{p.familyMembers} ・ {p.totalScore}点
                  </div>
                </button>
              );
            })}
          </div>
          <div className="res-bar">
            <span className="res-pill">木<strong>{me.supply.wood}</strong></span>
            <span className="res-pill">煉<strong>{me.supply.clay}</strong></span>
            <span className="res-pill">葦<strong>{me.supply.reed}</strong></span>
            <span className="res-pill">石<strong>{me.supply.stone}</strong></span>
            <span className="res-pill">飯<strong>{me.supply.food}</strong></span>
            <span className="res-pill">麦<strong>{me.supply.grain}</strong></span>
            <span className="res-pill">菜<strong>{me.supply.vegetable}</strong></span>
            <span className="worker-badge">
              残{me.availableWorkers}/{me.familyMembers}人
            </span>
          </div>
        </div>
      </header>

      <main className="room-main">
        {room.phaseKind === "gameOver" && (
          <div className="panel">
            <h2 className="panel-title">最終順位（14ラウンド終了）</h2>
            <div className="card-list">
              {rankings.map((rk, i) => (
                <div
                  key={rk.idx}
                  style={{
                    display: "flex",
                    justifyContent: "space-between",
                    alignItems: "center",
                    padding: "8px 10px",
                    borderRadius: 10,
                    background: i === 0 ? "var(--green-soft)" : "var(--bg)",
                    border: "1px solid var(--border)",
                  }}
                >
                  <div>
                    <strong>{i + 1}位</strong> {rk.name}{" "}
                    <span className="muted xsmall">
                      ({HOUSE_JA[rk.house]}・{rk.fam}人)
                    </span>
                  </div>
                  <strong className="mono">{rk.score}点</strong>
                </div>
              ))}
            </div>
          </div>
        )}

        {tab === "board" && (
          <>
            {room.phaseKind === "work" && !isMyTurn && (
              <div className="banner warn">
                <strong>{room.seatNames[activeSeat ?? 0]} の手番です</strong>
                {room.demoMode
                  ? "上部の席タブから手番プレイヤーへ切り替えて操作できます。"
                  : "相手がワーカーを配置すると自動で更新されます。"}
              </div>
            )}
            {room.phaseKind === "awaitingChoice" && !isMyTurn && (
              <div className="banner warn">
                <strong>{room.seatNames[activeSeat ?? 0]} の割り込み選択待ちです</strong>
                選択が完了すると進行を再開します。
              </div>
            )}
            {renderSpaceGroup("基本・5人戦追加スペース", baseSpaces)}
            {renderSpaceGroup(`公開ラウンドカード（R1〜R${pub.round}）`, roundSpaces)}
            {renderSpaceGroup("カード専用スペース", cardSpaces)}
          </>
        )}

        {tab === "farm" && (
          <>
            <div className="section-label">
              {room.seatNames[room.seat]} の農場（{HOUSE_JA[me.farm.houseType]}の家・部屋{me.scoreSummary.rooms}）
            </div>
            <FarmGrid farm={me.farm} mode="readonly" />
            <div className="farm-stats">
              <div className="stat-box">
                <div className="muted xsmall">牧場 / 収容</div>
                <strong>
                  {me.pastures.length}箇所 ({me.pastures.reduce((a, p) => a + p.capacity, 0)}枠)
                </strong>
              </div>
              <div className="stat-box">
                <div className="muted xsmall">家畜</div>
                <strong>
                  羊{me.livestock.sheep} 猪{me.livestock.boar} 牛{me.livestock.cattle}
                </strong>
              </div>
              <div className="stat-box">
                <div className="muted xsmall">残在庫</div>
                <strong>
                  柵{me.fencesInStock} 厩{me.stablesInStock}
                </strong>
              </div>
            </div>
            <div className="farm-stats">
              <div className="stat-box">
                <div className="muted xsmall">畑 / 空地</div>
                <strong>
                  畑{me.scoreSummary.fields} / 空{me.scoreSummary.unusedSpaces}
                </strong>
              </div>
              <div className="stat-box">
                <div className="muted xsmall">次収穫必要飯</div>
                <strong>{me.requiredFood}</strong>
              </div>
              <div className="stat-box">
                <div className="muted xsmall">物乞い</div>
                <strong style={{ color: me.beggingCards > 0 ? "var(--danger)" : undefined }}>
                  {me.beggingCards}枚
                </strong>
              </div>
            </div>

            {(me.livestock.sheep > 0 || me.livestock.boar > 0 || me.livestock.cattle > 0) && (
              <div className="panel" style={{ marginTop: 10 }}>
                <div className="panel-title">家畜を逃がす</div>
                <div className="chip-list">
                  {me.livestock.sheep > 0 && (
                    <button
                      type="button"
                      className="chip"
                      disabled={submitting}
                      onClick={() => onReleaseAnimal("sheep", 1)}
                    >
                      羊 -1（残{me.livestock.sheep}）
                    </button>
                  )}
                  {me.livestock.boar > 0 && (
                    <button
                      type="button"
                      className="chip"
                      disabled={submitting}
                      onClick={() => onReleaseAnimal("boar", 1)}
                    >
                      猪 -1（残{me.livestock.boar}）
                    </button>
                  )}
                  {me.livestock.cattle > 0 && (
                    <button
                      type="button"
                      className="chip"
                      disabled={submitting}
                      onClick={() => onReleaseAnimal("cattle", 1)}
                    >
                      牛 -1（残{me.livestock.cattle}）
                    </button>
                  )}
                </div>
              </div>
            )}

            <div style={{ marginTop: 10 }}>
              <CardRuntimePanel player={me} cardsById={cardsById} />
            </div>
          </>
        )}

        {tab === "hand" && (
          <>
            <CardAbilitiesPanel
              me={me}
              pub={pub}
              cardsById={cardsById}
              phaseKind={room.phaseKind}
              submitting={submitting}
              onConvertToFood={onConvertToFood}
              onUseCardAbility={onUseCardAbility}
            />

            <div style={{ marginTop: 10 }}>
              <CardRuntimePanel player={me} cardsById={cardsById} />
            </div>

            <div className="section-label">大進歩（在庫 {pub.availableMajors.length}/10）</div>
            <div className="major-grid">
              {ALL_MAJORS.map((mid) => {
                const mm = MAJOR_META[mid];
                const mine = me.majors.includes(mid);
                const avail = pub.availableMajors.includes(mid);
                return (
                  <div
                    key={mid}
                    className={`major-tile ${mine ? "owned" : !avail ? "gone" : ""}`}
                  >
                    <div style={{ display: "flex", justifyContent: "space-between", gap: 4 }}>
                      <strong>{mm.nameJa}</strong>
                      <span className="badge vp">+{mm.vp}</span>
                    </div>
                    <div className="muted xsmall">
                      {mine ? "所有中" : avail ? mm.costLabel : "他家取得済"}
                    </div>
                  </div>
                );
              })}
            </div>

            {room.withCards && (
              <>
                <div className="section-label">手札の職業（{myHand.handOccupations.length}）</div>
                {myHand.handOccupations.length === 0 ? (
                  <div className="empty-state">なし</div>
                ) : (
                  <div className="card-list">
                    {myHand.handOccupations.map((cid) => (
                      <CardItem key={cid} cardId={cid} card={cardsById.get(cid)} kindClass="occ" />
                    ))}
                  </div>
                )}

                <div className="section-label">手札の小さい進歩（{myHand.handMinors.length}）</div>
                {myHand.handMinors.length === 0 ? (
                  <div className="empty-state">なし</div>
                ) : (
                  <div className="card-list">
                    {myHand.handMinors.map((cid) => (
                      <CardItem key={cid} cardId={cid} card={cardsById.get(cid)} kindClass="minor" />
                    ))}
                  </div>
                )}

                {(me.playedOccupations.length > 0 || me.playedMinors.length > 0) && (
                  <>
                    <div className="section-label">プレイ済みカード</div>
                    <div className="card-list">
                      {me.playedOccupations.map((cid) => (
                        <CardItem key={`po-${cid}`} cardId={cid} card={cardsById.get(cid)} kindClass="occ" />
                      ))}
                      {me.playedMinors.map((cid) => (
                        <CardItem key={`pm-${cid}`} cardId={cid} card={cardsById.get(cid)} kindClass="minor" />
                      ))}
                    </div>
                  </>
                )}
              </>
            )}
          </>
        )}

        {tab === "others" && (
          <>
            <div style={{ display: "flex", justifyContent: "space-between", alignItems: "center" }}>
              <span className="section-label">全プレイヤー（タップで農場・資材を表示）</span>
              <span className="muted xsmall">●未配置 ○済</span>
            </div>
            <div className="card-list">
              {players.map((p, idx) => (
                <button
                  key={idx}
                  type="button"
                  className={`player-card ${idx === inspectedSeat ? "selected" : ""}`}
                  onClick={() => setInspectedSeat(idx)}
                >
                  <div style={{ display: "flex", justifyContent: "space-between", alignItems: "center", gap: 6 }}>
                    <div style={{ display: "flex", alignItems: "center", gap: 6, minWidth: 0 }}>
                      <strong>
                        {idx + 1}:{room.seatNames[idx]}
                      </strong>
                      <span className="muted xsmall">{HOUSE_JA[p.farm.houseType]}</span>
                      <WorkerDots total={p.familyMembers} left={p.availableWorkers} />
                      <span className="muted xsmall mono">
                        残{p.availableWorkers}/{p.familyMembers}
                      </span>
                    </div>
                    <span className="badge vp mono">{p.totalScore}点</span>
                  </div>
                  <div className="muted xsmall mono" style={{ display: "flex", flexWrap: "wrap", gap: "2px 8px" }}>
                    <span>木{p.supply.wood}</span>
                    <span>煉{p.supply.clay}</span>
                    <span>葦{p.supply.reed}</span>
                    <span>石{p.supply.stone}</span>
                    <span>飯{p.supply.food}</span>
                    <span>麦{p.supply.grain}</span>
                    <span>菜{p.supply.vegetable}</span>
                    <span style={{ marginLeft: "auto" }}>
                      羊{p.livestock.sheep} 猪{p.livestock.boar} 牛{p.livestock.cattle}
                    </span>
                  </div>
                </button>
              ))}
            </div>

            <div className="panel" style={{ marginTop: 10 }}>
              <div className="panel-title">
                <span>
                  {room.seatNames[inspectedSeat]} の農場（{HOUSE_JA[inspected.farm.houseType]}・残
                  {inspected.availableWorkers}/{inspected.familyMembers}人）
                </span>
                <span className="muted xsmall mono">
                  残柵{inspected.fencesInStock} 残厩{inspected.stablesInStock}
                </span>
              </div>
              <FarmGrid farm={inspected.farm} mode="readonly" compact />
              <div className="res-grid-4" style={{ marginTop: 8 }}>
                <div className="res-cell mono">木 <strong>{inspected.supply.wood}</strong></div>
                <div className="res-cell mono">煉 <strong>{inspected.supply.clay}</strong></div>
                <div className="res-cell mono">葦 <strong>{inspected.supply.reed}</strong></div>
                <div className="res-cell mono">石 <strong>{inspected.supply.stone}</strong></div>
                <div className="res-cell mono">飯 <strong>{inspected.supply.food}</strong></div>
                <div className="res-cell mono">麦 <strong>{inspected.supply.grain}</strong></div>
                <div className="res-cell mono">菜 <strong>{inspected.supply.vegetable}</strong></div>
                <div className="res-cell" style={{ background: "var(--surface-alt)" }}>
                  残 <strong>{inspected.availableWorkers}</strong>人
                </div>
              </div>
              <div className="chip-list" style={{ marginTop: 8 }}>
                {inspected.majors.map((m) => (
                  <span key={m} className="badge vp">{MAJOR_META[m].nameJa}</span>
                ))}
                {inspected.playedOccupations.map((cid) => (
                  <span key={`io-${cid}`} className="badge deck-E">
                    職:{cardsById.get(cid)?.nameJa ?? `#${cid}`}
                  </span>
                ))}
                {inspected.playedMinors.map((cid) => (
                  <span key={`im-${cid}`} className="badge deck-I">
                    進:{cardsById.get(cid)?.nameJa ?? `#${cid}`}
                  </span>
                ))}
                {inspected.majors.length === 0 &&
                  inspected.playedOccupations.length === 0 &&
                  inspected.playedMinors.length === 0 && (
                    <span className="muted xsmall">プレイ済み進歩・職業なし</span>
                  )}
              </div>
              <div style={{ marginTop: 8 }}>
                <CardRuntimePanel player={inspected} cardsById={cardsById} compact />
              </div>
            </div>

            <div className="panel">
              <div className="panel-title">
                <span>あなたの暫定スコア内訳</span>
                <span className="badge vp mono">計 {me.totalScore}点</span>
              </div>
              <div className="score-grid mono">
                <span>畑 ({mySum.fields}): {scoreFields(mySum.fields)}</span>
                <span>牧場 ({mySum.pastures}): {scorePastures(mySum.pastures)}</span>
                <span>小麦 ({mySum.grain}): {scoreGrainOrSheep(mySum.grain)}</span>
                <span>野菜 ({mySum.vegetable}): {scoreVeg(mySum.vegetable)}</span>
                <span>羊 ({mySum.sheep}): {scoreGrainOrSheep(mySum.sheep)}</span>
                <span>猪 ({mySum.boar}): {scoreBoar(mySum.boar)}</span>
                <span>牛 ({mySum.cattle}): {scoreCattle(mySum.cattle)}</span>
                <span>柵内厩: +{Math.min(4, mySum.fencedStables)}</span>
                <span>部屋 ({mySum.rooms}{HOUSE_JA[mySum.houseType]}): +{scoreRoom(mySum.houseType, mySum.rooms)}</span>
                <span>家族 ({mySum.familyMembers}): +{mySum.familyMembers * 3}</span>
                <span>空地 ({mySum.unusedSpaces}): -{mySum.unusedSpaces}</span>
                <span>物乞い ({mySum.beggingCards}): -{mySum.beggingCards * 3}</span>
                <span>カード/大進歩: +{mySum.cardPoints}</span>
                <span>ボーナス: +{mySum.bonusPoints}</span>
              </div>
            </div>
          </>
        )}
      </main>

      <nav className="bottom-nav" aria-label="画面タブ">
        <div className="bottom-nav-inner">
          <button
            type="button"
            className={`nav-btn ${tab === "board" ? "active" : ""}`}
            onClick={() => switchTab("board")}
          >
            ボード
          </button>
          <button
            type="button"
            className={`nav-btn ${tab === "farm" ? "active" : ""}`}
            onClick={() => switchTab("farm")}
          >
            農場
          </button>
          <button
            type="button"
            className={`nav-btn ${tab === "hand" ? "active" : ""}`}
            onClick={() => switchTab("hand")}
          >
            手札・進歩
          </button>
          <button
            type="button"
            className={`nav-btn ${tab === "others" ? "active" : ""}`}
            onClick={() => switchTab("others")}
          >
            他家・点
          </button>
        </div>
      </nav>

      {selectedSpace && room.phaseKind === "work" && isMyTurn && (
        <ActionSheet
          space={selectedSpace}
          me={me}
          privateHand={myHand}
          availableMajors={pub.availableMajors}
          round={pub.round}
          cardsById={cardsById}
          submitting={submitting}
          onClose={() => setSelectedSpace(null)}
          onSubmit={(sid, opt) => {
            onPlaceWorker(sid, opt);
            setSelectedSpace(null);
          }}
        />
      )}

      {room.phaseKind === "awaitingChoice" && myHand.activePrompt && (
        <ChoiceSheet
          prompt={myHand.activePrompt}
          me={me}
          cardsById={cardsById}
          submitting={submitting}
          onResolve={onResolveChoice}
        />
      )}

      {room.phaseKind === "harvestFeeding" && (
        <HarvestModal
          me={me}
          pub={pub}
          seatNames={room.seatNames}
          cardsById={cardsById}
          round={pub.round}
          isMyTurn={isMyTurn}
          activeName={room.seatNames[activeSeat ?? 0]}
          submitting={submitting}
          onConvert={onConvertToFood}
          onWorkshop={onUseWorkshop}
          onHarvestCard={onUseHarvestCard}
          onConfirm={onConfirmFeeding}
        />
      )}
    </>
  );
}
