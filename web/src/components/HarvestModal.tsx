import { useState } from "react";
import {
  ANIMAL_JA,
  MAJOR_META,
  RESOURCE_JA,
  getCardCounter,
  hasCard,
  type Animal,
  type CardCatalogEntry,
  type Coord,
  type EquipmentRef,
  type FoodConversion,
  type HarvestCardArg,
  type MajorImprovementId,
  type PublicGameView,
  type PublicPlayerView,
} from "../types/agricola";
import { CardAbilitiesPanel } from "./CardAbilitiesPanel";
import { FarmGrid } from "./FarmGrid";

interface HarvestModalProps {
  me: PublicPlayerView;
  pub: PublicGameView;
  seatNames: string[];
  cardsById: Map<number, CardCatalogEntry>;
  round: number;
  isMyTurn: boolean;
  activeName: string;
  submitting: boolean;
  onConvert: (conv: FoodConversion, count: number) => void;
  onWorkshop: (ws: MajorImprovementId, planeExtraWood: boolean) => void;
  onHarvestCard: (cardId: number, arg: HarvestCardArg) => void;
  onConfirm: () => void;
}

export function HarvestModal({
  me,
  pub,
  seatNames,
  cardsById,
  round,
  isMyTurn,
  activeName,
  submitting,
  onConvert,
  onWorkshop,
  onHarvestCard,
  onConfirm,
}: HarvestModalProps) {
  const [cornCoords, setCornCoords] = useState<Coord[]>([]);
  const [showCorn, setShowCorn] = useState(false);
  const [helperTarget, setHelperTarget] = useState<number>((me.id + 1) % 5);
  const [helperCoord, setHelperCoord] = useState<Coord | null>(null);
  const [showHelper, setShowHelper] = useState(false);
  const [showBaker, setShowBaker] = useState(false);
  const [bakerMajCounts, setBakerMajCounts] = useState<Record<string, number>>({});
  const [bakerCardCounts, setBakerCardCounts] = useState<Record<number, number>>({});

  const shortage = Math.max(0, me.requiredFood - me.supply.food);
  const workshops = me.majors.filter((m) => MAJOR_META[m].workshopRes);
  const hasPlane = hasCard(me, 26);
  const anyWaterMill = pub.playerViews.some((pl) => hasCard(pl, 103));
  const usedHC = (cid: number) => me.usedHarvestCards.includes(cid);

  const ownedBakeMajors = me.majors.filter((m) => MAJOR_META[m].bakeFood !== undefined);
  const ownedBakeCards = me.playedMinors
    .map((cid) => cardsById.get(cid))
    .filter((c): c is CardCatalogEntry => !!c && !!c.bakeSpec);

  const isEmptyField = (p: PublicPlayerView, c: Coord) => {
    const cell = p.farm.cells[c.row * 5 + c.col];
    return !!cell && typeof cell.tile === "object" && "field" in cell.tile && cell.tile.field.crop === null;
  };

  const isGrainField = (p: PublicPlayerView, c: Coord) => {
    const cell = p.farm.cells[c.row * 5 + c.col];
    return (
      !!cell &&
      typeof cell.tile === "object" &&
      "field" in cell.tile &&
      cell.tile.field.crop !== null &&
      cell.tile.field.crop[0] === "grain" &&
      cell.tile.field.crop[1] > 0
    );
  };

  function toggleCornCoord(c: Coord) {
    setCornCoords((prev) => {
      const exists = prev.some((x) => x.row === c.row && x.col === c.col);
      return exists ? prev.filter((x) => !(x.row === c.row && x.col === c.col)) : [...prev, c];
    });
  }

  function submitBakerBake() {
    const bakes: [EquipmentRef, number][] = [];
    for (const [m, n] of Object.entries(bakerMajCounts)) {
      if (n > 0) bakes.push([{ major: { id: m as MajorImprovementId } }, n]);
    }
    for (const [cid, n] of Object.entries(bakerCardCounts)) {
      if (n > 0) bakes.push([{ card: { id: Number(cid) } }, n]);
    }
    if (bakes.length > 0) {
      onHarvestCard(150, { bakerBake: { bakes } });
      setShowBaker(false);
    }
  }

  const helperPlayer = pub.playerViews[helperTarget];

  return (
    <div className="modal-backdrop">
      <div className="modal-sheet">
        <div className="panel-title" style={{ marginBottom: 0 }}>
          <span>収穫フェーズ：食料供給（R{round}）</span>
          <span
            className="badge"
            style={{
              background: isMyTurn ? "var(--danger)" : undefined,
              color: isMyTurn ? "#fff" : undefined,
            }}
          >
            {isMyTurn ? "あなたの手番" : `${activeName} 供給中`}
          </span>
        </div>

        <div className="farm-stats" style={{ marginTop: 0 }}>
          <div className="stat-box">
            <div className="muted xsmall">必要食料</div>
            <strong className="mono" style={{ fontSize: "1.1rem" }}>
              {me.requiredFood}
            </strong>
          </div>
          <div className="stat-box">
            <div className="muted xsmall">所持食料</div>
            <strong className="mono" style={{ fontSize: "1.1rem" }}>
              {me.supply.food}
            </strong>
          </div>
          <div
            className="stat-box"
            style={
              shortage > 0
                ? { background: "var(--danger-soft)", borderColor: "var(--danger)" }
                : undefined
            }
          >
            <div className="muted xsmall">不足（物乞い）</div>
            <strong
              className="mono"
              style={{ fontSize: "1.1rem", color: shortage > 0 ? "var(--danger)" : undefined }}
            >
              {shortage}
            </strong>
          </div>
        </div>

        <CardAbilitiesPanel
          me={me}
          pub={pub}
          cardsById={cardsById}
          phaseKind="harvestFeeding"
          submitting={submitting}
          foodOnly
          onConvertToFood={onConvert}
          onUseCardAbility={() => {}}
        />

        {isMyTurn && workshops.length > 0 && (
          <>
            <div className="section-label">工房変換（各収穫1回まで）</div>
            <div className="card-list">
              {workshops.map((ws) => {
                const mm = MAJOR_META[ws];
                const res = mm.workshopRes!;
                const used = me.usedWorkshops.includes(ws);
                const have = me.supply[res];
                const joineryPlane = ws === "joinery" && hasPlane;
                return (
                  <div key={ws} style={{ display: "flex", flexDirection: "column", gap: 4 }}>
                    <button
                      type="button"
                      className="conv-btn"
                      disabled={submitting || used || have < 1}
                      onClick={() => onWorkshop(ws, false)}
                    >
                      <span>
                        {mm.nameJa}: {RESOURCE_JA[res]}1 → 食料{(mm.workshopFood ?? 0) + (joineryPlane ? 1 : 0)}
                      </span>
                      <span className="muted small">{used ? "使用済" : `残 ${have}`}</span>
                    </button>
                    {joineryPlane && (
                      <button
                        type="button"
                        className="conv-btn"
                        disabled={submitting || used || have < 2}
                        onClick={() => onWorkshop(ws, true)}
                      >
                        <span>家具製作所＋かんな (#26): 木2 → 食料4</span>
                        <span className="muted small">{used ? "使用済" : `残 ${have}`}</span>
                      </button>
                    )}
                  </div>
                );
              })}
            </div>
          </>
        )}

        {isMyTurn && (
          <>
            <div className="section-label">収穫カード効果（各収穫1回まで）</div>
            <div className="card-list">
              {hasCard(me, 47) && (
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || usedHC(47) || getCardCounter(me, 47, "lettuceReady") === 0 || me.supply.vegetable < 1}
                  onClick={() => onHarvestCard(47, "none")}
                >
                  <span>レタス畑 (#47): 野菜1 → 食料4</span>
                  <span className="muted small">{usedHC(47) ? "済" : `残菜 ${me.supply.vegetable}`}</span>
                </button>
              )}

              {hasCard(me, 75) && (
                <>
                  <button
                    type="button"
                    className="conv-btn"
                    disabled={submitting || usedHC(75) || me.supply.grain < 1}
                    onClick={() => onHarvestCard(75, { handMill: { grainCount: 1 } })}
                  >
                    <span>手回し挽き臼 (#75): 小麦1 → 食料2</span>
                    <span className="muted small">{usedHC(75) ? "済" : `残麦 ${me.supply.grain}`}</span>
                  </button>
                  <button
                    type="button"
                    className="conv-btn"
                    disabled={submitting || usedHC(75) || me.supply.grain < 2}
                    onClick={() => onHarvestCard(75, { handMill: { grainCount: 2 } })}
                  >
                    <span>手回し挽き臼 (#75): 小麦2 → 食料4</span>
                    <span className="muted small">{usedHC(75) ? "済" : `残麦 ${me.supply.grain}`}</span>
                  </button>
                </>
              )}

              {hasCard(me, 98) && (
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || usedHC(98) || me.supply.vegetable < 1}
                  onClick={() => onHarvestCard(98, "none")}
                >
                  <span>蒸留酒所 (#98): 野菜1 → 食料4</span>
                  <span className="muted small">{usedHC(98) ? "済" : `残菜 ${me.supply.vegetable}`}</span>
                </button>
              )}

              {anyWaterMill && (
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || usedHC(103) || me.supply.grain < 1}
                  onClick={() => onHarvestCard(103, "none")}
                >
                  <span>
                    水車 (#103): 小麦1 → 食料{hasCard(me, 103) ? 3 : "2（所有者+1）"}
                  </span>
                  <span className="muted small">{usedHC(103) ? "済" : `残麦 ${me.supply.grain}`}</span>
                </button>
              )}

              {hasCard(me, 110) && (
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || usedHC(110) || me.supply.grain < 1}
                  onClick={() => onHarvestCard(110, "none")}
                >
                  <span>醸造所 (#110): 小麦1 → 食料3</span>
                  <span className="muted small">{usedHC(110) ? "済" : `残麦 ${me.supply.grain}`}</span>
                </button>
              )}

              {hasCard(me, 122) && (
                <>
                  <button
                    type="button"
                    className="conv-btn"
                    disabled={submitting || usedHC(122) || me.supply.wood < 1}
                    onClick={() => onHarvestCard(122, { sawmill: { planeExtraWood: false } })}
                  >
                    <span>製材所 (#122): 木1 → 食料{hasPlane ? 4 : 3}</span>
                    <span className="muted small">{usedHC(122) ? "済" : `残木 ${me.supply.wood}`}</span>
                  </button>
                  {hasPlane && (
                    <button
                      type="button"
                      className="conv-btn"
                      disabled={submitting || usedHC(122) || me.supply.wood < 2}
                      onClick={() => onHarvestCard(122, { sawmill: { planeExtraWood: true } })}
                    >
                      <span>製材所＋かんな (#26): 木2 → 食料5</span>
                      <span className="muted small">{usedHC(122) ? "済" : `残木 ${me.supply.wood}`}</span>
                    </button>
                  )}
                </>
              )}

              {hasCard(me, 154) && (
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || usedHC(154) || me.supply.grain < 1}
                  onClick={() => onHarvestCard(154, "none")}
                >
                  <span>醸造師 (#154): 小麦1 → 食料3</span>
                  <span className="muted small">{usedHC(154) ? "済" : `残麦 ${me.supply.grain}`}</span>
                </button>
              )}

              {hasCard(me, 183) && (
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || usedHC(183) || me.supply.reed < 1}
                  onClick={() => onHarvestCard(183, "none")}
                >
                  <span>かご職人 (#183): 葦1 → 食料3</span>
                  <span className="muted small">{usedHC(183) ? "済" : `残葦 ${me.supply.reed}`}</span>
                </button>
              )}

              {hasCard(me, 214) && (
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || usedHC(214) || me.supply.clay < 1}
                  onClick={() => onHarvestCard(214, "none")}
                >
                  <span>陶芸家 (#214): 煉1 → 食料2</span>
                  <span className="muted small">{usedHC(214) ? "済" : `残煉 ${me.supply.clay}`}</span>
                </button>
              )}

              {hasCard(me, 256) && (
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || usedHC(256) || me.supply.stone < 1}
                  onClick={() => onHarvestCard(256, "none")}
                >
                  <span>石彫師 (#256): 石1 → 食料3</span>
                  <span className="muted small">{usedHC(256) ? "済" : `残石 ${me.supply.stone}`}</span>
                </button>
              )}

              {hasCard(me, 258) && (
                <>
                  <button
                    type="button"
                    className="conv-btn"
                    disabled={submitting || usedHC(258) || me.supply.wood < 1}
                    onClick={() => onHarvestCard(258, { cabinetmaker: { planeExtraWood: false } })}
                  >
                    <span>家具職人 (#258): 木1 → 食料{hasPlane ? 3 : 2}</span>
                    <span className="muted small">{usedHC(258) ? "済" : `残木 ${me.supply.wood}`}</span>
                  </button>
                  {hasPlane && (
                    <button
                      type="button"
                      className="conv-btn"
                      disabled={submitting || usedHC(258) || me.supply.wood < 2}
                      onClick={() => onHarvestCard(258, { cabinetmaker: { planeExtraWood: true } })}
                    >
                      <span>家具職人＋かんな (#26): 木2 → 食料4</span>
                      <span className="muted small">{usedHC(258) ? "済" : `残木 ${me.supply.wood}`}</span>
                    </button>
                  )}
                </>
              )}

              {hasCard(me, 300) && (
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || usedHC(300) || me.supply.vegetable < 1}
                  onClick={() => onHarvestCard(300, "none")}
                >
                  <span>火酒作り (#300): 野菜1 → 食料5</span>
                  <span className="muted small">{usedHC(300) ? "済" : `残菜 ${me.supply.vegetable}`}</span>
                </button>
              )}

              {hasCard(me, 338) &&
                (["sheep", "boar", "cattle"] as Animal[]).map((anim) => (
                  <button
                    key={`fp-${anim}`}
                    type="button"
                    className="conv-btn"
                    disabled={submitting || usedHC(338) || me.supply.vegetable < 1 || me.livestock[anim] < 1}
                    onClick={() => onHarvestCard(338, { feedPellets: { anim } })}
                  >
                    <span>飼料ペレット (#338): 野菜1 → {ANIMAL_JA[anim]}1</span>
                    <span className="muted small">{usedHC(338) ? "済" : `残菜 ${me.supply.vegetable}`}</span>
                  </button>
                ))}

              {hasCard(me, 150) && (
                <div className="panel" style={{ marginBottom: 0 }}>
                  <button
                    type="button"
                    className="conv-btn"
                    disabled={submitting || usedHC(150)}
                    onClick={() => setShowBaker((v) => !v)}
                  >
                    <span>パン職人 (#150): パン焼き</span>
                    <span className="muted small">{usedHC(150) ? "済" : showBaker ? "閉じる" : "開く"}</span>
                  </button>
                  {showBaker && !usedHC(150) && (
                    <div style={{ marginTop: 8, display: "flex", flexDirection: "column", gap: 6 }}>
                      {ownedBakeMajors.map((m) => (
                        <div className="field-row" key={m} style={{ justifyContent: "space-between" }}>
                          <span className="small">{MAJOR_META[m].nameJa}</span>
                          <input
                            id={`harvest-bake-major-${m}`}
                            name={`harvestBakeMajor_${m}`}
                            aria-label={`${MAJOR_META[m].nameJa}のパン焼き数`}
                            type="number"
                            className="compact"
                            min={0}
                            max={MAJOR_META[m].bakeMax ?? 10}
                            value={bakerMajCounts[m] ?? 0}
                            onChange={(e) =>
                              setBakerMajCounts((p) => ({ ...p, [m]: Math.max(0, Number(e.target.value) || 0) }))
                            }
                          />
                        </div>
                      ))}
                      {ownedBakeCards.map((c) => (
                        <div className="field-row" key={c.id} style={{ justifyContent: "space-between" }}>
                          <span className="small">{c.nameJa} (#{c.id})</span>
                          <input
                            id={`harvest-bake-card-${c.id}`}
                            name={`harvestBakeCard_${c.id}`}
                            aria-label={`${c.nameJa}のパン焼き数`}
                            type="number"
                            className="compact"
                            min={0}
                            max={c.bakeSpec?.[0] ?? 10}
                            value={bakerCardCounts[c.id] ?? 0}
                            onChange={(e) =>
                              setBakerCardCounts((p) => ({ ...p, [c.id]: Math.max(0, Number(e.target.value) || 0) }))
                            }
                          />
                        </div>
                      ))}
                      <button type="button" className="btn btn-secondary" onClick={submitBakerBake}>
                        パン焼きを実行
                      </button>
                    </div>
                  )}
                </div>
              )}

              {hasCard(me, 86) && (
                <div className="panel" style={{ marginBottom: 0 }}>
                  <button
                    type="button"
                    className="conv-btn"
                    disabled={submitting || usedHC(86)}
                    onClick={() => setShowCorn((v) => !v)}
                  >
                    <span>穀物倉庫 (#86): 空畑に小麦を植える</span>
                    <span className="muted small">{usedHC(86) ? "済" : showCorn ? "閉じる" : "開く"}</span>
                  </button>
                  {showCorn && !usedHC(86) && (
                    <div style={{ marginTop: 8 }}>
                      <FarmGrid
                        farm={me.farm}
                        mode="cell-select"
                        compact
                        isCellSelectable={(c) => isEmptyField(me, c)}
                        selectedCells={cornCoords}
                        onCellClick={toggleCornCoord}
                      />
                      <button
                        type="button"
                        className="btn btn-secondary"
                        style={{ width: "100%", marginTop: 6 }}
                        disabled={submitting || cornCoords.length === 0}
                        onClick={() => {
                          onHarvestCard(86, { cornStorehouse: { coords: cornCoords } });
                          setShowCorn(false);
                          setCornCoords([]);
                        }}
                      >
                        選択した{cornCoords.length}畑に小麦を植える
                      </button>
                    </div>
                  )}
                </div>
              )}

              {hasCard(me, 223) && (
                <div className="panel" style={{ marginBottom: 0 }}>
                  <button
                    type="button"
                    className="conv-btn"
                    disabled={submitting || usedHC(223)}
                    onClick={() => setShowHelper((v) => !v)}
                  >
                    <span>刈入れ手伝い (#223): 他家の畑から小麦1（相手に飯2）</span>
                    <span className="muted small">{usedHC(223) ? "済" : showHelper ? "閉じる" : "開く"}</span>
                  </button>
                  {showHelper && !usedHC(223) && (
                    <div style={{ marginTop: 8, display: "flex", flexDirection: "column", gap: 6 }}>
                      <div className="chip-list">
                        {pub.playerViews
                          .filter((pl) => pl.id !== me.id)
                          .map((pl) => (
                            <button
                              key={pl.id}
                              type="button"
                              className={`chip ${helperTarget === pl.id ? "active" : ""}`}
                              onClick={() => {
                                setHelperTarget(pl.id);
                                setHelperCoord(null);
                              }}
                            >
                              {seatNames[pl.id]}
                            </button>
                          ))}
                      </div>
                      {helperPlayer && (
                        <FarmGrid
                          farm={helperPlayer.farm}
                          mode="cell-select"
                          compact
                          isCellSelectable={(c) => isGrainField(helperPlayer, c)}
                          selectedCells={helperCoord ? [helperCoord] : []}
                          onCellClick={(c) => setHelperCoord(c)}
                        />
                      )}
                      <button
                        type="button"
                        className="btn btn-secondary"
                        disabled={submitting || !helperCoord}
                        onClick={() => {
                          if (!helperCoord) return;
                          onHarvestCard(223, { harvestHelper: { target: helperTarget, coord: helperCoord } });
                          setShowHelper(false);
                          setHelperCoord(null);
                        }}
                      >
                        小麦1を借りる
                      </button>
                    </div>
                  )}
                </div>
              )}
            </div>
          </>
        )}

        {isMyTurn ? (
          <button
            type="button"
            className={shortage > 0 ? "btn btn-danger" : "btn btn-primary"}
            disabled={submitting}
            onClick={onConfirm}
          >
            {submitting
              ? "送信中..."
              : shortage > 0
              ? `食料を払う（物乞い+${shortage}枚）`
              : "食料供給を完了する"}
          </button>
        ) : (
          <div className="banner warn" style={{ marginBottom: 0 }}>
            <strong>{activeName} の食料供給待ちです</strong>
            自分の供給順が来たら確定できます（生食い・調理変換はいつでも実行可能）。
          </div>
        )}
      </div>
    </div>
  );
}
