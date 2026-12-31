import { useState } from "react";
import {
  ANIMAL_JA,
  MAJOR_META,
  RESOURCE_JA,
  getSpaceMeta,
  keyToFence,
  type ActionSpaceId,
  type CardCatalogEntry,
  type ChoiceOption,
  type Coord,
  type CropKind,
  type EquipmentRef,
  type MajorImprovementId,
  type PendingPrompt,
  type PlacementOption,
  type PublicPlayerView,
} from "../types/agricola";
import { FarmGrid } from "./FarmGrid";

interface ChoiceSheetProps {
  prompt: PendingPrompt;
  me: PublicPlayerView;
  cardsById: Map<number, CardCatalogEntry>;
  submitting: boolean;
  onResolve: (choice: ChoiceOption) => void;
}

function optionLabel(opt: ChoiceOption, cardsById: Map<number, CardCatalogEntry>): string {
  if (opt === "pass") return "パスする";
  if (opt === "confirm") return "確定する";
  if ("chooseResource" in opt) return `${RESOURCE_JA[opt.chooseResource.res]} +1 を受け取る`;
  if ("plowCoord" in opt) return `畑を耕す (${opt.plowCoord.coord.row + 1}行${opt.plowCoord.coord.col + 1}列)`;
  if ("buildFreeStableCoord" in opt)
    return `厩を配置 (${opt.buildFreeStableCoord.coord.row + 1}行${opt.buildFreeStableCoord.coord.col + 1}列)`;
  if ("buildFreeRoomCoord" in opt)
    return `部屋を増築 (${opt.buildFreeRoomCoord.coord.row + 1}行${opt.buildFreeRoomCoord.coord.col + 1}列)`;
  if ("buildMiniPasture" in opt)
    return `1マス牧場を作成 (${opt.buildMiniPasture.coord.row + 1}行${opt.buildMiniPasture.coord.col + 1}列)`;
  if ("leaveWoodOnSpace" in opt) return `木${opt.leaveWoodOnSpace.amount}を残して効果を得る`;
  if ("leaveFoodOnSpace" in opt) return `食料1を残して野菜1を得る`;
  if ("leaveWoodForBoar" in opt) return `木${opt.leaveWoodForBoar.amount}を残して猪1を得る`;
  if ("fishermanDouble" in opt) return `累積食料を2倍にする (+${opt.fishermanDouble.extraFood})`;
  if ("jugglerDouble" in opt) return `小劇場食料を2倍にする (+${opt.jugglerDouble.extraFood})`;
  if ("bidCornProfiteer" in opt) return `P${opt.bidCornProfiteer.seller + 1} の小麦1を購入する`;
  if ("buyResourceFrom" in opt)
    return `食料${opt.buyResourceFrom.foodCost}で${RESOURCE_JA[opt.buyResourceFrom.res]}+${opt.buyResourceFrom.amount}購入`;
  if ("buyExtraAnimal" in opt) return `食料1で${ANIMAL_JA[opt.buyExtraAnimal.anim]} +1`;
  if ("buyAnimalPair" in opt) return `${ANIMAL_JA[opt.buyAnimalPair.anim]}つがい購入`;
  if ("animalTrainerBuy" in opt) return `${ANIMAL_JA[opt.animalTrainerBuy.anim]}1頭購入`;
  if ("pieceworkerBuy" in opt) return `${RESOURCE_JA[opt.pieceworkerBuy.res]} +1を購入`;
  if ("wetNurseGrow" in opt) return `家族を+${opt.wetNurseGrow.count}人増やす`;
  if ("distributeWood" in opt) return `各スペースへ木${opt.distributeWood.eachAmt}ずつ分配`;
  if ("placeBonusFood" in opt) return `${getSpaceMeta(opt.placeBonusFood.space).nameJa} に食料1を置く`;
  if ("markSpace" in opt) return `${getSpaceMeta(opt.markSpace.space).nameJa} に柵1本を置く`;
  if ("acrobatMove" in opt) return `${getSpaceMeta(opt.acrobatMove.space).nameJa} へ移動`;
  if ("countrymanMove" in opt) return `${getSpaceMeta(opt.countrymanMove.space).nameJa} へ移動`;
  if ("takeClayOrPoints" in opt) return opt.takeClayOrPoints.takePoints ? "ボーナス +2点" : "レンガ +5";
  if ("takeFoodOrPoints" in opt) return opt.takeFoodOrPoints.takePoints ? "ボーナス +2点" : "食料 +3";
  if ("playOccupation" in opt) {
    const c = cardsById.get(opt.playOccupation.cardId);
    return `職業: ${c ? c.nameJa : `#${opt.playOccupation.cardId}`}`;
  }
  if ("playMinorChoice" in opt) {
    const c = cardsById.get(opt.playMinorChoice.play.cardId);
    return `小進歩: ${c ? c.nameJa : `#${opt.playMinorChoice.play.cardId}`}`;
  }
  if ("buyMajorChoice" in opt) {
    return `大進歩: ${MAJOR_META[opt.buyMajorChoice.purchase.id].nameJa}`;
  }
  if ("bakeBread" in opt) return "パンを焼く";
  if ("sowVegCoord" in opt)
    return `野菜を植える (${opt.sowVegCoord.coord.row + 1}行${opt.sowVegCoord.coord.col + 1}列)`;
  if ("sowVirtualCard" in opt) {
    const c = cardsById.get(opt.sowVirtualCard.cardId);
    return `仮想畑に植える: ${c ? c.nameJa : `#${opt.sowVirtualCard.cardId}`}`;
  }
  if ("buildFencesChoice" in opt) return "柵を建設する";
  if ("sowFieldsChoice" in opt) return "畑に種をまく";
  return JSON.stringify(opt);
}

export function ChoiceSheet({ prompt, me, cardsById, submitting, onResolve }: ChoiceSheetProps) {
  const srcCard = cardsById.get(prompt.sourceCard);
  const [selectedCoord, setSelectedCoord] = useState<Coord | null>(null);
  const [pendingFences, setPendingFences] = useState<Set<string>>(new Set());
  const [sowsMap, setSowsMap] = useState<Record<string, CropKind>>({});
  const [sowCardIds, setSowCardIds] = useState<number[]>([]);
  const [bakeMajCounts, setBakeMajCounts] = useState<Record<string, number>>({});
  const [bakeCardCounts, setBakeCardCounts] = useState<Record<number, number>>({});
  const [moveSpace, setMoveSpace] = useState<ActionSpaceId | null>(null);
  const [movePlow, setMovePlow] = useState<Coord | null>(null);

  const hasPass = prompt.options.includes("pass");

  // Detect special interactive option kinds
  const coordOptions: { coord: Coord; opt: ChoiceOption }[] = [];
  for (const o of prompt.options) {
    if (typeof o !== "object") continue;
    if ("plowCoord" in o) coordOptions.push({ coord: o.plowCoord.coord, opt: o });
    else if ("buildFreeStableCoord" in o) coordOptions.push({ coord: o.buildFreeStableCoord.coord, opt: o });
    else if ("buildFreeRoomCoord" in o) coordOptions.push({ coord: o.buildFreeRoomCoord.coord, opt: o });
    else if ("buildMiniPasture" in o) coordOptions.push({ coord: o.buildMiniPasture.coord, opt: o });
    else if ("sowVegCoord" in o) coordOptions.push({ coord: o.sowVegCoord.coord, opt: o });
  }
  const hasFenceChoice = prompt.options.some((o) => typeof o === "object" && "buildFencesChoice" in o);
  const hasSowChoice = prompt.options.some((o) => typeof o === "object" && "sowFieldsChoice" in o);
  const hasBakeChoice = prompt.options.some((o) => typeof o === "object" && "bakeBread" in o);
  const moveOptions = prompt.options.filter(
    (o): o is Extract<ChoiceOption, { acrobatMove: unknown } | { countrymanMove: unknown }> =>
      typeof o === "object" && ("acrobatMove" in o || "countrymanMove" in o)
  );

  const virtualEmptyCards = (me.cardStates ?? []).flatMap((cs) =>
    cs.virtualFields.filter((vf) => vf.remaining === 0).map(() => cs.cardId)
  );

  const ownedBakeMajors = me.majors.filter((m) => MAJOR_META[m].bakeFood !== undefined);
  const ownedBakeCards = me.playedMinors
    .map((cid) => cardsById.get(cid))
    .filter((c): c is CardCatalogEntry => !!c && !!c.bakeSpec);

  const coordKeySet = new Set(coordOptions.map((x) => `${x.coord.row},${x.coord.col}`));

  function toggleFence(key: string) {
    setPendingFences((prev) => {
      const next = new Set(prev);
      if (next.has(key)) next.delete(key);
      else next.add(key);
      return next;
    });
  }

  function cycleSow(c: Coord) {
    const k = `${c.row},${c.col}`;
    setSowsMap((prev) => {
      const cur = prev[k];
      const next = { ...prev };
      if (!cur) next[k] = "grain";
      else if (cur === "grain") next[k] = "vegetable";
      else delete next[k];
      return next;
    });
  }

  function submitBake() {
    const bakes: [EquipmentRef, number][] = [];
    for (const [m, n] of Object.entries(bakeMajCounts)) {
      if (n > 0) bakes.push([{ major: { id: m as MajorImprovementId } }, n]);
    }
    for (const [cid, n] of Object.entries(bakeCardCounts)) {
      if (n > 0) bakes.push([{ card: { id: Number(cid) } }, n]);
    }
    if (bakes.length > 0) onResolve({ bakeBread: { bakes } });
  }

  function submitMove() {
    if (!moveSpace) return;
    const isAcrobat = moveOptions.some((o) => "acrobatMove" in o);
    let opt: PlacementOption = "none";
    const sows: [Coord, CropKind][] = Object.entries(sowsMap).map(([k, crop]) => {
      const [r, c] = k.split(",").map(Number);
      return [{ row: r, col: c }, crop];
    });
    if (moveSpace === "plow1Field" && movePlow) {
      opt = { plowField: { coord: movePlow, extraCoords: [] } };
    } else if (moveSpace === "roundPlowAndSow") {
      opt = { plowAndSow: { plow: movePlow, sows, sowCards: sowCardIds, extraPlows: [] } };
    } else if (moveSpace === "roundSowAndBake") {
      const bakes: [MajorImprovementId, number][] = Object.entries(bakeMajCounts)
        .filter(([, n]) => n > 0)
        .map(([m, n]) => [m as MajorImprovementId, n]);
      const cardBakes: [number, number][] = Object.entries(bakeCardCounts)
        .filter(([, n]) => n > 0)
        .map(([c, n]) => [Number(c), n]);
      opt = { sowAndBake: { sows, bakes, sowCards: sowCardIds, cardBakes, serfTradeToVeg: false } };
    }
    if (isAcrobat) onResolve({ acrobatMove: { space: moveSpace, opt } });
    else onResolve({ countrymanMove: { space: moveSpace, opt } });
  }

  const isEmptyField = (c: Coord) => {
    const cell = me.farm.cells[c.row * 5 + c.col];
    return !!cell && typeof cell.tile === "object" && "field" in cell.tile && cell.tile.field.crop === null;
  };
  const isEmptyCell = (c: Coord) => {
    const cell = me.farm.cells[c.row * 5 + c.col];
    return !!cell && cell.tile === "empty" && !cell.hasStable;
  };

  const showInteractive = coordOptions.length > 0 || hasFenceChoice || hasSowChoice || hasBakeChoice || moveOptions.length > 0;

  return (
    <div className="modal-backdrop">
      <div className="modal-sheet">
        <div className="panel-title" style={{ marginBottom: 0 }}>
          <span>割り込み選択</span>
          <span className="badge pick">
            {srcCard ? `${srcCard.nameJa} (#${prompt.sourceCard})` : `#${prompt.sourceCard}`}
          </span>
        </div>
        <p className="small" style={{ margin: 0 }}>
          {prompt.description}
        </p>

        {/* Coordinate FarmGrid picker */}
        {coordOptions.length > 0 && (
          <>
            <FarmGrid
              farm={me.farm}
              mode="cell-select"
              isCellSelectable={(c) => coordKeySet.has(`${c.row},${c.col}`)}
              selectedCells={selectedCoord ? [selectedCoord] : []}
              onCellClick={(c) => setSelectedCoord(c)}
            />
            <button
              type="button"
              className="btn btn-primary"
              disabled={submitting || !selectedCoord}
              onClick={() => {
                if (!selectedCoord) return;
                const match = coordOptions.find(
                  (x) => x.coord.row === selectedCoord.row && x.coord.col === selectedCoord.col
                );
                if (match) onResolve(match.opt);
              }}
            >
              選択マスで確定
            </button>
          </>
        )}

        {/* Interactive fence builder choice */}
        {hasFenceChoice && (
          <>
            <div className="small muted">
              辺をタップして柵を選択（選択中: {pendingFences.size}本）
            </div>
            <FarmGrid
              farm={me.farm}
              mode="fence-edit"
              pendingFences={pendingFences}
              onFenceToggle={toggleFence}
            />
            <button
              type="button"
              className="btn btn-primary"
              disabled={submitting || pendingFences.size === 0}
              onClick={() =>
                onResolve({ buildFencesChoice: { edges: Array.from(pendingFences).map(keyToFence) } })
              }
            >
              この柵レイアウトで確定
            </button>
          </>
        )}

        {/* Interactive sow choice */}
        {hasSowChoice && (
          <>
            <div className="small muted">空の畑をタップして種まき（空 → 麦 → 菜）</div>
            <FarmGrid
              farm={me.farm}
              mode="cell-select"
              isCellSelectable={isEmptyField}
              cellBadges={Object.fromEntries(
                Object.entries(sowsMap).map(([k, crop]) => [k, crop === "grain" ? "麦" : "菜"])
              )}
              onCellClick={cycleSow}
            />
            {virtualEmptyCards.length > 0 && (
              <div className="chip-list">
                {Array.from(new Set(virtualEmptyCards)).map((cid) => {
                  const chosen = sowCardIds.filter((x) => x === cid).length;
                  const maxSlots = virtualEmptyCards.filter((x) => x === cid).length;
                  return (
                    <button
                      key={cid}
                      type="button"
                      className={`chip ${chosen > 0 ? "active" : ""}`}
                      onClick={() =>
                        setSowCardIds((prev) =>
                          chosen < maxSlots ? [...prev, cid] : prev.filter((x) => x !== cid)
                        )
                      }
                    >
                      仮想畑: {cardsById.get(cid)?.nameJa ?? `#${cid}`} ({chosen}/{maxSlots})
                    </button>
                  );
                })}
              </div>
            )}
            <button
              type="button"
              className="btn btn-primary"
              disabled={submitting || (Object.keys(sowsMap).length === 0 && sowCardIds.length === 0)}
              onClick={() =>
                onResolve({
                  sowFieldsChoice: {
                    sows: Object.entries(sowsMap).map(([k, crop]) => {
                      const [r, c] = k.split(",").map(Number);
                      return [{ row: r, col: c }, crop];
                    }),
                    sowCards: sowCardIds,
                  },
                })
              }
            >
              種まきを確定
            </button>
          </>
        )}

        {/* Interactive bread baking choice */}
        {hasBakeChoice && (
          <div className="panel" style={{ marginBottom: 0 }}>
            <div className="small" style={{ fontWeight: 700, marginBottom: 6 }}>
              パン焼き数量を指定（所持小麦: {me.supply.grain}）
            </div>
            {ownedBakeMajors.map((m) => (
              <div className="field-row" key={m} style={{ justifyContent: "space-between" }}>
                <span className="small">
                  {MAJOR_META[m].nameJa} (1麦→飯{MAJOR_META[m].bakeFood})
                </span>
                <input
                  id={`choice-bake-major-${m}`}
                  name={`choiceBakeMajor_${m}`}
                  aria-label={`${MAJOR_META[m].nameJa}のパン焼き数`}
                  type="number"
                  className="compact"
                  min={0}
                  max={MAJOR_META[m].bakeMax ?? 10}
                  value={bakeMajCounts[m] ?? 0}
                  onChange={(e) =>
                    setBakeMajCounts((p) => ({ ...p, [m]: Math.max(0, Number(e.target.value) || 0) }))
                  }
                />
              </div>
            ))}
            {ownedBakeCards.map((c) => (
              <div className="field-row" key={c.id} style={{ justifyContent: "space-between" }}>
                <span className="small">
                  {c.nameJa} (#{c.id}) (1麦→飯{c.bakeSpec?.[1]})
                </span>
                <input
                  id={`choice-bake-card-${c.id}`}
                  name={`choiceBakeCard_${c.id}`}
                  aria-label={`${c.nameJa}のパン焼き数`}
                  type="number"
                  className="compact"
                  min={0}
                  max={c.bakeSpec?.[0] ?? 10}
                  value={bakeCardCounts[c.id] ?? 0}
                  onChange={(e) =>
                    setBakeCardCounts((p) => ({ ...p, [c.id]: Math.max(0, Number(e.target.value) || 0) }))
                  }
                />
              </div>
            ))}
            <button
              type="button"
              className="btn btn-primary"
              style={{ marginTop: 8 }}
              disabled={submitting}
              onClick={submitBake}
            >
              パン焼きを確定
            </button>
          </div>
        )}

        {/* Acrobat / Countryman move choice */}
        {moveOptions.length > 0 && (
          <>
            <div className="chip-list">
              {moveOptions.map((mo, i) => {
                const sid = "acrobatMove" in mo ? mo.acrobatMove.space : mo.countrymanMove.space;
                const active = moveSpace === sid;
                return (
                  <button
                    key={i}
                    type="button"
                    className={`chip ${active ? "active" : ""}`}
                    onClick={() => {
                      setMoveSpace(sid);
                      setMovePlow(null);
                      setSowsMap({});
                    }}
                  >
                    {getSpaceMeta(sid).nameJa}
                  </button>
                );
              })}
            </div>
            {(moveSpace === "plow1Field" || moveSpace === "roundPlowAndSow") && (
              <FarmGrid
                farm={me.farm}
                mode="cell-select"
                compact
                isCellSelectable={(c) => isEmptyCell(c) || (moveSpace === "roundPlowAndSow" && isEmptyField(c))}
                selectedCells={movePlow ? [movePlow] : []}
                cellBadges={{
                  ...(movePlow ? { [`${movePlow.row},${movePlow.col}`]: "耕" } : {}),
                  ...Object.fromEntries(Object.entries(sowsMap).map(([k, cr]) => [k, cr === "grain" ? "麦" : "菜"])),
                }}
                onCellClick={(c) => {
                  if (moveSpace === "roundPlowAndSow" && isEmptyField(c)) cycleSow(c);
                  else setMovePlow(c);
                }}
              />
            )}
            {moveSpace === "roundSowAndBake" && (
              <FarmGrid
                farm={me.farm}
                mode="cell-select"
                compact
                isCellSelectable={isEmptyField}
                cellBadges={Object.fromEntries(Object.entries(sowsMap).map(([k, cr]) => [k, cr === "grain" ? "麦" : "菜"]))}
                onCellClick={cycleSow}
              />
            )}
            <button
              type="button"
              className="btn btn-primary"
              disabled={submitting || !moveSpace}
              onClick={submitMove}
            >
              移動して実行
            </button>
          </>
        )}

        {/* Standard button list for non-interactive options (plus optional pass) */}
        <div className="card-list" style={{ maxHeight: "48vh", overflowY: "auto" }}>
          {prompt.options
            .filter((opt) => {
              if (!showInteractive) return true;
              if (opt === "pass") return false;
              if (typeof opt !== "object") return true;
              if (
                "plowCoord" in opt ||
                "buildFreeStableCoord" in opt ||
                "buildFreeRoomCoord" in opt ||
                "buildMiniPasture" in opt ||
                "sowVegCoord" in opt ||
                "buildFencesChoice" in opt ||
                "sowFieldsChoice" in opt ||
                "bakeBread" in opt ||
                "acrobatMove" in opt ||
                "countrymanMove" in opt
              ) {
                return false;
              }
              return true;
            })
            .map((opt, idx) => (
              <button
                key={idx}
                type="button"
                className="conv-btn"
                disabled={submitting}
                onClick={() => onResolve(opt)}
              >
                <span>{optionLabel(opt, cardsById)}</span>
                {opt === "pass" ? (
                  <span className="muted xsmall">スキップ</span>
                ) : (
                  <span className="badge vp">選択</span>
                )}
              </button>
            ))}
          {showInteractive && hasPass && (
            <button
              type="button"
              className="btn btn-secondary"
              disabled={submitting}
              onClick={() => onResolve("pass")}
            >
              パスする
            </button>
          )}
        </div>
      </div>
    </div>
  );
}
