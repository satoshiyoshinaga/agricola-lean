import { useState } from "react";
import {
  ANIMAL_JA,
  MAJOR_META,
  RESOURCE_JA,
  getCardCounter,
  getCardRuntime,
  hasCard,
  isWellBuilt,
  ownsOven,
  type Animal,
  type CardAbilityArg,
  type CardCatalogEntry,
  type CookItem,
  type Coord,
  type FoodConversion,
  type PublicGameView,
  type PublicPlayerView,
  type Resource,
} from "../types/agricola";
import { FarmGrid } from "./FarmGrid";

const BUILD_MATS: Resource[] = ["wood", "clay", "reed", "stone"];

interface CardAbilitiesPanelProps {
  me: PublicPlayerView;
  pub: PublicGameView;
  cardsById: Map<number, CardCatalogEntry>;
  phaseKind: string;
  submitting: boolean;
  foodOnly?: boolean;
  onConvertToFood: (conv: FoodConversion, count: number) => void;
  onUseCardAbility: (cardId: number, arg: CardAbilityArg) => void;
}

export function CardAbilitiesPanel({
  me,
  pub,
  cardsById,
  phaseKind,
  submitting,
  foodOnly = false,
  onConvertToFood,
  onUseCardAbility,
}: CardAbilitiesPanelProps) {
  const [dockFrom, setDockFrom] = useState<Resource>("wood");
  const [dockTo, setDockTo] = useState<Resource>("clay");
  const [roomAbilityCard, setRoomAbilityCard] = useState<number | null>(null);
  const [roomCoord, setRoomCoord] = useState<Coord | null>(null);
  const [basinCount, setBasinCount] = useState(1);
  const [peltsCount, setPeltsCount] = useState(1);

  const wellBuilt = isWellBuilt(pub);
  const playerOwnsOven = ownsOven(me, cardsById);
  const cookMajors = me.majors.filter((m) => MAJOR_META[m].cookRates);
  const cookCards = me.playedMinors
    .map((cid) => cardsById.get(cid))
    .filter((c): c is CardCatalogEntry => !!c && !!c.cookRates && c.cookRates.length > 0);

  const grocerTop = getCardRuntime(me, 184)?.resourceStack[0];
  const boarSlots = getCardCounter(me, 273, "boarSlots");
  const peltsAvail = getCardCounter(me, 339, "peltsAvailable");
  const peltsPlaced = getCardCounter(me, 339, "peltsFood");
  const peltsRoomCap = Math.max(0, me.scoreSummary.rooms - peltsPlaced);
  const peltsMax = Math.min(peltsAvail, peltsRoomCap, me.supply.food);

  const has151 = hasCard(me, 151) && !getCardRuntime(me, 151)?.usedOnce;
  const has191 = hasCard(me, 191) && !getCardRuntime(me, 191)?.usedOnce;

  const isEmptyCell = (c: Coord) => {
    const cell = me.farm.cells[c.row * 5 + c.col];
    return !!cell && cell.tile === "empty" && !cell.hasStable;
  };

  return (
    <>
      <div className="section-label">食料変換（いつでも可）</div>
      <div className="card-list">
        <button
          type="button"
          className="conv-btn"
          disabled={submitting || me.supply.grain < 1}
          onClick={() => onConvertToFood("rawGrain", 1)}
        >
          <span>小麦1 → 食料1</span>
          <span className="muted small mono">残 {me.supply.grain}</span>
        </button>
        <button
          type="button"
          className="conv-btn"
          disabled={submitting || me.supply.vegetable < 1}
          onClick={() => onConvertToFood("rawVegetable", 1)}
        >
          <span>野菜1 → 食料1</span>
          <span className="muted small mono">残 {me.supply.vegetable}</span>
        </button>

        {hasCard(me, 17) && (
          <button
            type="button"
            className="conv-btn"
            disabled={submitting || me.supply.grain < 1}
            onClick={() => onConvertToFood("windmillGrain", 1)}
          >
            <span>風車 (#17): 小麦1 → 食料2</span>
            <span className="muted small mono">残 {me.supply.grain}</span>
          </button>
        )}

        {cookMajors.map((imp) => {
          const rates = MAJOR_META[imp].cookRates!;
          return (["vegetable", "sheep", "boar", "cattle"] as CookItem[]).map((item) => {
            const rate = rates[item];
            if (!rate) return null;
            const stock = item === "vegetable" ? me.supply.vegetable : me.livestock[item];
            return (
              <button
                key={`${imp}-${item}`}
                type="button"
                className="conv-btn"
                disabled={submitting || stock < 1}
                onClick={() => onConvertToFood({ cook: { imp, item } }, 1)}
              >
                <span>
                  {MAJOR_META[imp].nameJa}: {item === "vegetable" ? "野菜" : ANIMAL_JA[item]}1 → 食料{rate}
                </span>
                <span className="muted small mono">残 {stock}</span>
              </button>
            );
          });
        })}

        {cookCards.map((card) =>
          (card.cookRates ?? []).map(([item, rate]) => {
            const stock = item === "vegetable" ? me.supply.vegetable : me.livestock[item];
            return (
              <button
                key={`cc-${card.id}-${item}`}
                type="button"
                className="conv-btn"
                disabled={submitting || stock < 1}
                onClick={() => onConvertToFood({ cookCard: { cardId: card.id, item } }, 1)}
              >
                <span>
                  {card.nameJa} (#{card.id}): {item === "vegetable" ? "野菜" : ANIMAL_JA[item]}1 → 食料{rate}
                </span>
                <span className="muted small mono">残 {stock}</span>
              </button>
            );
          })
        )}

        {hasCard(me, 158) && (
          <button
            type="button"
            className="conv-btn"
            disabled={submitting || me.supply.wood < 1}
            onClick={() => onConvertToFood("turnerWood", 1)}
          >
            <span>ろくろ師 (#158): 木材1 → 食料1</span>
            <span className="muted small mono">残 {me.supply.wood}</span>
          </button>
        )}

        {hasCard(me, 209) && (
          <button
            type="button"
            className="conv-btn"
            disabled={submitting || me.supply.stone < 1}
            onClick={() => onConvertToFood("quarrymanStone", 1)}
          >
            <span>石工 (#209): 石材1 → 食料2</span>
            <span className="muted small mono">残 {me.supply.stone}</span>
          </button>
        )}

        {hasCard(me, 162) && (
          <>
            {(["sheep", "boar", "cattle"] as const).map((item) => {
              const rate = item === "sheep" ? 2 : item === "boar" ? 3 : 4;
              return (
                <button
                  key={`ms-${item}`}
                  type="button"
                  className="conv-btn"
                  disabled={submitting || !playerOwnsOven || me.livestock[item] < 1}
                  onClick={() => onConvertToFood({ meatSeller: { item } }, 1)}
                >
                  <span>
                    肉屋 (#162): {ANIMAL_JA[item]}1 → 食料{rate} {!playerOwnsOven ? "(要暖炉)" : ""}
                  </span>
                  <span className="muted small mono">残 {me.livestock[item]}</span>
                </button>
              );
            })}
          </>
        )}

        {hasCard(me, 247) && (
          <>
            {(["sheep", "boar", "cattle"] as const).map((item) => {
              const rate = item === "sheep" ? 1 : item === "boar" ? 2 : 3;
              return (
                <button
                  key={`bt-${item}`}
                  type="button"
                  className="conv-btn"
                  disabled={submitting || me.livestock[item] < 1}
                  onClick={() => onConvertToFood({ butcher: { item } }, 1)}
                >
                  <span>
                    屠殺人 (#247): {ANIMAL_JA[item]}1 → 食料{rate}
                  </span>
                  <span className="muted small mono">残 {me.livestock[item]}</span>
                </button>
              );
            })}
          </>
        )}

        {hasCard(me, 285) && (
          <>
            <button
              type="button"
              className="conv-btn"
              disabled={submitting || me.supply.clay < 1}
              onClick={() => onConvertToFood({ tinsmithClay: { wellPair: false } }, 1)}
            >
              <span>ブリキ職人 (#285): 煉1 → 食料1</span>
              <span className="muted small mono">残 {me.supply.clay}</span>
            </button>
            <button
              type="button"
              className="conv-btn"
              disabled={submitting || !wellBuilt || me.supply.clay < 2}
              onClick={() => onConvertToFood({ tinsmithClay: { wellPair: true } }, 1)}
            >
              <span>ブリキ職人 (#285): 煉2 → 食料3 {!wellBuilt ? "(井戸未建)" : ""}</span>
              <span className="muted small mono">残 {me.supply.clay}</span>
            </button>
          </>
        )}
      </div>

      {!foodOnly && (
        <>
          <div className="section-label">カード特殊能力（いつでも可）</div>
          <div className="card-list">
            {hasCard(me, 50) && me.farm.houseType === "wood" && (
              <button
                type="button"
                className="conv-btn"
                disabled={submitting}
                onClick={() => onUseCardAbility(50, { trowelRenovate: { clayForReed: 0 } })}
              >
                <span>こて (#50): 木 → 煉 へ改築</span>
                <span className="badge vp">発動</span>
              </button>
            )}

            {hasCard(me, 303) && me.farm.houseType === "clay" && (
              <button
                type="button"
                className="conv-btn"
                disabled={submitting}
                onClick={() => onUseCardAbility(303, { stoneBreakerRenovate: { clayForReed: 0 } })}
              >
                <span>石打ち (#303): 煉 → 石 へ改築</span>
                <span className="badge vp">発動</span>
              </button>
            )}

            {hasCard(me, 88) && phaseKind === "work" && (
              <button
                type="button"
                className="conv-btn"
                disabled={submitting || me.availableWorkers < 2}
                onClick={() => onUseCardAbility(88, "activateLasso")}
              >
                <span>投げ縄 (#88): 連続2手番を有効化</span>
                <span className="badge vp">発動</span>
              </button>
            )}

            {hasCard(me, 184) && (
              <button
                type="button"
                className="conv-btn"
                disabled={submitting || !grocerTop || me.supply.food < 1}
                onClick={() => onUseCardAbility(184, "grocerBuy")}
              >
                <span>
                  食料品店 (#184): 食料1 → {grocerTop ? RESOURCE_JA[grocerTop] : "完売"}
                </span>
                <span className="muted small mono">残飯 {me.supply.food}</span>
              </button>
            )}

            {hasCard(me, 185) && (
              <>
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || me.supply.clay < 2}
                  onClick={() => onUseCardAbility(185, { clayFirer: { bulk: false } })}
                >
                  <span>レンガ焼き (#185): 煉2 → 石1</span>
                  <span className="muted small mono">残煉 {me.supply.clay}</span>
                </button>
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || me.supply.clay < 3}
                  onClick={() => onUseCardAbility(185, { clayFirer: { bulk: true } })}
                >
                  <span>レンガ焼き (#185): 煉3 → 石2</span>
                  <span className="muted small mono">残煉 {me.supply.clay}</span>
                </button>
              </>
            )}

            {hasCard(me, 186) && (
              <>
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || me.supply.clay < 2}
                  onClick={() => onUseCardAbility(186, { claySellerRes: { res: "reed" } })}
                >
                  <span>レンガ商人 (#186): 煉2 → 葦1</span>
                  <span className="muted small mono">残煉 {me.supply.clay}</span>
                </button>
                <button
                  type="button"
                  className="conv-btn"
                  disabled={submitting || me.supply.clay < 3}
                  onClick={() => onUseCardAbility(186, { claySellerRes: { res: "stone" } })}
                >
                  <span>レンガ商人 (#186): 煉3 → 石1</span>
                  <span className="muted small mono">残煉 {me.supply.clay}</span>
                </button>
                {(
                  [
                    ["sheep", 2],
                    ["boar", 3],
                    ["cattle", 4],
                  ] as [Animal, number][]
                ).map(([a, cost]) => (
                  <button
                    key={`csa-${a}`}
                    type="button"
                    className="conv-btn"
                    disabled={submitting || me.supply.clay < cost}
                    onClick={() => onUseCardAbility(186, { claySellerAnimal: { anim: a } })}
                  >
                    <span>
                      レンガ商人 (#186): 煉{cost} → {ANIMAL_JA[a]}1
                    </span>
                    <span className="muted small mono">残煉 {me.supply.clay}</span>
                  </button>
                ))}
              </>
            )}

            {hasCard(me, 171) && (
              <div className="panel" style={{ marginBottom: 0 }}>
                <div className="small" style={{ fontWeight: 700, marginBottom: 6 }}>
                  港湾労働者 (#171): 資材交換（木3/他2 → 他1）
                </div>
                <div className="field-row">
                  <select
                    id="dock-from-res"
                    name="dockFromRes"
                    aria-label="交換元の資材"
                    value={dockFrom}
                    onChange={(e) => setDockFrom(e.target.value as Resource)}
                    style={{ flex: 1, padding: 8, borderRadius: 8, border: "1px solid var(--border)" }}
                  >
                    {BUILD_MATS.map((r) => (
                      <option key={r} value={r}>
                        払う: {RESOURCE_JA[r]} ({r === "wood" ? 3 : 2})
                      </option>
                    ))}
                  </select>
                  <span>→</span>
                  <select
                    id="dock-to-res"
                    name="dockToRes"
                    aria-label="交換先の資材"
                    value={dockTo}
                    onChange={(e) => setDockTo(e.target.value as Resource)}
                    style={{ flex: 1, padding: 8, borderRadius: 8, border: "1px solid var(--border)" }}
                  >
                    {BUILD_MATS.map((r) => (
                      <option key={r} value={r}>
                        得る: {RESOURCE_JA[r]} (1)
                      </option>
                    ))}
                  </select>
                </div>
                <button
                  type="button"
                  className="btn btn-secondary"
                  style={{ width: "100%", marginTop: 6 }}
                  disabled={submitting || dockFrom === dockTo || me.supply[dockFrom] < (dockFrom === "wood" ? 3 : 2)}
                  onClick={() => onUseCardAbility(171, { dockWorkerTrade: { fromRes: dockFrom, toRes: dockTo } })}
                >
                  交換を実行
                </button>
              </div>
            )}

            {hasCard(me, 239) && (
              <button
                type="button"
                className="conv-btn"
                disabled={submitting || me.supply.grain < 1}
                onClick={() => onUseCardAbility(239, "cornProfiteer")}
              >
                <span>脱穀職人 (#239): 小麦1 → 食料3（競り）</span>
                <span className="muted small mono">残麦 {me.supply.grain}</span>
              </button>
            )}

            {hasCard(me, 273) && (
              <div className="panel" style={{ marginBottom: 0 }}>
                <div className="field-row" style={{ justifyContent: "space-between" }}>
                  <span className="small">
                    <strong>骨細工 (#273)</strong> 木材を積む（枠 {boarSlots} / 木 {me.supply.wood}）
                  </span>
                  <input
                    id="basin-wood-count"
                    name="basinWoodCount"
                    aria-label="骨細工に積む木材数"
                    type="number"
                    className="compact"
                    min={1}
                    max={Math.max(1, Math.min(boarSlots, me.supply.wood))}
                    value={basinCount}
                    onChange={(e) => setBasinCount(Math.max(1, Number(e.target.value) || 1))}
                  />
                </div>
                <button
                  type="button"
                  className="btn btn-secondary"
                  style={{ width: "100%", marginTop: 6 }}
                  disabled={submitting || boarSlots < basinCount || me.supply.wood < basinCount}
                  onClick={() => onUseCardAbility(273, { placeBasinWood: { count: basinCount } })}
                >
                  木{basinCount}を積む
                </button>
              </div>
            )}

            {hasCard(me, 297) && (
              <button
                type="button"
                className="conv-btn"
                disabled={submitting || me.livestock.sheep < 3}
                onClick={() => onUseCardAbility(297, "sheepFarmerTrade")}
              >
                <span>羊農 (#297): 羊3 → 猪1＋牛1</span>
                <span className="muted small mono">残羊 {me.livestock.sheep}</span>
              </button>
            )}

            {hasCard(me, 339) && (
              <div className="panel" style={{ marginBottom: 0 }}>
                <div className="field-row" style={{ justifyContent: "space-between" }}>
                  <span className="small">
                    <strong>毛皮 (#339)</strong> 食料を積む（枠 {peltsAvail} / 部屋残 {peltsRoomCap}）
                  </span>
                  <input
                    id="pelts-food-count"
                    name="peltsFoodCount"
                    aria-label="毛皮に積む食料数"
                    type="number"
                    className="compact"
                    min={1}
                    max={Math.max(1, peltsMax)}
                    value={peltsCount}
                    onChange={(e) => setPeltsCount(Math.max(1, Number(e.target.value) || 1))}
                  />
                </div>
                <button
                  type="button"
                  className="btn btn-secondary"
                  style={{ width: "100%", marginTop: 6 }}
                  disabled={submitting || peltsMax < peltsCount}
                  onClick={() => onUseCardAbility(339, { placePeltsFood: { count: peltsCount } })}
                >
                  食料{peltsCount}を積む（+点）
                </button>
              </div>
            )}

            {(has151 || has191) && (
              <div className="panel" style={{ marginBottom: 0 }}>
                <div className="chip-list">
                  {has151 && (
                    <button
                      type="button"
                      className={`chip ${roomAbilityCard === 151 ? "active" : ""}`}
                      onClick={() => {
                        setRoomAbilityCard(roomAbilityCard === 151 ? null : 151);
                        setRoomCoord(null);
                      }}
                    >
                      棟梁 (#151): 無料部屋増築
                    </button>
                  )}
                  {has191 && (
                    <button
                      type="button"
                      className={`chip ${roomAbilityCard === 191 ? "active" : ""}`}
                      onClick={() => {
                        setRoomAbilityCard(roomAbilityCard === 191 ? null : 191);
                        setRoomCoord(null);
                      }}
                    >
                      石屋 (#191): 無料部屋増築
                    </button>
                  )}
                </div>
                {roomAbilityCard !== null && (
                  <div style={{ marginTop: 8 }}>
                    <FarmGrid
                      farm={me.farm}
                      mode="cell-select"
                      isCellSelectable={isEmptyCell}
                      selectedCells={roomCoord ? [roomCoord] : []}
                      onCellClick={(c) => setRoomCoord(c)}
                    />
                    <button
                      type="button"
                      className="btn btn-primary"
                      style={{ marginTop: 8 }}
                      disabled={submitting || !roomCoord}
                      onClick={() => {
                        if (!roomCoord) return;
                        onUseCardAbility(roomAbilityCard, { freeBuildRoom: { coord: roomCoord } });
                        setRoomAbilityCard(null);
                        setRoomCoord(null);
                      }}
                    >
                      ここに無料で部屋を建てる
                    </button>
                  </div>
                )}
              </div>
            )}

            {!hasCard(me, 50) &&
              !hasCard(me, 303) &&
              !hasCard(me, 88) &&
              !hasCard(me, 184) &&
              !hasCard(me, 185) &&
              !hasCard(me, 186) &&
              !hasCard(me, 171) &&
              !hasCard(me, 239) &&
              !hasCard(me, 273) &&
              !hasCard(me, 297) &&
              !hasCard(me, 339) &&
              !has151 &&
              !has191 && (
                <div className="muted xsmall" style={{ padding: "4px 2px" }}>
                  発動可能な特殊能力カードはありません
                </div>
              )}
          </div>
        </>
      )}
    </>
  );
}
