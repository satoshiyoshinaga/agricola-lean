import { useState } from "react";
import {
  MAJOR_META,
  PLOW_CARD_IDS,
  RESOURCE_JA,
  getSpaceMeta,
  hasCard,
  keyToFence,
  mkCostPayment,
  mkMajorPurchase,
  mkMinorPlay,
  type ActionSpaceId,
  type Animal,
  type CardCatalogEntry,
  type Coord,
  type CropKind,
  type EquipmentRef,
  type MajorImprovementId,
  type MinorPlay,
  type PlacementOption,
  type PrivateHandView,
  type PublicPlayerView,
  type Resource,
  type SpaceState,
} from "../types/agricola";
import { CardItem } from "./CardItem";
import { FarmGrid } from "./FarmGrid";

interface ActionSheetProps {
  space: SpaceState;
  me: PublicPlayerView;
  privateHand: PrivateHandView;
  availableMajors: MajorImprovementId[];
  round: number;
  cardsById: Map<number, CardCatalogEntry>;
  submitting: boolean;
  onSubmit: (space: ActionSpaceId, opt: PlacementOption) => void;
  onClose: () => void;
}

export function ActionSheet({
  space,
  me,
  privateHand,
  availableMajors,
  round,
  cardsById,
  submitting,
  onSubmit,
  onClose,
}: ActionSheetProps) {
  const meta = getSpaceMeta(space.id);
  const spaceName = typeof space.id === "string" ? space.id : "cardSpace";

  // Interactive editors state
  const [plowCoords, setPlowCoords] = useState<Coord[]>([]);
  const [buildMode, setBuildMode] = useState<"room" | "stable">("room");
  const [rooms, setRooms] = useState<Coord[]>([]);
  const [stables, setStables] = useState<Coord[]>([]);
  const [tpMode, setTpMode] = useState<"food" | "room">("food");
  const [tpRoom, setTpRoom] = useState<Coord | null>(null);
  const [animalChoice, setAnimalChoice] = useState<Animal>("sheep");
  const [pendingFences, setPendingFences] = useState<Set<string>>(new Set());
  const [sowsMap, setSowsMap] = useState<Record<string, CropKind>>({});
  const [sowCardIds, setSowCardIds] = useState<number[]>([]);
  const [bakeCounts, setBakeCounts] = useState<Record<string, number>>({});
  const [cardBakeCounts, setCardBakeCounts] = useState<Record<number, number>>({});
  const [serfTradeToVeg, setSerfTradeToVeg] = useState(false);

  const [selectedOcc, setSelectedOcc] = useState<number | null>(null);
  const [usePerpetualStudent, setUsePerpetualStudent] = useState(false);
  const [selectedMinor, setSelectedMinor] = useState<number | null>(null);
  const [minorBranch, setMinorBranch] = useState<boolean>(false);
  const [minorReturnMajor, setMinorReturnMajor] = useState<MajorImprovementId | null>(null);
  const [minorSacrificed, setMinorSacrificed] = useState<EquipmentRef[]>([]);
  const [minorDiscountRes, setMinorDiscountRes] = useState<Resource | null>(null);

  const [occOrFamMode, setOccOrFamMode] = useState<"occ" | "fam">("occ");
  const [majorOrMinorMode, setMajorOrMinorMode] = useState<"major" | "minor">("major");
  const [selectedMajor, setSelectedMajor] = useState<MajorImprovementId | null>(null);
  const [upgradeFromFp, setUpgradeFromFp] = useState<MajorImprovementId | null>(null);
  const [immBakeCounts, setImmBakeCounts] = useState<Record<string, number>>({});
  const [majorDiscountRes, setMajorDiscountRes] = useState<Resource | null>(null);
  const [majorDiscountRes2, setMajorDiscountRes2] = useState<Resource[]>([]);
  const [minorSlotMajor, setMinorSlotMajor] = useState<MajorImprovementId | null>(null);

  const [renoMode, setRenoMode] = useState<"none" | "major" | "minor" | "fences">("none");
  const [famWithMinor, setFamWithMinor] = useState(false);

  // Building / renovation card flags
  const [clayForReed, setClayForReed] = useState(0);
  const [useClaySupports, setUseClaySupports] = useState(false);
  const [skipToStone, setSkipToStone] = useState(false);

  const ownedBakeMajors = me.majors.filter((m) => MAJOR_META[m].bakeFood !== undefined);
  const ownedBakeCards = me.playedMinors
    .map((cid) => cardsById.get(cid))
    .filter((c): c is CardCatalogEntry => !!c && !!c.bakeSpec);
  const ownedFireplaces = me.majors.filter((m) => MAJOR_META[m].isFireplace);
  const ownedHearths = me.majors.filter((m) => MAJOR_META[m].isHearth);
  const ownedOvens = me.majors.filter((m) => MAJOR_META[m].isOven);

  const hasMultiPlow = PLOW_CARD_IDS.some((id) => hasCard(me, id));
  const hasClayRoof = hasCard(me, 36);
  const hasClaySupports = hasCard(me, 37);
  const hasConservator = hasCard(me, 200);
  const hasSerf = hasCard(me, 266);
  const hasBakingTray = hasCard(me, 15);
  const hasManufacturer = hasCard(me, 277) && (me.farm.houseType === "clay" || me.farm.houseType === "stone");
  const hasSalesman = hasCard(me, 281);
  const hasPerpetualStudent = hasCard(me, 275);

  // Eligible majors that can occupy a minor improvement slot
  const minorSlotEligibleMajors = availableMajors.filter((m) => {
    if (hasBakingTray && (m === "clayOven" || m === "stoneOven")) return true;
    if (hasCard(me, 33) && m === "pottery") return true;
    if (hasCard(me, 220) && m === "well") return true;
    if (hasManufacturer && (m === "joinery" || m === "pottery" || m === "basketmakersWorkshop")) return true;
    if (hasSalesman) return true;
    return false;
  });

  // Virtual field cards with empty slots
  const virtualEmptySlots = (me.cardStates ?? []).flatMap((cs) =>
    cs.virtualFields.filter((vf) => vf.remaining === 0).map((vf) => ({ cardId: cs.cardId, seed: vf.seed }))
  );
  const virtualCardIdsUnique = Array.from(new Set(virtualEmptySlots.map((x) => x.cardId)));

  function toggleCoordInList(list: Coord[], c: Coord): Coord[] {
    const exists = list.some((x) => x.row === c.row && x.col === c.col);
    return exists ? list.filter((x) => !(x.row === c.row && x.col === c.col)) : [...list, c];
  }

  function togglePlowCoord(c: Coord) {
    if (!hasMultiPlow) {
      setPlowCoords((prev) =>
        prev.length === 1 && prev[0].row === c.row && prev[0].col === c.col ? [] : [c]
      );
      return;
    }
    setPlowCoords((prev) => toggleCoordInList(prev, c));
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

  function buildSowEntries(): [Coord, CropKind][] {
    return Object.entries(sowsMap).map(([k, crop]) => {
      const [r, c] = k.split(",").map(Number);
      return [{ row: r, col: c }, crop];
    });
  }

  function buildBakeEntries(): [MajorImprovementId, number][] {
    return Object.entries(bakeCounts)
      .filter(([, n]) => n > 0)
      .map(([m, n]) => [m as MajorImprovementId, n]);
  }

  function buildCardBakeEntries(): [number, number][] {
    return Object.entries(cardBakeCounts)
      .filter(([, n]) => n > 0)
      .map(([c, n]) => [Number(c), n]);
  }

  function buildMajorPurchaseObj(id: MajorImprovementId, upgradeFp: MajorImprovementId | null) {
    const immBake: [MajorImprovementId, number][] = MAJOR_META[id].isOven
      ? Object.entries(immBakeCounts)
          .filter(([, n]) => n > 0)
          .map(([m, n]) => [m as MajorImprovementId, n])
      : [];
    return mkMajorPurchase(id, {
      upgradeFrom: upgradeFp,
      immediateBake: immBake,
      discountRes:
        hasBakingTray && (id === "clayOven" || id === "stoneOven") ? majorDiscountRes : null,
      discountRes2:
        hasManufacturer && (id === "joinery" || id === "pottery" || id === "basketmakersWorkshop")
          ? majorDiscountRes2
          : [],
    });
  }

  function buildMinorPlayObj(cardId: number): MinorPlay {
    const spec = cardsById.get(cardId);
    return mkMinorPlay(cardId, {
      branchChoices: spec?.hasEitherCost ? [minorBranch] : [],
      returnedMajor: spec?.returnMajorKind ? minorReturnMajor : null,
      sacrificed: spec?.sacrificeCount ? minorSacrificed : [],
      discountRes: cardId === 27 && hasBakingTray ? minorDiscountRes : null,
    });
  }

  function toggleFence(key: string) {
    setPendingFences((prev) => {
      const next = new Set(prev);
      if (next.has(key)) next.delete(key);
      else next.add(key);
      return next;
    });
  }

  function isEmptyCell(c: Coord): boolean {
    const cell = me.farm.cells[c.row * 5 + c.col];
    return !!cell && cell.tile === "empty" && !cell.hasStable;
  }

  function isStableTarget(c: Coord): boolean {
    const cell = me.farm.cells[c.row * 5 + c.col];
    if (!cell || cell.hasStable) return false;
    return cell.tile === "empty" || cell.tile === "pasture";
  }

  function isEmptyField(c: Coord): boolean {
    const cell = me.farm.cells[c.row * 5 + c.col];
    return !!cell && typeof cell.tile === "object" && "field" in cell.tile && cell.tile.field.crop === null;
  }

  function renderVirtualSowPicker() {
    if (virtualCardIdsUnique.length === 0) return null;
    return (
      <div style={{ display: "flex", flexDirection: "column", gap: 4 }}>
        <div className="xsmall muted">カード上の仮想畑へ種まき</div>
        <div className="chip-list">
          {virtualCardIdsUnique.map((cid) => {
            const maxSlots = virtualEmptySlots.filter((x) => x.cardId === cid).length;
            const chosen = sowCardIds.filter((x) => x === cid).length;
            const seed = virtualEmptySlots.find((x) => x.cardId === cid)!.seed;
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
                {cardsById.get(cid)?.nameJa ?? `#${cid}`} ({RESOURCE_JA[seed]}) {chosen}/{maxSlots}
              </button>
            );
          })}
        </div>
      </div>
    );
  }

  function renderBakeControls() {
    return (
      <>
        <div className="section-label" style={{ marginTop: 4 }}>
          パン焼き（所持小麦: {me.supply.grain}）
        </div>
        {ownedBakeMajors.length === 0 && ownedBakeCards.length === 0 ? (
          <div className="muted xsmall">パン焼き設備を所有していません</div>
        ) : (
          <>
            {ownedBakeMajors.map((m) => {
              const mm = MAJOR_META[m];
              const cnt = bakeCounts[m] ?? 0;
              return (
                <div className="field-row" key={m} style={{ justifyContent: "space-between" }}>
                  <span className="small">
                    <strong>{mm.nameJa}</strong>（1麦→飯{mm.bakeFood}
                    {mm.bakeMax ? `, 上限${mm.bakeMax}` : ""}）
                  </span>
                  <input
                    id={`bake-major-${m}`}
                    name={`bakeMajor_${m}`}
                    aria-label={`${mm.nameJa}のパン焼き数`}
                    type="number"
                    className="compact"
                    min={0}
                    max={mm.bakeMax ?? 10}
                    value={cnt}
                    onChange={(e) =>
                      setBakeCounts((prev) => ({
                        ...prev,
                        [m]: Math.max(0, Number(e.target.value) || 0),
                      }))
                    }
                  />
                </div>
              );
            })}
            {ownedBakeCards.map((c) => {
              const cnt = cardBakeCounts[c.id] ?? 0;
              return (
                <div className="field-row" key={c.id} style={{ justifyContent: "space-between" }}>
                  <span className="small">
                    <strong>{c.nameJa}</strong>（1麦→飯{c.bakeSpec?.[1]}
                    {c.bakeSpec?.[0] ? `, 上限${c.bakeSpec[0]}` : ""}）
                  </span>
                  <input
                    id={`bake-card-${c.id}`}
                    name={`bakeCard_${c.id}`}
                    aria-label={`${c.nameJa}のパン焼き数`}
                    type="number"
                    className="compact"
                    min={0}
                    max={c.bakeSpec?.[0] ?? 10}
                    value={cnt}
                    onChange={(e) =>
                      setCardBakeCounts((prev) => ({
                        ...prev,
                        [c.id]: Math.max(0, Number(e.target.value) || 0),
                      }))
                    }
                  />
                </div>
              );
            })}
          </>
        )}
      </>
    );
  }

  function renderBuildModControls(isRenovation: boolean) {
    if (!hasClayRoof && !(hasClaySupports && !isRenovation) && !(hasConservator && isRenovation)) {
      return null;
    }
    return (
      <div className="panel" style={{ marginBottom: 0 }}>
        {hasClayRoof && (
          <div className="field-row" style={{ justifyContent: "space-between" }}>
            <span className="xsmall">レンガの屋根 (#36): 葦の代わりに煉を使う数</span>
            <input
              id="clay-for-reed"
              name="clayForReed"
              aria-label="葦の代わりに使うレンガ数"
              type="number"
              className="compact"
              min={0}
              max={isRenovation ? 1 : 2}
              value={clayForReed}
              onChange={(e) => setClayForReed(Math.max(0, Number(e.target.value) || 0))}
            />
          </div>
        )}
        {hasClaySupports && !isRenovation && me.farm.houseType === "clay" && (
          <label className="toggle-row" style={{ marginTop: 4 }}>
            <span className="xsmall">レンガの柱 (#37): 代替コストを使う</span>
            <input
              id="use-clay-supports"
              name="useClaySupports"
              type="checkbox"
              checked={useClaySupports}
              onChange={(e) => setUseClaySupports(e.target.checked)}
            />
          </label>
        )}
        {hasConservator && isRenovation && me.farm.houseType === "wood" && (
          <label className="toggle-row" style={{ marginTop: 4 }}>
            <span className="xsmall">修理屋 (#200): 木から石へ直接改築</span>
            <input
              id="skip-to-stone"
              name="skipToStone"
              type="checkbox"
              checked={skipToStone}
              onChange={(e) => setSkipToStone(e.target.checked)}
            />
          </label>
        )}
      </div>
    );
  }

  function renderMajorExtras(mid: MajorImprovementId) {
    const mm = MAJOR_META[mid];
    const showHearth = !!mm.isHearth && ownedFireplaces.length > 0;
    const showTray = hasBakingTray && (mid === "clayOven" || mid === "stoneOven");
    const showManuf =
      hasManufacturer && (mid === "joinery" || mid === "pottery" || mid === "basketmakersWorkshop");
    const showImmBake = !!mm.isOven && me.supply.grain > 0;

    if (!showHearth && !showTray && !showManuf && !showImmBake) return null;

    return (
      <div className="panel" style={{ marginBottom: 0 }}>
        {showHearth && (
          <label className="toggle-row">
            <span className="small">
              かまど（{MAJOR_META[ownedFireplaces[0]].nameJa}）を返却して無料アップグレード
            </span>
            <input
              id="upgrade-from-fp"
              name="upgradeFromFp"
              type="checkbox"
              checked={upgradeFromFp !== null}
              onChange={(e) => setUpgradeFromFp(e.target.checked ? ownedFireplaces[0] : null)}
            />
          </label>
        )}
        {showTray && (
          <div className="field-row" style={{ marginTop: 6 }}>
            <span className="xsmall">パン焼き桶 (#15) 1資材割引</span>
            <select
              id="major-discount-res"
              name="majorDiscountRes"
              aria-label="パン焼き桶割引資材"
              value={majorDiscountRes ?? ""}
              onChange={(e) => setMajorDiscountRes((e.target.value || null) as Resource | null)}
              style={{ flex: 1, padding: 6, borderRadius: 8, border: "1px solid var(--border)" }}
            >
              <option value="">割引指定なし</option>
              <option value="clay">レンガ -1</option>
              <option value="stone">石材 -1</option>
            </select>
          </div>
        )}
        {showManuf && (
          <div style={{ marginTop: 6 }}>
            <div className="xsmall muted">工場主 (#277): 2資材まで割引（現在 {majorDiscountRes2.length}/2）</div>
            <div className="chip-list" style={{ marginTop: 4 }}>
              {(["wood", "clay", "reed", "stone"] as Resource[]).map((r) => (
                <button
                  key={r}
                  type="button"
                  className="chip"
                  disabled={majorDiscountRes2.length >= 2}
                  onClick={() => setMajorDiscountRes2((p) => [...p, r])}
                >
                  +{RESOURCE_JA[r]} -1
                </button>
              ))}
              {majorDiscountRes2.length > 0 && (
                <button
                  type="button"
                  className="chip"
                  onClick={() => setMajorDiscountRes2([])}
                >
                  リセット
                </button>
              )}
            </div>
          </div>
        )}
        {showImmBake && (
          <div className="field-row" style={{ marginTop: 6, justifyContent: "space-between" }}>
            <span className="xsmall">即時パン焼き（小麦 {me.supply.grain}）</span>
            <input
              id="immediate-bake"
              name="immediateBake"
              aria-label="即時パン焼き数"
              type="number"
              className="compact"
              min={0}
              max={mm.bakeMax ?? 2}
              value={immBakeCounts[mid] ?? 0}
              onChange={(e) =>
                setImmBakeCounts((p) => ({ ...p, [mid]: Math.max(0, Number(e.target.value) || 0) }))
              }
            />
          </div>
        )}
      </div>
    );
  }

  function renderMajorPicker(list: MajorImprovementId[] = availableMajors) {
    return (
      <>
        <div className="major-grid">
          {list.map((mid) => {
            const mm = MAJOR_META[mid];
            const isSel = selectedMajor === mid;
            const canUpgrade = !!mm.isHearth && ownedFireplaces.length > 0;
            return (
              <button
                key={mid}
                type="button"
                className={`major-tile ${isSel ? "owned" : ""}`}
                style={{ textAlign: "left", cursor: "pointer" }}
                onClick={() => {
                  setSelectedMajor(isSel ? null : mid);
                  setMinorSlotMajor(null);
                  setUpgradeFromFp(canUpgrade && !isSel ? ownedFireplaces[0] : null);
                  setMajorDiscountRes2([]);
                  setImmBakeCounts({});
                }}
              >
                <div>
                  <strong>{mm.nameJa}</strong> <span className="badge vp">+{mm.vp}点</span>
                </div>
                <div className="muted xsmall">{mm.costLabel}</div>
              </button>
            );
          })}
        </div>
        {selectedMajor && renderMajorExtras(selectedMajor)}
      </>
    );
  }

  function renderMinorCostPayment(cardId: number) {
    const spec = cardsById.get(cardId);
    if (!spec) return null;
    const retKind = spec.returnMajorKind;
    const sacCount = spec.sacrificeCount ?? 0;
    const showTray27 = cardId === 27 && hasBakingTray;

    if (!spec.hasEitherCost && !retKind && sacCount === 0 && !showTray27) return null;

    const returnCandidates =
      retKind === "fireplace"
        ? ownedFireplaces
        : retKind === "cookingHearth"
        ? ownedHearths
        : retKind === "oven"
        ? ownedOvens
        : me.majors;

    const toggleSac = (ref: EquipmentRef) => {
      const refStr = JSON.stringify(ref);
      setMinorSacrificed((prev) =>
        prev.some((x) => JSON.stringify(x) === refStr)
          ? prev.filter((x) => JSON.stringify(x) !== refStr)
          : prev.length < sacCount
          ? [...prev, ref]
          : prev
      );
    };

    return (
      <div className="panel" style={{ marginBottom: 0 }}>
        <div className="xsmall" style={{ fontWeight: 700, marginBottom: 6 }}>
          支払い指定（{spec.nameJa}）
        </div>
        {spec.hasEitherCost && (
          <div className="btn-row" style={{ marginBottom: 6 }}>
            <button
              type="button"
              className={`preset-btn ${!minorBranch ? "active" : ""}`}
              onClick={() => setMinorBranch(false)}
            >
              コスト選択肢 A（左）
            </button>
            <button
              type="button"
              className={`preset-btn ${minorBranch ? "active" : ""}`}
              onClick={() => setMinorBranch(true)}
            >
              コスト選択肢 B（右）
            </button>
          </div>
        )}
        {retKind && (
          <div className="field-row">
            <span className="xsmall">返却設備</span>
            <select
              id="minor-return-major"
              name="minorReturnMajor"
              aria-label="返却設備"
              value={minorReturnMajor ?? ""}
              onChange={(e) =>
                setMinorReturnMajor((e.target.value || null) as MajorImprovementId | null)
              }
              style={{ flex: 1, padding: 6, borderRadius: 8, border: "1px solid var(--border)" }}
            >
              <option value="">自動選択</option>
              {returnCandidates.map((m) => (
                <option key={m} value={m}>
                  {MAJOR_META[m].nameJa}
                </option>
              ))}
            </select>
          </div>
        )}
        {sacCount > 0 && (
          <div>
            <div className="xsmall muted">
              破棄する進歩（{minorSacrificed.length}/{sacCount}）
            </div>
            <div className="chip-list" style={{ marginTop: 4 }}>
              {me.majors.map((m) => {
                const ref: EquipmentRef = { major: { id: m } };
                const active = minorSacrificed.some((x) => JSON.stringify(x) === JSON.stringify(ref));
                return (
                  <button
                    key={m}
                    type="button"
                    className={`chip ${active ? "active" : ""}`}
                    onClick={() => toggleSac(ref)}
                  >
                    {MAJOR_META[m].nameJa}
                  </button>
                );
              })}
              {me.playedMinors.map((cid) => {
                const ref: EquipmentRef = { card: { id: cid } };
                const active = minorSacrificed.some((x) => JSON.stringify(x) === JSON.stringify(ref));
                return (
                  <button
                    key={cid}
                    type="button"
                    className={`chip ${active ? "active" : ""}`}
                    onClick={() => toggleSac(ref)}
                  >
                    {cardsById.get(cid)?.nameJa ?? `#${cid}`}
                  </button>
                );
              })}
            </div>
          </div>
        )}
        {showTray27 && (
          <div className="field-row" style={{ marginTop: 6 }}>
            <span className="xsmall">パン焼き桶 (#15) 割引</span>
            <select
              id="minor-discount-res"
              name="minorDiscountRes"
              aria-label="パン焼き桶割引資材"
              value={minorDiscountRes ?? ""}
              onChange={(e) => setMinorDiscountRes((e.target.value || null) as Resource | null)}
              style={{ flex: 1, padding: 6, borderRadius: 8, border: "1px solid var(--border)" }}
            >
              <option value="">なし</option>
              <option value="wood">木材 -1</option>
              <option value="stone">石材 -1</option>
            </select>
          </div>
        )}
      </div>
    );
  }

  function renderMinorPicker(allowMajorAsMinor = false) {
    return (
      <>
        {privateHand.handMinors.length === 0 ? (
          <div className="empty-state">手札に小さい進歩がありません</div>
        ) : (
          <div className="card-list">
            {privateHand.handMinors.map((cid) => (
              <CardItem
                key={cid}
                cardId={cid}
                card={cardsById.get(cid)}
                kindClass="minor"
                selected={selectedMinor === cid}
                interactive
                onClick={() => {
                  const next = selectedMinor === cid ? null : cid;
                  setSelectedMinor(next);
                  setMinorSlotMajor(null);
                  setMinorSacrificed([]);
                  setMinorReturnMajor(null);
                  setMinorBranch(false);
                }}
              />
            ))}
          </div>
        )}
        {selectedMinor !== null && renderMinorCostPayment(selectedMinor)}
        {allowMajorAsMinor && minorSlotEligibleMajors.length > 0 && (
          <>
            <div className="section-label">小進歩枠で建てられる大進歩</div>
            <div className="chip-list">
              {minorSlotEligibleMajors.map((mid) => (
                <button
                  key={mid}
                  type="button"
                  className={`chip ${minorSlotMajor === mid ? "active" : ""}`}
                  onClick={() => {
                    const next = minorSlotMajor === mid ? null : mid;
                    setMinorSlotMajor(next);
                    if (next) setSelectedMinor(null);
                  }}
                >
                  {MAJOR_META[mid].nameJa}
                </button>
              ))}
            </div>
            {minorSlotMajor && renderMajorExtras(minorSlotMajor)}
          </>
        )}
      </>
    );
  }

  function renderOccPicker() {
    if (privateHand.handOccupations.length === 0) {
      return <div className="empty-state">手札に職業がありません</div>;
    }
    return (
      <>
        {hasPerpetualStudent && (
          <label className="toggle-row" style={{ marginBottom: 4 }}>
            <span className="small">ぶらつき学生 (#275): ランダム引き（+食料3）</span>
            <input
              id="use-perpetual-student"
              name="usePerpetualStudent"
              type="checkbox"
              checked={usePerpetualStudent}
              onChange={(e) => setUsePerpetualStudent(e.target.checked)}
            />
          </label>
        )}
        <div className="card-list">
          {privateHand.handOccupations.map((cid) => (
            <CardItem
              key={cid}
              cardId={cid}
              card={cardsById.get(cid)}
              kindClass="occ"
              selected={selectedOcc === cid}
              interactive
              onClick={() => setSelectedOcc(selectedOcc === cid ? null : cid)}
            />
          ))}
        </div>
      </>
    );
  }

  function renderSowBadges(): Record<string, string> {
    const b: Record<string, string> = {};
    for (const [k, crop] of Object.entries(sowsMap)) b[k] = crop === "grain" ? "麦" : "菜";
    return b;
  }

  function renderRoomStableBadges(): Record<string, string> {
    const b: Record<string, string> = {};
    for (const c of rooms) b[`${c.row},${c.col}`] = "部屋";
    for (const c of stables) b[`${c.row},${c.col}`] = "厩";
    return b;
  }

  function handleConfirm() {
    switch (spaceName) {
      case "plow1Field":
        if (plowCoords.length > 0) {
          onSubmit(space.id, {
            plowField: { coord: plowCoords[0], extraCoords: plowCoords.slice(1) },
          });
        }
        return;
      case "buildRoomsOrStables":
        onSubmit(space.id, {
          buildRoomsAndStables: { rooms, stables, clayForReed, useClaySupports },
        });
        return;
      case "build1RoomOrTravelingPlayers":
        if (tpMode === "food") onSubmit(space.id, "none");
        else if (tpRoom)
          onSubmit(space.id, {
            build1RoomOrFood: { room: tpRoom, clayForReed, useClaySupports },
          });
        return;
      case "animalMarket5p":
        onSubmit(space.id, { animalMarket: { choice: animalChoice } });
        return;
      case "roundFences":
        onSubmit(space.id, {
          buildFences: { edges: Array.from(pendingFences).map(keyToFence) },
        });
        return;
      case "roundSowAndBake":
        onSubmit(space.id, {
          sowAndBake: {
            sows: buildSowEntries(),
            bakes: buildBakeEntries(),
            sowCards: sowCardIds,
            cardBakes: buildCardBakeEntries(),
            serfTradeToVeg: hasSerf && serfTradeToVeg,
          },
        });
        return;
      case "roundPlowAndSow":
        onSubmit(space.id, {
          plowAndSow: {
            plow: plowCoords[0] ?? null,
            sows: buildSowEntries(),
            sowCards: sowCardIds,
            extraPlows: plowCoords.slice(1),
          },
        });
        return;
      case "occupationBasic":
        if (selectedOcc !== null)
          onSubmit(space.id, {
            playOccupation: {
              cardId: selectedOcc,
              payment: mkCostPayment({ usePerpetualStudent }),
            },
          });
        return;
      case "occupationOrFamilyFromR5":
        if (occOrFamMode === "occ" && selectedOcc !== null) {
          onSubmit(space.id, {
            playOccupation: {
              cardId: selectedOcc,
              payment: mkCostPayment({ usePerpetualStudent }),
            },
          });
        } else if (occOrFamMode === "fam") {
          onSubmit(
            space.id,
            famWithMinor && minorSlotMajor
              ? { familyAndMinor: { minor: null, majorAsMinor: buildMajorPurchaseObj(minorSlotMajor, null) } }
              : famWithMinor && selectedMinor !== null
              ? { familyAndMinor: { minor: buildMinorPlayObj(selectedMinor), majorAsMinor: null } }
              : "familyGrowth"
          );
        }
        return;
      case "startingPlayerAndMinor":
        onSubmit(space.id, {
          startingPlayer: {
            minor: !minorSlotMajor && selectedMinor !== null ? buildMinorPlayObj(selectedMinor) : null,
            majorAsMinor: minorSlotMajor ? buildMajorPurchaseObj(minorSlotMajor, null) : null,
          },
        });
        return;
      case "roundFamilyGrowth":
      case "roundFamilyNoRoom":
        onSubmit(
          space.id,
          famWithMinor && minorSlotMajor
            ? { familyAndMinor: { minor: null, majorAsMinor: buildMajorPurchaseObj(minorSlotMajor, null) } }
            : famWithMinor && selectedMinor !== null
            ? { familyAndMinor: { minor: buildMinorPlayObj(selectedMinor), majorAsMinor: null } }
            : "familyGrowth"
        );
        return;
      case "roundMajorOrMinor":
        if (majorOrMinorMode === "major" && selectedMajor) {
          onSubmit(space.id, {
            buyMajor: { purchase: buildMajorPurchaseObj(selectedMajor, upgradeFromFp) },
          });
        } else if (majorOrMinorMode === "minor" && selectedMinor !== null) {
          onSubmit(space.id, { playMinor: { play: buildMinorPlayObj(selectedMinor) } });
        }
        return;
      case "roundRenovation1":
        if (renoMode === "major" && selectedMajor) {
          onSubmit(space.id, {
            renovateAndMajor: {
              purchase: buildMajorPurchaseObj(selectedMajor, upgradeFromFp),
              clayForReed,
              skipToStone,
            },
          });
        } else if (renoMode === "minor" && selectedMinor !== null) {
          onSubmit(space.id, {
            renovateAndMinor: {
              play: buildMinorPlayObj(selectedMinor),
              clayForReed,
              skipToStone,
            },
          });
        } else {
          onSubmit(space.id, { renovateAndMajor: { purchase: null, clayForReed, skipToStone } });
        }
        return;
      case "roundRenovation2":
        onSubmit(space.id, {
          renovateAndFences: {
            fences: renoMode === "fences" ? Array.from(pendingFences).map(keyToFence) : [],
            clayForReed,
            skipToStone,
          },
        });
        return;
      default:
        onSubmit(space.id, "none");
    }
  }

  let canConfirm = !submitting;
  if (spaceName === "plow1Field") canConfirm = canConfirm && plowCoords.length > 0;
  if (spaceName === "buildRoomsOrStables") canConfirm = canConfirm && (rooms.length > 0 || stables.length > 0);
  if (spaceName === "build1RoomOrTravelingPlayers" && tpMode === "room") canConfirm = canConfirm && tpRoom !== null;
  if (spaceName === "roundFences") canConfirm = canConfirm && pendingFences.size > 0;
  if (spaceName === "roundSowAndBake") {
    canConfirm =
      canConfirm &&
      (hasSerf ||
        Object.keys(sowsMap).length > 0 ||
        sowCardIds.length > 0 ||
        buildBakeEntries().length > 0 ||
        buildCardBakeEntries().length > 0);
  }
  if (spaceName === "roundPlowAndSow") {
    canConfirm = canConfirm && (plowCoords.length > 0 || Object.keys(sowsMap).length > 0 || sowCardIds.length > 0);
  }
  if (spaceName === "occupationBasic") canConfirm = canConfirm && selectedOcc !== null;
  if (spaceName === "occupationOrFamilyFromR5") {
    canConfirm = canConfirm && (occOrFamMode === "occ" ? selectedOcc !== null : round >= 5);
  }
  if (spaceName === "roundMajorOrMinor") {
    canConfirm = canConfirm && (majorOrMinorMode === "major" ? selectedMajor !== null : selectedMinor !== null);
  }
  if (spaceName === "roundRenovation1") {
    if (renoMode === "major") canConfirm = canConfirm && selectedMajor !== null;
    if (renoMode === "minor") canConfirm = canConfirm && selectedMinor !== null;
  }

  return (
    <div
      className="modal-backdrop"
      onClick={(e) => {
        if (e.target === e.currentTarget) onClose();
      }}
    >
      <div className="modal-sheet">
        <div className="panel-title" style={{ marginBottom: 0 }}>
          <span>{meta.nameJa}</span>
          <button type="button" className="btn btn-secondary btn-small" onClick={onClose}>
            閉じる
          </button>
        </div>
        <div className="muted small">
          {meta.desc}
          {space.accumulated > 0 && meta.accumLabel && (
            <strong style={{ marginLeft: 6, color: "var(--green-dark)" }}>
              現在 {meta.accumLabel}+{space.accumulated}
            </strong>
          )}
          {space.bonusFood > 0 && <span className="badge vp" style={{ marginLeft: 6 }}>+飯{space.bonusFood}</span>}
          {space.bonusWood > 0 && <span className="badge vp" style={{ marginLeft: 6 }}>+木{space.bonusWood}</span>}
        </div>

        {spaceName === "plow1Field" && (
          <>
            <div className="small muted">
              耕す空地を選択{hasMultiPlow ? "（鋤カードで複数可）" : "（1マス）"}
            </div>
            <FarmGrid
              farm={me.farm}
              mode="cell-select"
              isCellSelectable={isEmptyCell}
              selectedCells={plowCoords}
              onCellClick={togglePlowCoord}
            />
          </>
        )}

        {spaceName === "buildRoomsOrStables" && (
          <>
            <div className="btn-row">
              <button
                type="button"
                className={`preset-btn ${buildMode === "room" ? "active" : ""}`}
                onClick={() => setBuildMode("room")}
              >
                部屋を増築 ({rooms.length})
              </button>
              <button
                type="button"
                className={`preset-btn ${buildMode === "stable" ? "active" : ""}`}
                onClick={() => setBuildMode("stable")}
              >
                厩を建設 ({stables.length})
              </button>
            </div>
            <FarmGrid
              farm={me.farm}
              mode="cell-select"
              isCellSelectable={buildMode === "room" ? isEmptyCell : isStableTarget}
              selectedCells={[...rooms, ...stables]}
              cellBadges={renderRoomStableBadges()}
              onCellClick={(c) => {
                if (buildMode === "room") setRooms((prev) => toggleCoordInList(prev, c));
                else setStables((prev) => toggleCoordInList(prev, c));
              }}
            />
            {renderBuildModControls(false)}
          </>
        )}

        {spaceName === "build1RoomOrTravelingPlayers" && (
          <>
            <div className="btn-row">
              <button
                type="button"
                className={`preset-btn ${tpMode === "food" ? "active" : ""}`}
                onClick={() => setTpMode("food")}
              >
                小劇場（飯+{space.accumulated}）
              </button>
              <button
                type="button"
                className={`preset-btn ${tpMode === "room" ? "active" : ""}`}
                onClick={() => setTpMode("room")}
              >
                部屋1増築
              </button>
            </div>
            {tpMode === "room" && (
              <>
                <FarmGrid
                  farm={me.farm}
                  mode="cell-select"
                  isCellSelectable={isEmptyCell}
                  selectedCells={tpRoom ? [tpRoom] : []}
                  onCellClick={(c) => setTpRoom(c)}
                />
                {renderBuildModControls(false)}
              </>
            )}
          </>
        )}

        {spaceName === "animalMarket5p" && (
          <div className="card-list">
            {(
              [
                ["sheep", "羊1 ＋ 食料1 を得る"],
                ["boar", "猪1 を得る"],
                ["cattle", "食料1を払って 牛1 を得る"],
              ] as [Animal, string][]
            ).map(([a, label]) => (
              <button
                key={a}
                type="button"
                className="conv-btn"
                style={
                  animalChoice === a
                    ? { borderColor: "var(--green)", background: "var(--green-soft)" }
                    : undefined
                }
                onClick={() => setAnimalChoice(a)}
              >
                <span>{label}</span>
                {animalChoice === a && <span className="badge pick">選択</span>}
              </button>
            ))}
          </div>
        )}

        {spaceName === "roundFences" && (
          <>
            <div className="small muted">
              辺をタップして柵を追加（選択中: <strong>{pendingFences.size}本</strong> / 残柵 {me.fencesInStock} / 木材 {me.supply.wood}）
            </div>
            <FarmGrid
              farm={me.farm}
              mode="fence-edit"
              pendingFences={pendingFences}
              onFenceToggle={toggleFence}
            />
          </>
        )}

        {spaceName === "roundSowAndBake" && (
          <>
            {hasSerf && (
              <label className="toggle-row">
                <span className="small">畑好き (#266): 小麦1→野菜1に交換（OFFなら+小麦1）</span>
                <input
                  id="serf-trade-to-veg"
                  name="serfTradeToVeg"
                  type="checkbox"
                  checked={serfTradeToVeg}
                  onChange={(e) => setSerfTradeToVeg(e.target.checked)}
                />
              </label>
            )}
            <div className="small muted">空の畑をタップして種まき（空 → 麦 → 菜）</div>
            <FarmGrid
              farm={me.farm}
              mode="cell-select"
              isCellSelectable={isEmptyField}
              cellBadges={renderSowBadges()}
              onCellClick={cycleSow}
            />
            {renderVirtualSowPicker()}
            {renderBakeControls()}
          </>
        )}

        {spaceName === "roundPlowAndSow" && (
          <>
            <div className="small muted">
              空地で耕作{hasMultiPlow ? "（複数可）" : "（任意1）"}、空の畑をタップで種まき切替
            </div>
            <FarmGrid
              farm={me.farm}
              mode="cell-select"
              isCellSelectable={(c) => isEmptyCell(c) || isEmptyField(c)}
              selectedCells={plowCoords}
              cellBadges={{
                ...Object.fromEntries(plowCoords.map((c) => [`${c.row},${c.col}`, "耕"])),
                ...renderSowBadges(),
              }}
              onCellClick={(c) => {
                if (isEmptyField(c)) cycleSow(c);
                else togglePlowCoord(c);
              }}
            />
            {renderVirtualSowPicker()}
          </>
        )}

        {spaceName === "occupationBasic" && renderOccPicker()}

        {spaceName === "occupationOrFamilyFromR5" && (
          <>
            <div className="btn-row">
              <button
                type="button"
                className={`preset-btn ${occOrFamMode === "occ" ? "active" : ""}`}
                onClick={() => setOccOrFamMode("occ")}
              >
                職業を出す
              </button>
              <button
                type="button"
                className={`preset-btn ${occOrFamMode === "fam" ? "active" : ""}`}
                disabled={round < 5}
                onClick={() => setOccOrFamMode("fam")}
              >
                家族成長 {round < 5 ? "(R5〜)" : ""}
              </button>
            </div>
            {occOrFamMode === "occ" ? (
              renderOccPicker()
            ) : (
              <>
                <label className="toggle-row">
                  <span className="small">続けて小さい進歩を1枚出す</span>
                  <input
                    id="fam-with-minor-startp"
                    name="famWithMinorStartP"
                    type="checkbox"
                    checked={famWithMinor}
                    onChange={(e) => setFamWithMinor(e.target.checked)}
                  />
                </label>
                {famWithMinor && renderMinorPicker(true)}
              </>
            )}
          </>
        )}

        {spaceName === "startingPlayerAndMinor" && (
          <>
            <div className="small muted">スタートプレイヤーを獲得（任意で小進歩1枚を選択可）</div>
            {renderMinorPicker(true)}
          </>
        )}

        {(spaceName === "roundFamilyGrowth" || spaceName === "roundFamilyNoRoom") && (
          <>
            <label className="toggle-row">
              <span className="small">続けて小さい進歩を1枚出す（任意）</span>
              <input
                id="fam-with-minor-growth"
                name="famWithMinorGrowth"
                type="checkbox"
                checked={famWithMinor}
                onChange={(e) => setFamWithMinor(e.target.checked)}
              />
            </label>
            {famWithMinor && renderMinorPicker(true)}
          </>
        )}

        {spaceName === "roundMajorOrMinor" && (
          <>
            <div className="btn-row">
              <button
                type="button"
                className={`preset-btn ${majorOrMinorMode === "major" ? "active" : ""}`}
                onClick={() => setMajorOrMinorMode("major")}
              >
                大進歩 ({availableMajors.length})
              </button>
              <button
                type="button"
                className={`preset-btn ${majorOrMinorMode === "minor" ? "active" : ""}`}
                onClick={() => setMajorOrMinorMode("minor")}
              >
                小進歩 ({privateHand.handMinors.length})
              </button>
            </div>
            {majorOrMinorMode === "major" ? renderMajorPicker() : renderMinorPicker(false)}
          </>
        )}

        {spaceName === "roundRenovation1" && (
          <>
            {renderBuildModControls(true)}
            <div className="chip-list">
              {(
                [
                  ["none", "改築のみ"],
                  ["major", "改築＋大進歩"],
                  ["minor", "改築＋小進歩"],
                ] as const
              ).map(([k, lbl]) => (
                <button
                  key={k}
                  type="button"
                  className={`chip ${renoMode === k ? "active" : ""}`}
                  onClick={() => setRenoMode(k)}
                >
                  {lbl}
                </button>
              ))}
            </div>
            {renoMode === "major" && renderMajorPicker()}
            {renoMode === "minor" && renderMinorPicker(false)}
          </>
        )}

        {spaceName === "roundRenovation2" && (
          <>
            {renderBuildModControls(true)}
            <div className="chip-list">
              <button
                type="button"
                className={`chip ${renoMode === "none" ? "active" : ""}`}
                onClick={() => setRenoMode("none")}
              >
                改築のみ
              </button>
              <button
                type="button"
                className={`chip ${renoMode === "fences" ? "active" : ""}`}
                onClick={() => setRenoMode("fences")}
              >
                改築＋柵 ({pendingFences.size}本)
              </button>
            </div>
            {renoMode === "fences" && (
              <FarmGrid
                farm={me.farm}
                mode="fence-edit"
                pendingFences={pendingFences}
                onFenceToggle={toggleFence}
              />
            )}
          </>
        )}

        <div className="btn-row" style={{ marginTop: 4 }}>
          <button type="button" className="btn btn-secondary" onClick={onClose}>
            キャンセル
          </button>
          <button
            type="button"
            className="btn btn-primary"
            disabled={!canConfirm}
            onClick={handleConfirm}
          >
            {submitting ? "送信中..." : "ワーカーを置く"}
          </button>
        </div>
      </div>
    </div>
  );
}
