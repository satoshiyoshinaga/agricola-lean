import { useState } from "react";
import {
  MAJOR_META,
  getSpaceMeta,
  mkCostPayment,
  mkMajorPurchase,
  mkMinorPlay,
  keyToFence,
  type ActionSpaceId,
  type Animal,
  type CardCatalogEntry,
  type Coord,
  type CropKind,
  type MajorImprovementId,
  type PlacementOption,
  type PrivateHandView,
  type PublicPlayerView,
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
  const [plowCoord, setPlowCoord] = useState<Coord | null>(null);
  const [buildMode, setBuildMode] = useState<"room" | "stable">("room");
  const [rooms, setRooms] = useState<Coord[]>([]);
  const [stables, setStables] = useState<Coord[]>([]);
  const [tpMode, setTpMode] = useState<"food" | "room">("food");
  const [tpRoom, setTpRoom] = useState<Coord | null>(null);
  const [animalChoice, setAnimalChoice] = useState<Animal>("sheep");
  const [pendingFences, setPendingFences] = useState<Set<string>>(new Set());
  const [sowsMap, setSowsMap] = useState<Record<string, CropKind>>({});
  const [bakeCounts, setBakeCounts] = useState<Record<string, number>>({});
  const [selectedOcc, setSelectedOcc] = useState<number | null>(null);
  const [selectedMinor, setSelectedMinor] = useState<number | null>(null);
  const [occOrFamMode, setOccOrFamMode] = useState<"occ" | "fam">("occ");
  const [majorOrMinorMode, setMajorOrMinorMode] = useState<"major" | "minor">("major");
  const [selectedMajor, setSelectedMajor] = useState<MajorImprovementId | null>(null);
  const [upgradeFromFp, setUpgradeFromFp] = useState<MajorImprovementId | null>(null);
  const [renoMode, setRenoMode] = useState<"none" | "major" | "minor" | "fences">("none");
  const [famWithMinor, setFamWithMinor] = useState(false);

  const ownedBakeMajors = me.majors.filter((m) => MAJOR_META[m].bakeFood !== undefined);
  const ownedFireplaces = me.majors.filter((m) => MAJOR_META[m].isFireplace);

  function toggleCoordInList(list: Coord[], c: Coord): Coord[] {
    const exists = list.some((x) => x.row === c.row && x.col === c.col);
    return exists ? list.filter((x) => !(x.row === c.row && x.col === c.col)) : [...list, c];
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

  function renderMajorPicker() {
    return (
      <div className="major-grid">
        {availableMajors.map((mid) => {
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
                setUpgradeFromFp(canUpgrade && !isSel ? ownedFireplaces[0] : null);
              }}
            >
              <div>
                <strong>{mm.nameJa}</strong>{" "}
                <span className="badge vp">+{mm.vp}点</span>
              </div>
              <div className="muted xsmall">{mm.costLabel}</div>
            </button>
          );
        })}
      </div>
    );
  }

  function renderMinorPicker() {
    if (privateHand.handMinors.length === 0) {
      return <div className="empty-state">手札に小さい進歩がありません</div>;
    }
    return (
      <div className="card-list">
        {privateHand.handMinors.map((cid) => (
          <CardItem
            key={cid}
            cardId={cid}
            card={cardsById.get(cid)}
            kindClass="minor"
            selected={selectedMinor === cid}
            interactive
            onClick={() => setSelectedMinor(selectedMinor === cid ? null : cid)}
          />
        ))}
      </div>
    );
  }

  function renderOccPicker() {
    if (privateHand.handOccupations.length === 0) {
      return <div className="empty-state">手札に職業がありません</div>;
    }
    return (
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
    );
  }

  function renderSowBadges(): Record<string, string> {
    const b: Record<string, string> = {};
    for (const [k, crop] of Object.entries(sowsMap)) {
      b[k] = crop === "grain" ? "麦" : "菜";
    }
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
        if (plowCoord) onSubmit(space.id, { plowField: { coord: plowCoord, extraCoords: [] } });
        return;
      case "buildRoomsOrStables":
        onSubmit(space.id, {
          buildRoomsAndStables: { rooms, stables, clayForReed: 0, useClaySupports: false },
        });
        return;
      case "build1RoomOrTravelingPlayers":
        if (tpMode === "food") onSubmit(space.id, "none");
        else if (tpRoom)
          onSubmit(space.id, {
            build1RoomOrFood: { room: tpRoom, clayForReed: 0, useClaySupports: false },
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
            sowCards: [],
            cardBakes: [],
            serfTradeToVeg: false,
          },
        });
        return;
      case "roundPlowAndSow":
        onSubmit(space.id, {
          plowAndSow: {
            plow: plowCoord,
            sows: buildSowEntries(),
            sowCards: [],
            extraPlows: [],
          },
        });
        return;
      case "occupationBasic":
        if (selectedOcc !== null)
          onSubmit(space.id, { playOccupation: { cardId: selectedOcc, payment: mkCostPayment() } });
        return;
      case "occupationOrFamilyFromR5":
        if (occOrFamMode === "occ" && selectedOcc !== null) {
          onSubmit(space.id, { playOccupation: { cardId: selectedOcc, payment: mkCostPayment() } });
        } else if (occOrFamMode === "fam") {
          onSubmit(
            space.id,
            famWithMinor && selectedMinor !== null
              ? { familyAndMinor: { minor: mkMinorPlay(selectedMinor), majorAsMinor: null } }
              : "familyGrowth"
          );
        }
        return;
      case "startingPlayerAndMinor":
        onSubmit(space.id, {
          startingPlayer: {
            minor: selectedMinor !== null ? mkMinorPlay(selectedMinor) : null,
            majorAsMinor: null,
          },
        });
        return;
      case "roundFamilyGrowth":
      case "roundFamilyNoRoom":
        onSubmit(
          space.id,
          famWithMinor && selectedMinor !== null
            ? { familyAndMinor: { minor: mkMinorPlay(selectedMinor), majorAsMinor: null } }
            : "familyGrowth"
        );
        return;
      case "roundMajorOrMinor":
        if (majorOrMinorMode === "major" && selectedMajor) {
          onSubmit(space.id, {
            buyMajor: { purchase: mkMajorPurchase(selectedMajor, { upgradeFrom: upgradeFromFp }) },
          });
        } else if (majorOrMinorMode === "minor" && selectedMinor !== null) {
          onSubmit(space.id, { playMinor: { play: mkMinorPlay(selectedMinor) } });
        }
        return;
      case "roundRenovation1":
        if (renoMode === "major" && selectedMajor) {
          onSubmit(space.id, {
            renovateAndMajor: {
              purchase: mkMajorPurchase(selectedMajor, { upgradeFrom: upgradeFromFp }),
              clayForReed: 0,
              skipToStone: false,
            },
          });
        } else if (renoMode === "minor" && selectedMinor !== null) {
          onSubmit(space.id, {
            renovateAndMinor: {
              play: mkMinorPlay(selectedMinor),
              clayForReed: 0,
              skipToStone: false,
            },
          });
        } else {
          onSubmit(space.id, "none");
        }
        return;
      case "roundRenovation2":
        if (renoMode === "fences" && pendingFences.size > 0) {
          onSubmit(space.id, {
            renovateAndFences: {
              fences: Array.from(pendingFences).map(keyToFence),
              clayForReed: 0,
              skipToStone: false,
            },
          });
        } else {
          onSubmit(space.id, "none");
        }
        return;
      default:
        onSubmit(space.id, "none");
    }
  }

  let canConfirm = !submitting;
  if (spaceName === "plow1Field") canConfirm = canConfirm && plowCoord !== null;
  if (spaceName === "buildRoomsOrStables") canConfirm = canConfirm && (rooms.length > 0 || stables.length > 0);
  if (spaceName === "build1RoomOrTravelingPlayers" && tpMode === "room") canConfirm = canConfirm && tpRoom !== null;
  if (spaceName === "roundFences") canConfirm = canConfirm && pendingFences.size > 0;
  if (spaceName === "roundSowAndBake") {
    canConfirm = canConfirm && (Object.keys(sowsMap).length > 0 || buildBakeEntries().length > 0);
  }
  if (spaceName === "roundPlowAndSow") {
    canConfirm = canConfirm && (plowCoord !== null || Object.keys(sowsMap).length > 0);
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
            <div className="small muted">耕す空地を1マス選択（既存畑に隣接）</div>
            <FarmGrid
              farm={me.farm}
              mode="cell-select"
              isCellSelectable={isEmptyCell}
              selectedCells={plowCoord ? [plowCoord] : []}
              onCellClick={(c) => setPlowCoord(c)}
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
              <FarmGrid
                farm={me.farm}
                mode="cell-select"
                isCellSelectable={isEmptyCell}
                selectedCells={tpRoom ? [tpRoom] : []}
                onCellClick={(c) => setTpRoom(c)}
              />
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
                className={`conv-btn ${animalChoice === a ? "active" : ""}`}
                style={animalChoice === a ? { borderColor: "var(--green)", background: "var(--green-soft)" } : undefined}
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
            <div className="small muted">空の畑をタップして種まき（空 → 麦 → 菜）</div>
            <FarmGrid
              farm={me.farm}
              mode="cell-select"
              isCellSelectable={isEmptyField}
              cellBadges={renderSowBadges()}
              onCellClick={cycleSow}
            />
            <div className="section-label" style={{ marginTop: 4 }}>パン焼き（所持小麦: {me.supply.grain}）</div>
            {ownedBakeMajors.length === 0 ? (
              <div className="muted xsmall">パン焼き設備を所有していません</div>
            ) : (
              ownedBakeMajors.map((m) => {
                const mm = MAJOR_META[m];
                const cnt = bakeCounts[m] ?? 0;
                return (
                  <div className="field-row" key={m} style={{ justifyContent: "space-between" }}>
                    <span className="small">
                      <strong>{mm.nameJa}</strong>（1麦→飯{mm.bakeFood}
                      {mm.bakeMax ? `, 上限${mm.bakeMax}` : ""}）
                    </span>
                    <input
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
              })
            )}
          </>
        )}

        {spaceName === "roundPlowAndSow" && (
          <>
            <div className="small muted">空地1マスで耕作（任意）、空の畑をタップで種まき切替</div>
            <FarmGrid
              farm={me.farm}
              mode="cell-select"
              isCellSelectable={(c) => isEmptyCell(c) || isEmptyField(c)}
              selectedCells={plowCoord ? [plowCoord] : []}
              cellBadges={{
                ...(plowCoord ? { [`${plowCoord.row},${plowCoord.col}`]: "耕" } : {}),
                ...renderSowBadges(),
              }}
              onCellClick={(c) => {
                if (isEmptyField(c)) cycleSow(c);
                else setPlowCoord((prev) => (prev && prev.row === c.row && prev.col === c.col ? null : c));
              }}
            />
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
                    type="checkbox"
                    checked={famWithMinor}
                    onChange={(e) => setFamWithMinor(e.target.checked)}
                  />
                </label>
                {famWithMinor && renderMinorPicker()}
              </>
            )}
          </>
        )}

        {spaceName === "startingPlayerAndMinor" && (
          <>
            <div className="small muted">スタートプレイヤーを獲得（任意で小進歩1枚を選択可）</div>
            {renderMinorPicker()}
          </>
        )}

        {(spaceName === "roundFamilyGrowth" || spaceName === "roundFamilyNoRoom") && (
          <>
            <label className="toggle-row">
              <span className="small">続けて小さい進歩を1枚出す（任意）</span>
              <input
                type="checkbox"
                checked={famWithMinor}
                onChange={(e) => setFamWithMinor(e.target.checked)}
              />
            </label>
            {famWithMinor && renderMinorPicker()}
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
            {majorOrMinorMode === "major" ? (
              <>
                {renderMajorPicker()}
                {selectedMajor && MAJOR_META[selectedMajor].isHearth && ownedFireplaces.length > 0 && (
                  <label className="toggle-row">
                    <span className="small">かまど（{MAJOR_META[ownedFireplaces[0]].nameJa}）を返却して無料アップグレード</span>
                    <input
                      type="checkbox"
                      checked={upgradeFromFp !== null}
                      onChange={(e) => setUpgradeFromFp(e.target.checked ? ownedFireplaces[0] : null)}
                    />
                  </label>
                )}
              </>
            ) : (
              renderMinorPicker()
            )}
          </>
        )}

        {spaceName === "roundRenovation1" && (
          <>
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
            {renoMode === "minor" && renderMinorPicker()}
          </>
        )}

        {spaceName === "roundRenovation2" && (
          <>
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
