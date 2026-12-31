import type { ReactNode } from "react";
import { HOUSE_JA, fenceKey, type Coord, type Farm } from "../types/agricola";

interface FarmGridProps {
  farm: Farm;
  mode?: "readonly" | "cell-select" | "fence-edit";
  compact?: boolean;
  selectedCells?: Coord[];
  cellBadges?: Record<string, string>;
  pendingFences?: Set<string>;
  onCellClick?: (coord: Coord) => void;
  onFenceToggle?: (key: string) => void;
  isCellSelectable?: (coord: Coord) => boolean;
}

export function FarmGrid({
  farm,
  mode = "readonly",
  compact = false,
  selectedCells = [],
  cellBadges = {},
  pendingFences = new Set(),
  onCellClick,
  onFenceToggle,
  isCellSelectable,
}: FarmGridProps) {
  const rows = 3;
  const cols = 5;
  const builtFences = new Set(farm.fences.map(fenceKey));
  const selectedKeys = new Set(selectedCells.map((c) => `${c.row},${c.col}`));

  const edgeThick = mode === "fence-edit" ? "11px" : compact ? "4px" : "6px";
  const rowHeight = compact ? "42px" : "58px";
  const gridStyle = {
    gridTemplateColumns: `${Array.from({ length: cols }, () => `${edgeThick} minmax(0,1fr)`).join(" ")} ${edgeThick}`,
    gridTemplateRows: `${Array.from({ length: rows }, () => `${edgeThick} ${rowHeight}`).join(" ")} ${edgeThick}`,
  };

  const nodes: ReactNode[] = [];

  for (let r = 0; r <= rows; r++) {
    for (let c = 0; c <= cols; c++) {
      nodes.push(<div key={`c-${r}-${c}`} />);
      if (c < cols) {
        const key = `h-${r}-${c}`;
        const built = builtFences.has(key);
        const pending = pendingFences.has(key);
        const editable = mode === "fence-edit" && !built;
        const cls = built
          ? "fence-edge built"
          : pending
          ? "fence-edge pending"
          : editable
          ? "fence-edge editable"
          : "fence-edge";
        nodes.push(
          <button
            key={key}
            type="button"
            className={cls}
            aria-label={`横柵 ${r},${c}`}
            disabled={!editable}
            onClick={() => editable && onFenceToggle?.(key)}
          />
        );
      }
    }

    if (r < rows) {
      for (let c = 0; c <= cols; c++) {
        const vkey = `v-${r}-${c}`;
        const built = builtFences.has(vkey);
        const pending = pendingFences.has(vkey);
        const editable = mode === "fence-edit" && !built;
        const vcls = built
          ? "fence-edge built"
          : pending
          ? "fence-edge pending"
          : editable
          ? "fence-edge editable"
          : "fence-edge";
        nodes.push(
          <button
            key={vkey}
            type="button"
            className={vcls}
            aria-label={`縦柵 ${r},${c}`}
            disabled={!editable}
            onClick={() => editable && onFenceToggle?.(vkey)}
          />
        );

        if (c < cols) {
          const cell = farm.cells[r * 5 + c] ?? { tile: "empty" as const, hasStable: false };
          const ck = `${r},${c}`;
          const coord: Coord = { row: r, col: c };
          const selectable =
            mode === "cell-select" && (isCellSelectable ? isCellSelectable(coord) : true);
          const isSelected = selectedKeys.has(ck);
          const badge = cellBadges[ck];

          let tileClass = "empty";
          let mainLabel = compact ? "" : "空";
          let subLabel = "";

          if (cell.tile === "room") {
            tileClass = `room house-${farm.houseType}`;
            mainLabel = "部屋";
            subLabel = HOUSE_JA[farm.houseType];
          } else if (cell.tile === "pasture") {
            tileClass = "pasture";
            mainLabel = "牧場";
          } else if (typeof cell.tile === "object" && "field" in cell.tile) {
            tileClass = "field";
            const crop = cell.tile.field.crop;
            if (crop) {
              mainLabel = crop[0] === "grain" ? "小麦" : "野菜";
              subLabel = `×${crop[1]}`;
            } else {
              mainLabel = "畑";
              subLabel = "空";
            }
          }

          if (cell.hasStable) {
            subLabel = subLabel ? `${subLabel}・厩` : "厩";
          }

          const cellClass = `farm-cell ${tileClass} ${selectable ? "selectable" : ""} ${
            isSelected ? "selected" : ""
          }`;

          nodes.push(
            selectable ? (
              <button
                key={`cell-${ck}`}
                type="button"
                className={cellClass}
                onClick={() => onCellClick?.(coord)}
              >
                {badge && <span className="farm-cell-badge">{badge}</span>}
                <span className="farm-cell-main">{mainLabel}</span>
                {subLabel && <span className="farm-cell-sub">{subLabel}</span>}
              </button>
            ) : (
              <div key={`cell-${ck}`} className={cellClass}>
                {badge && <span className="farm-cell-badge">{badge}</span>}
                <span className="farm-cell-main">{mainLabel}</span>
                {subLabel && <span className="farm-cell-sub">{subLabel}</span>}
              </div>
            )
          );
        }
      }
    }
  }

  return (
    <div className="farm-wrap">
      <div className="farm-grid" style={gridStyle}>
        {nodes}
      </div>
    </div>
  );
}
