import type { CardCatalogEntry } from "../types/agricola";

interface CardItemProps {
  cardId: number;
  card?: CardCatalogEntry;
  kindClass: "occ" | "minor";
  selected?: boolean;
  interactive?: boolean;
  badgeLabel?: string;
  onClick?: () => void;
}

export function CardItem({
  cardId,
  card,
  kindClass,
  selected = false,
  interactive = false,
  badgeLabel,
  onClick,
}: CardItemProps) {
  if (!card) {
    return (
      <div className={`card-item ${kindClass} readonly`}>
        <strong>#{cardId}</strong>
      </div>
    );
  }

  const icons: string[] = [];
  if (card.hasBreadIcon) icons.push("パン");
  if (card.hasPanIcon) icons.push("鍋");
  if (card.isOven) icons.push("暖炉");
  if (card.passLeft) icons.push("左渡し");

  const metaParts: string[] = [];
  if (card.minPlayers > 1) metaParts.push(`${card.minPlayers}人〜`);
  if (card.prerequisite) metaParts.push(`前提: ${card.prerequisite}`);
  if (card.cost) metaParts.push(`コスト: ${card.cost}`);
  if (icons.length > 0) metaParts.push(icons.join(" / "));

  const inner = (
    <>
      <div className="card-top">
        <div className="card-title-group">
          <span className="card-name-ja">{card.nameJa}</span>
          <span className="card-name-en">
            #{card.id} {card.nameEn}
          </span>
        </div>
        <div className="card-badges">
          {badgeLabel && <span className="badge pick">{badgeLabel}</span>}
          <span className={`badge deck-${card.deck}`}>{card.deck}</span>
          {card.basePoints !== 0 && (
            <span className="badge vp">
              {card.basePoints > 0 ? "+" : ""}
              {card.basePoints}点
            </span>
          )}
        </div>
      </div>
      {metaParts.length > 0 && (
        <div className="card-meta">
          {metaParts.map((m, i) => (
            <span key={i}>{m}</span>
          ))}
        </div>
      )}
      {card.description && <div className="card-desc">{card.description}</div>}
    </>
  );

  if (interactive) {
    return (
      <button
        type="button"
        className={`card-item ${kindClass} ${selected ? "selected" : ""}`}
        onClick={onClick}
      >
        {inner}
      </button>
    );
  }

  return <div className={`card-item ${kindClass} readonly`}>{inner}</div>;
}
