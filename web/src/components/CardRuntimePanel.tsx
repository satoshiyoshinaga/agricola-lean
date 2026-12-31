import {
  ANIMAL_JA,
  COUNTER_LABEL_JA,
  RESOURCE_JA,
  type CardCatalogEntry,
  type PublicPlayerView,
} from "../types/agricola";

interface CardRuntimePanelProps {
  player: PublicPlayerView;
  cardsById: Map<number, CardCatalogEntry>;
  compact?: boolean;
}

export function CardRuntimePanel({ player, cardsById, compact = false }: CardRuntimePanelProps) {
  const activeStates = (player.cardStates ?? []).filter(
    (cs) =>
      cs.virtualFields.length > 0 ||
      cs.resourceStack.length > 0 ||
      cs.counters.some(([, v]) => v > 0) ||
      cs.usedOnce
  );

  // Group scheduled deliveries by round
  const scheduledByRound = new Map<number, string[]>();
  const pushSched = (r: number, label: string) => {
    const arr = scheduledByRound.get(r) ?? [];
    arr.push(label);
    scheduledByRound.set(r, arr);
  };
  for (const [r, amt] of player.scheduledFood ?? []) pushSched(r, `飯+${amt}`);
  for (const [r, res, amt] of player.scheduledResources ?? []) pushSched(r, `${RESOURCE_JA[res]}+${amt}`);
  for (const [r, anim, amt] of player.scheduledAnimals ?? []) pushSched(r, `${ANIMAL_JA[anim]}+${amt}`);

  const sortedRounds = Array.from(scheduledByRound.keys()).sort((a, b) => a - b);

  if (activeStates.length === 0 && sortedRounds.length === 0) {
    return null;
  }

  return (
    <div className={compact ? "space-y-1" : "panel"}>
      {!compact && <div className="panel-title">カードの場状態・予約資源</div>}
      <div className="card-list" style={{ gap: 6 }}>
        {activeStates.map((cs) => {
          const name = cardsById.get(cs.cardId)?.nameJa ?? `#${cs.cardId}`;
          const nonZeroCounters = cs.counters.filter(([, v]) => v > 0);
          return (
            <div
              key={cs.cardId}
              style={{
                background: "var(--bg)",
                border: "1px solid var(--border)",
                borderRadius: 10,
                padding: compact ? "5px 7px" : "7px 9px",
                fontSize: "0.75rem",
              }}
            >
              <div style={{ display: "flex", justifyContent: "space-between", gap: 6, marginBottom: 3 }}>
                <strong>
                  {name} <span className="muted xsmall">#{cs.cardId}</span>
                </strong>
                {cs.usedOnce && <span className="badge">使用済</span>}
              </div>

              {cs.virtualFields.length > 0 && (
                <div className="chip-list" style={{ marginTop: 3 }}>
                  {cs.virtualFields.map((vf, i) => (
                    <span
                      key={i}
                      className={`badge ${vf.remaining > 0 ? "vp" : ""}`}
                    >
                      畑{i + 1}: {RESOURCE_JA[vf.seed]} {vf.remaining > 0 ? `残${vf.remaining}` : `空(植→${vf.yieldAmount})`}
                    </span>
                  ))}
                </div>
              )}

              {cs.resourceStack.length > 0 && (
                <div className="xsmall muted" style={{ marginTop: 3 }}>
                  山積み（先頭から）:{" "}
                  <strong style={{ color: "var(--ink)" }}>
                    {cs.resourceStack.map((r) => RESOURCE_JA[r]).join(" → ")}
                  </strong>
                </div>
              )}

              {nonZeroCounters.length > 0 && (
                <div className="chip-list" style={{ marginTop: 3 }}>
                  {nonZeroCounters.map(([k, v]) => (
                    <span key={k} className="badge">
                      {COUNTER_LABEL_JA[k] ?? k}: {v}
                    </span>
                  ))}
                </div>
              )}
            </div>
          );
        })}

        {sortedRounds.length > 0 && (
          <div
            style={{
              background: "var(--green-soft)",
              border: "1px solid #9bb89c",
              borderRadius: 10,
              padding: compact ? "5px 7px" : "7px 9px",
              fontSize: "0.74rem",
            }}
          >
            <div style={{ fontWeight: 700, color: "var(--green-dark)", marginBottom: 3 }}>
              未来ラウンド予約
            </div>
            <div className="chip-list">
              {sortedRounds.map((r) => (
                <span key={r} className="badge vp">
                  R{r}: {(scheduledByRound.get(r) ?? []).join(" ")}
                </span>
              ))}
            </div>
          </div>
        )}
      </div>
    </div>
  );
}
