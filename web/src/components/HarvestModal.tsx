import {
  ANIMAL_JA,
  MAJOR_META,
  RESOURCE_JA,
  type CookItem,
  type FoodConversion,
  type MajorImprovementId,
  type PublicPlayerView,
} from "../types/agricola";

interface HarvestModalProps {
  me: PublicPlayerView;
  round: number;
  isMyTurn: boolean;
  activeName: string;
  submitting: boolean;
  onConvert: (conv: FoodConversion, count: number) => void;
  onWorkshop: (ws: MajorImprovementId) => void;
  onConfirm: () => void;
}

export function HarvestModal({
  me,
  round,
  isMyTurn,
  activeName,
  submitting,
  onConvert,
  onWorkshop,
  onConfirm,
}: HarvestModalProps) {
  const shortage = Math.max(0, me.requiredFood - me.supply.food);

  const cookMajors = me.majors.filter((m) => MAJOR_META[m].cookRates);
  const workshops = me.majors.filter((m) => MAJOR_META[m].workshopRes);

  return (
    <div className="modal-backdrop">
      <div className="modal-sheet">
        <div className="panel-title" style={{ marginBottom: 0 }}>
          <span>収穫フェーズ：食料供給（R{round}）</span>
          <span className="badge" style={{ background: isMyTurn ? "var(--danger)" : undefined, color: isMyTurn ? "#fff" : undefined }}>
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
          <div className="stat-box" style={shortage > 0 ? { background: "var(--danger-soft)", borderColor: "var(--danger)" } : undefined}>
            <div className="muted xsmall">不足（物乞い）</div>
            <strong className="mono" style={{ fontSize: "1.1rem", color: shortage > 0 ? "var(--danger)" : undefined }}>
              {shortage}
            </strong>
          </div>
        </div>

        <div className="section-label">食料変換（いつでも可）</div>
        <div className="card-list">
          <button
            type="button"
            className="conv-btn"
            disabled={submitting || me.supply.grain < 1}
            onClick={() => onConvert("rawGrain", 1)}
          >
            <span>小麦1 → 食料1</span>
            <span className="muted small mono">残 {me.supply.grain}</span>
          </button>
          <button
            type="button"
            className="conv-btn"
            disabled={submitting || me.supply.vegetable < 1}
            onClick={() => onConvert("rawVegetable", 1)}
          >
            <span>野菜1 → 食料1</span>
            <span className="muted small mono">残 {me.supply.vegetable}</span>
          </button>

          {cookMajors.map((imp) => {
            const rates = MAJOR_META[imp].cookRates!;
            const items: CookItem[] = ["vegetable", "sheep", "boar", "cattle"];
            return items.map((item) => {
              const rate = rates[item];
              if (!rate) return null;
              const stock =
                item === "vegetable" ? me.supply.vegetable : me.livestock[item];
              const label =
                item === "vegetable" ? "野菜" : ANIMAL_JA[item];
              return (
                <button
                  key={`${imp}-${item}`}
                  type="button"
                  className="conv-btn"
                  disabled={submitting || stock < 1}
                  onClick={() => onConvert({ cook: { imp, item } }, 1)}
                >
                  <span>
                    {MAJOR_META[imp].nameJa}: {label}1 → 食料{rate}
                  </span>
                  <span className="muted small mono">残 {stock}</span>
                </button>
              );
            });
          })}
        </div>

        {isMyTurn && workshops.length > 0 && (
          <>
            <div className="section-label">工房変換（各収穫1回まで）</div>
            <div className="card-list">
              {workshops.map((ws) => {
                const mm = MAJOR_META[ws];
                const res = mm.workshopRes!;
                const used = me.usedWorkshops.includes(ws);
                const have = me.supply[res];
                return (
                  <button
                    key={ws}
                    type="button"
                    className="conv-btn"
                    disabled={submitting || used || have < 1}
                    onClick={() => onWorkshop(ws)}
                  >
                    <span>
                      {mm.nameJa}: {RESOURCE_JA[res]}1 → 食料{mm.workshopFood}
                    </span>
                    <span className="muted small">
                      {used ? "使用済" : `残 ${have}`}
                    </span>
                  </button>
                );
              })}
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
