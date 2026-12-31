import {
  ANIMAL_JA,
  MAJOR_META,
  RESOURCE_JA,
  getSpaceMeta,
  type CardCatalogEntry,
  type ChoiceOption,
  type PendingPrompt,
} from "../types/agricola";

interface ChoiceSheetProps {
  prompt: PendingPrompt;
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
  if ("fishermanDouble" in opt) return `累積食料を2倍にする (+${opt.fishermanDouble.extraFood})`;
  if ("jugglerDouble" in opt) return `小劇場食料を2倍にする (+${opt.jugglerDouble.extraFood})`;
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
  return JSON.stringify(opt);
}

export function ChoiceSheet({ prompt, cardsById, submitting, onResolve }: ChoiceSheetProps) {
  const srcCard = cardsById.get(prompt.sourceCard);
  return (
    <div className="modal-backdrop">
      <div className="modal-sheet">
        <div className="panel-title" style={{ marginBottom: 0 }}>
          <span>割り込み選択</span>
          <span className="badge pick">
            {srcCard ? srcCard.nameJa : `#${prompt.sourceCard}`}
          </span>
        </div>
        <p className="small" style={{ margin: 0 }}>
          {prompt.description}
        </p>
        <div className="card-list" style={{ maxHeight: "55vh", overflowY: "auto" }}>
          {prompt.options.map((opt, idx) => (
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
        </div>
      </div>
    </div>
  );
}
