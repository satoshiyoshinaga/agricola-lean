import Agricola.Card

namespace Agricola

/-- Step 3-1 DSL 検証用の代表 9 カード（`data/eik_cards.json` 準拠） -/
def sampleCardPool : List CardSpec := [
  -- 1. No.11 畑 / Field（左隣渡し＋即座に最大1畑を耕す PendingChoice）
  { id := 11, deck := .E, kind := .minorImprovement
    nameJa := "畑", nameEn := "Field"
    cost := .supply { food := 1 }
    passLeft := true },
  -- 2. No.18 マメ畑 / Beanfield（カード上の仮想畑：野菜を植えて収穫可）
  { id := 18, deck := .E, kind := .minorImprovement
    nameJa := "マメ畑", nameEn := "Beanfield"
    prereq := .occupationsAtLeast 1
    cost := .supply { wood := 1 }
    basePoints := 1
    initialVirtualFields := [{ seed := .vegetable, yieldAmount := 2, remaining := 0 }] },
  -- 3. No.54 石切り場 / Quarry（日雇い労働者のパッシブトリガー：石材+3）
  { id := 54, deck := .E, kind := .minorImprovement
    nameJa := "石切り場", nameEn := "Quarry"
    prereq := .occupationsAtLeast 2
    cost := .supply { wood := 1 }
    basePoints := 2 },
  -- 4. No.58 家畜庭 / Animal Yard（カード上任意家畜2枠）
  { id := 58, deck := .E, kind := .minorImprovement
    nameJa := "家畜庭", nameEn := "Animal Yard"
    cost := .supply { wood := 2 }
    basePoints := 1 },
  -- 5. No.159 家長 / Head of the Family（増築・家族成長スペースへの相乗り占有）
  { id := 159, deck := .E, kind := .occupation
    nameJa := "家長", nameEn := "Head of the Family"
    minPlayers := 1 },
  -- 6. No.181 コック / Cook（食料供給軽減：2食料の家族は最大2人まで）
  { id := 181, deck := .E, kind := .occupation
    nameJa := "コック", nameEn := "Cook"
    minPlayers := 1 },
  -- 7. No.202 季節労働者 / Seasonal Worker（日雇いトリガー：R1-5小麦1 / R6+小麦1か野菜1選択）
  { id := 202, deck := .E, kind := .occupation
    nameJa := "季節労働者", nameEn := "Seasonal Worker"
    minPlayers := 1 },
  -- 8. No.249 人形使い / Puppeteer（他家ターン割り込み：小劇場利用時に食料1で職業1プレイ可）
  { id := 249, deck := .I, kind := .occupation
    nameJa := "人形使い", nameEn := "Puppeteer"
    minPlayers := 3 },
  -- 9. No.337 レンガ置き場 / Clay Deposit（カード上アクションスペース：他家は食料1支払い）
  { id := 337, deck := .I, kind := .minorImprovement
    nameJa := "レンガ置き場", nameEn := "Clay Deposit"
    cost := .supply { food := 1 }
    createsActionSpace := true }
]

/-- サンプル職業カード ID 一覧 -/
def sampleOccupationIds : List CardId :=
  (sampleCardPool.filter (·.kind == .occupation)).map (·.id)

/-- サンプル小さい進歩カード ID 一覧 -/
def sampleMinorIds : List CardId :=
  (sampleCardPool.filter (·.kind == .minorImprovement)).map (·.id)

/-- `CardId` から `CardSpec` を検索する（今後の E/I/K 全カードレジストリ入口） -/
def findCardSpec (id : CardId) : Option CardSpec :=
  sampleCardPool.find? (·.id == id)

end Agricola
