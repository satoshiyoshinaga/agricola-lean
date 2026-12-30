import Agricola.Card
import Agricola.Cards.EMinors

namespace Agricola

/-- 代表職業カード＋Iデッキ代表小進歩（Step 3-1 検証用） -/
private def extraSampleCards : List CardSpec := [
  { id := 159, deck := .E, kind := .occupation
    nameJa := "家長", nameEn := "Head of the Family"
    minPlayers := 1 },
  { id := 181, deck := .E, kind := .occupation
    nameJa := "コック", nameEn := "Cook"
    minPlayers := 1 },
  { id := 202, deck := .E, kind := .occupation
    nameJa := "季節労働者", nameEn := "Seasonal Worker"
    minPlayers := 1 },
  { id := 249, deck := .I, kind := .occupation
    nameJa := "人形使い", nameEn := "Puppeteer"
    minPlayers := 3 },
  { id := 337, deck := .I, kind := .minorImprovement
    nameJa := "レンガ置き場", nameEn := "Clay Deposit"
    cost := .supply { food := 1 }
    createsActionSpace := true }
]

/-- 登録済み全カード仕様一覧（Eデッキ小進歩 Batch A 32枚 + 代表カード5枚 = 37枚） -/
def registeredCards : List CardSpec :=
  eMinorCards ++ extraSampleCards

/-- 後方互換用の代表カードプール（ID 重複なし） -/
def sampleCardPool : List CardSpec :=
  registeredCards

/-- サンプル職業カード ID 一覧 -/
def sampleOccupationIds : List CardId :=
  (registeredCards.filter (·.kind == .occupation)).map (·.id)

/-- サンプル小さい進歩カード ID 一覧 -/
def sampleMinorIds : List CardId :=
  (registeredCards.filter (·.kind == .minorImprovement)).map (·.id)

/-- `CardId` から `CardSpec` を検索する -/
def findCardSpec (id : CardId) : Option CardSpec :=
  registeredCards.find? (·.id == id)

end Agricola
