import Agricola.Card
import Agricola.Cards.EMinors
import Agricola.Cards.EOccupations
import Agricola.Cards.IMinors
import Agricola.Cards.IOccupations
import Agricola.Cards.KMinors
import Agricola.Cards.KOccupations

namespace Agricola

/-- 登録済み全カード仕様一覧 -/
def registeredCards : List CardSpec :=
  eMinorCards ++ eOccupationCards ++ iMinorCards ++ iOccupationCards ++ kMinorCards ++ kOccupationCards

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
