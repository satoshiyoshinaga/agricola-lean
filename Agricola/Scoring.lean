import Agricola.Basic
import Agricola.Farm
import Agricola.Pasture

namespace Agricola

open Lean (ToJson FromJson)

/-- 得点計算に必要な集計値（最終盤面から抽出する） -/
structure ScoreSummary where
  fields        : Nat
  pastures      : Nat
  grain         : Nat
  vegetable     : Nat
  sheep         : Nat
  boar          : Nat
  cattle        : Nat
  unusedSpaces  : Nat
  fencedStables : Nat
  houseType     : HouseType
  rooms         : Nat
  familyMembers : Nat
  beggingCards  : Nat
  cardPoints    : Int := 0
  bonusPoints   : Int := 0
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

def scoreFields (n : Nat) : Int :=
  if n ≤ 1 then -1
  else if n = 2 then 1
  else if n = 3 then 2
  else if n = 4 then 3
  else 4

def scorePastures (n : Nat) : Int :=
  if n = 0 then -1
  else if n = 1 then 1
  else if n = 2 then 2
  else if n = 3 then 3
  else 4

def scoreGrainOrSheep (n : Nat) : Int :=
  if n = 0 then -1
  else if n ≤ 3 then 1
  else if n ≤ 5 then 2
  else if n ≤ 7 then 3
  else 4

def scoreVegetables (n : Nat) : Int :=
  if n = 0 then -1
  else if n = 1 then 1
  else if n = 2 then 2
  else if n = 3 then 3
  else 4

def scoreBoar (n : Nat) : Int :=
  if n = 0 then -1
  else if n ≤ 2 then 1
  else if n ≤ 4 then 2
  else if n ≤ 6 then 3
  else 4

def scoreCattle (n : Nat) : Int :=
  if n = 0 then -1
  else if n = 1 then 1
  else if n ≤ 3 then 2
  else if n ≤ 5 then 3
  else 4

def scoreRooms (ht : HouseType) (rooms : Nat) : Int :=
  match ht with
  | .wood  => 0
  | .clay  => (rooms : Int)
  | .stone => 2 * (rooms : Int)

/-- 旧版アグリコラの最終得点計算 -/
def totalScore (s : ScoreSummary) : Int :=
  scoreFields s.fields
  + scorePastures s.pastures
  + scoreGrainOrSheep s.grain
  + scoreVegetables s.vegetable
  + scoreGrainOrSheep s.sheep
  + scoreBoar s.boar
  + scoreCattle s.cattle
  - (s.unusedSpaces : Int)
  + (Nat.min s.fencedStables 4 : Int)
  + scoreRooms s.houseType s.rooms
  + 3 * (s.familyMembers : Int)
  - 3 * (s.beggingCards : Int)
  + s.cardPoints
  + s.bonusPoints

/-- 農場・資源・家畜・家族状況から得点集計用サマリーを自動生成する -/
def mkScoreSummary (farm : Farm) (supply : Supply) (livestock : Livestock)
    (familyMembers beggingCards : Nat)
    (cardPoints bonusPoints : Int := 0) : ScoreSummary := {
  fields        := farm.fieldCount
  pastures      := farm.pastureCount
  grain         := supply.grain
  vegetable     := supply.vegetable
  sheep         := livestock.sheep
  boar          := livestock.boar
  cattle        := livestock.cattle
  unusedSpaces  := farm.unusedCount
  fencedStables := farm.fencedStableCount
  houseType     := farm.houseType
  rooms         := farm.roomCount
  familyMembers := familyMembers
  beggingCards  := beggingCards
  cardPoints    := cardPoints
  bonusPoints   := bonusPoints
}

/-! ### Lean 4 による性質の形式証明サンプル -/

/-- 畑の得点は常に -1 以上 4 以下 -/
theorem scoreFields_bounds (n : Nat) : -1 ≤ scoreFields n ∧ scoreFields n ≤ 4 := by
  unfold scoreFields
  repeat (first | omega | split)

/-- 畑の得点は畑の数に対して単調非減少（増えて損することはない） -/
theorem scoreFields_mono {a b : Nat} (h : a ≤ b) : scoreFields a ≤ scoreFields b := by
  unfold scoreFields
  repeat (first | omega | split)

/-- 柵で囲まれた厩の得点は4を超えて加算されない -/
theorem fencedStables_capped (s : ScoreSummary) (h : s.fencedStables ≥ 4) :
    Nat.min s.fencedStables 4 = 4 := by
  simp only [Nat.min_def]
  split <;> omega

end Agricola
