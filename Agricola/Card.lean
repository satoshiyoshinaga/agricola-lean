import Agricola.Basic
import Agricola.Farm
import Agricola.MajorImprovement

namespace Agricola

open Lean (ToJson FromJson)

/-- 旧版カードID（`data/eik_cards.json` の `printedId` 数値） -/
abbrev CardId := Nat

/-- 旧版基本セットのデッキ種別 -/
inductive DeckId where
  | E
  | I
  | K
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- カード種別（職業 / 小さい進歩） -/
inductive CardKind where
  | occupation
  | minorImprovement
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 大きい進歩・職業・小さい進歩の設備を統一的に参照する型 -/
inductive EquipmentRef where
  | major (id : MajorImprovementId)
  | card  (id : CardId)
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- カードの前提条件 DSL（全308枚の前提条件を網羅） -/
inductive CardPrereq where
  | none
  | occupationsAtLeast (n : Nat)
  | noOccupations
  | improvementsAtLeast (n : Nat)
  | sheepAtLeast (n : Nat)
  | cattleAtLeast (n : Nat)
  | totalLivestockAtLeast (n : Nat)
  | grainFieldsAtLeast (n : Nat)
  | vegFieldsAtLeast (n : Nat)
  | plantedFieldsAtLeast (n : Nat)
  | ownsBakingOven
  | houseTypeIs (ht : HouseType)
  | otherPlayerOccupationsUnder (n : Nat)
  | maxRound (r : Nat)
  | all (conds : List CardPrereq)
  deriving Repr, BEq, Inhabited

/-- カードのコスト DSL（選択コスト・設備返却・進歩破棄・複合コスト対応） -/
inductive CardCost where
  | free
  | supply (s : Supply)
  | livestock (anim : Animal) (count : Nat)
  | returnFireplace
  | returnCookingHearth
  | returnOven
  | returnMajor (id : MajorImprovementId)
  | sacrificeImprovements (count : Nat)
  | either (a b : CardCost)
  | both (a b : CardCost)
  deriving Repr, BEq, Inhabited

/-- 複合・選択コスト支払い時のプレイヤー指定 -/
structure CostPayment where
  /-- `either` 分岐で選ぶ経路（`false` = 左、`true` = 右） -/
  branchChoices : List Bool := []
  /-- 返却するかまど／調理場／暖炉の指定 -/
  returnedMajor : Option MajorImprovementId := none
  /-- 破棄する進歩（聖マリア像など）の指定 -/
  sacrificed    : List EquipmentRef := []
  /-- 任意資材1つ割引時の指定資材（パン焼き桶 No.15 等） -/
  discountRes   : Option Resource := none
  /-- ぶらつき学生 (No.275) によるランダム職業プレイ指定 -/
  usePerpetualStudent : Bool := false
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- カード上の仮想畑スロット（マメ畑・レタス畑・カブ畑・雑木林・林務官・平地など） -/
structure VirtualFieldSlot where
  seed        : Resource
  yieldAmount : Nat
  remaining   : Nat := 0
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 場に出たカードの動的ランタイム状態 -/
structure CardRuntimeState where
  cardId        : CardId
  resourceStack : List Resource := []
  counters      : List (String × Nat) := []
  virtualFields : List VirtualFieldSlot := []
  usedOnce      : Bool := false
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- カード静的仕様（純粋データ宣言。効果ロジックは `cardId` 単位のフックで実行） -/
structure CardSpec where
  id                   : CardId
  deck                 : DeckId
  kind                 : CardKind
  nameJa               : String
  nameEn               : String
  minPlayers           : Nat := 1
  prereq               : CardPrereq := .none
  cost                 : CardCost := .free
  basePoints           : Int := 0
  passLeft             : Bool := false
  hasBreadIcon         : Bool := false
  hasPanIcon           : Bool := false
  isOven               : Bool := false
  bakeSpec             : Option (Option Nat × Nat) := none
  cookRates            : List (CookItem × Nat) := []
  harvestWorkshop      : Option (Resource × Nat) := none
  createsActionSpace   : Bool := false
  initialVirtualFields : List VirtualFieldSlot := []
  initialResourceStack : List Resource := []
  initialCounters      : List (String × Nat) := []
  deriving Repr, BEq, Inhabited

end Agricola
