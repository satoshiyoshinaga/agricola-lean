import Agricola.Basic

namespace Agricola

open Lean (ToJson FromJson)

/-- 旧版アグリコラ（2007年版）の大進歩 10 枚 -/
inductive MajorImprovementId where
  | fireplace2           -- かまど（レンガ2、1点）
  | fireplace3           -- かまど（レンガ3、1点）
  | cookingHearth4       -- 調理場（レンガ4 または かまど返却、1点）
  | cookingHearth5       -- 調理場（レンガ5 または かまど返却、1点）
  | clayOven             -- レンガ暖炉（レンガ3＋石1、2点、即時パン焼き、1小麦→5飯）
  | stoneOven            -- 石の暖炉（レンガ1＋石3、3点、即時パン焼き、最大2小麦→各4飯）
  | joinery              -- 家具製作所（木2＋石2、2点、収穫時 木1→2飯、木ボーナス）
  | pottery              -- 製陶所（レンガ2＋石2、2点、収穫時 レンガ1→2飯、レンガボーナス）
  | basketmakersWorkshop -- かご製作所（葦2＋石2、2点、収穫時 葦1→3飯、葦ボーナス）
  | well                 -- 井戸（木1＋石3、4点、次5ラウンド開始時に食料1）
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- かまど・調理場でいつでも食料変換できる対象 -/
inductive CookItem where
  | vegetable
  | sheep
  | boar
  | cattle
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 大進歩全10枚のリスト -/
def allMajorImprovements : List MajorImprovementId := [
  .fireplace2,
  .fireplace3,
  .cookingHearth4,
  .cookingHearth5,
  .clayOven,
  .stoneOven,
  .joinery,
  .pottery,
  .basketmakersWorkshop,
  .well
]

/-- かまどか判定（調理場への無料アップグレード元） -/
def MajorImprovementId.isFireplace : MajorImprovementId → Bool
  | .fireplace2 | .fireplace3 => true
  | _                         => false

/-- 調理場か判定 -/
def MajorImprovementId.isCookingHearth : MajorImprovementId → Bool
  | .cookingHearth4 | .cookingHearth5 => true
  | _                                 => false

/-- 購入時の即時パン焼き権利が付くか判定（暖炉系） -/
def MajorImprovementId.grantsImmediateBake : MajorImprovementId → Bool
  | .clayOven | .stoneOven => true
  | _                      => false

/-- 大進歩の建築コスト -/
def MajorImprovementId.cost : MajorImprovementId → Supply
  | .fireplace2           => { clay := 2 }
  | .fireplace3           => { clay := 3 }
  | .cookingHearth4       => { clay := 4 }
  | .cookingHearth5       => { clay := 5 }
  | .clayOven             => { clay := 3, stone := 1 }
  | .stoneOven            => { clay := 1, stone := 3 }
  | .joinery              => { wood := 2, stone := 2 }
  | .pottery              => { clay := 2, stone := 2 }
  | .basketmakersWorkshop => { reed := 2, stone := 2 }
  | .well                 => { wood := 1, stone := 3 }

/-- 大進歩の基本勝利点 -/
def MajorImprovementId.basePoints : MajorImprovementId → Int
  | .fireplace2           => 1
  | .fireplace3           => 1
  | .cookingHearth4       => 1
  | .cookingHearth5       => 1
  | .clayOven             => 2
  | .stoneOven            => 3
  | .joinery              => 2
  | .pottery              => 2
  | .basketmakersWorkshop => 2
  | .well                 => 4

/-- 工房系のゲーム終了時ボーナス点（残資源数に基づく、0〜3点） -/
def MajorImprovementId.bonusPoints (id : MajorImprovementId) (s : Supply) : Int :=
  match id with
  | .joinery =>
    if s.wood ≥ 7 then 3
    else if s.wood ≥ 5 then 2
    else if s.wood ≥ 3 then 1
    else 0
  | .pottery =>
    if s.clay ≥ 7 then 3
    else if s.clay ≥ 5 then 2
    else if s.clay ≥ 3 then 1
    else 0
  | .basketmakersWorkshop =>
    if s.reed ≥ 4 then 3
    else if s.reed = 3 then 2
    else if s.reed = 2 then 1
    else 0
  | _ => 0

/-- パン焼き仕様：`(1アクションあたりの最大小麦数, 1小麦あたりの獲得食料)` -/
def MajorImprovementId.bakeSpec : MajorImprovementId → Option (Option Nat × Nat)
  | .fireplace2 | .fireplace3         => some (none, 2)
  | .cookingHearth4 | .cookingHearth5 => some (none, 3)
  | .clayOven                         => some (some 1, 5)
  | .stoneOven                        => some (some 2, 4)
  | _                                 => none

/-- いつでも食料変換レート（かまど・調理場） -/
def MajorImprovementId.cookRate (id : MajorImprovementId) (item : CookItem) : Option Nat :=
  match id, item with
  | .fireplace2, .vegetable | .fireplace3, .vegetable => some 2
  | .fireplace2, .sheep     | .fireplace3, .sheep     => some 2
  | .fireplace2, .boar      | .fireplace3, .boar      => some 2
  | .fireplace2, .cattle    | .fireplace3, .cattle    => some 3
  | .cookingHearth4, .vegetable | .cookingHearth5, .vegetable => some 3
  | .cookingHearth4, .sheep     | .cookingHearth5, .sheep     => some 2
  | .cookingHearth4, .boar      | .cookingHearth5, .boar      => some 3
  | .cookingHearth4, .cattle    | .cookingHearth5, .cattle    => some 4
  | _, _ => none

/-- 収穫時の工房食料変換仕様：`(消費資源, 獲得食料)`（各収穫につき1回のみ） -/
def MajorImprovementId.harvestWorkshopSpec : MajorImprovementId → Option (Resource × Nat)
  | .joinery              => some (.wood, 2)
  | .pottery              => some (.clay, 2)
  | .basketmakersWorkshop => some (.reed, 3)
  | _                     => none

/-! ### Lean 4 による大進歩仕様の形式証明 -/

/-- 大進歩はちょうど10枚存在する -/
theorem allMajorImprovements_count : allMajorImprovements.length = 10 := by decide

/-- 大進歩の終了時ボーナス点は常に 0 以上 3 以下 -/
theorem bonusPoints_bounds (id : MajorImprovementId) (s : Supply) :
    0 ≤ id.bonusPoints s ∧ id.bonusPoints s ≤ 3 := by
  unfold MajorImprovementId.bonusPoints
  cases id <;> repeat (first | omega | split)

/-- 家具製作所のボーナス点は残木材数に対して単調非減少 -/
theorem joinery_bonus_mono {a b : Nat} (h : a ≤ b) :
    MajorImprovementId.joinery.bonusPoints { wood := a } ≤
    MajorImprovementId.joinery.bonusPoints { wood := b } := by
  unfold MajorImprovementId.bonusPoints
  dsimp only
  repeat (first | omega | split)

end Agricola
