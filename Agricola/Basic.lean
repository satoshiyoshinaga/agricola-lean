import Lean.Data.Json

namespace Agricola

open Lean (ToJson FromJson)

instance {n : Nat} : ToJson (Fin n) where
  toJson i := Lean.toJson i.val

instance {n : Nat} : FromJson (Fin n) where
  fromJson? j := do
    let k : Nat ← Lean.fromJson? j
    if h : k < n then
      pure ⟨k, h⟩
    else
      throw s!"Fin {k} out of bounds for {n}"

/-- 建築資材・食料・作物 -/
inductive Resource where
  | wood
  | clay
  | reed
  | stone
  | food
  | grain
  | vegetable
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 家畜 -/
inductive Animal where
  | sheep
  | boar
  | cattle
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 家の材質（木 → レンガ → 石） -/
inductive HouseType where
  | wood
  | clay
  | stone
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 5人戦用のプレイヤーID（0..4 を型レベルで保証） -/
abbrev PlayerId := Fin 5

/-- ラウンド番号（1..14 を型レベルで保証: 0-indexed の Fin 14 に +1 して扱う） -/
abbrev RoundIdx := Fin 14

/-- 1〜14 の人間向けラウンド番号に変換 -/
def RoundIdx.toOneBased (r : RoundIdx) : Nat := r.val + 1

/-- 収穫が発生するラウンド（4, 7, 9, 11, 13, 14）かどうか -/
def RoundIdx.isHarvestRound (r : RoundIdx) : Bool :=
  match r.toOneBased with
  | 4 | 7 | 9 | 11 | 13 | 14 => true
  | _ => false

/-- プレイヤーの資源ストック -/
structure Supply where
  wood      : Nat := 0
  clay      : Nat := 0
  reed      : Nat := 0
  stone     : Nat := 0
  food      : Nat := 0
  grain     : Nat := 0
  vegetable : Nat := 0
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 家畜の保有数（将来的に牧場・家・厩ごとの配置と整合性を検証する） -/
structure Livestock where
  sheep  : Nat := 0
  boar   : Nat := 0
  cattle : Nat := 0
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 資源の加算ヘルパー -/
def Supply.add (s : Supply) (r : Resource) (n : Nat) : Supply :=
  match r with
  | .wood      => { s with wood := s.wood + n }
  | .clay      => { s with clay := s.clay + n }
  | .reed      => { s with reed := s.reed + n }
  | .stone     => { s with stone := s.stone + n }
  | .food      => { s with food := s.food + n }
  | .grain     => { s with grain := s.grain + n }
  | .vegetable => { s with vegetable := s.vegetable + n }

/-- 家畜の加算ヘルパー -/
def Livestock.add (l : Livestock) (a : Animal) (n : Nat) : Livestock :=
  match a with
  | .sheep  => { l with sheep := l.sheep + n }
  | .boar   => { l with boar := l.boar + n }
  | .cattle => { l with cattle := l.cattle + n }

end Agricola
