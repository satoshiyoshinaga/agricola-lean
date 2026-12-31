import Agricola.Basic
import Agricola.Farm

namespace Agricola

open Lean (ToJson FromJson)

/-- リスト内に重複要素があるか判定する（完全停止） -/
def hasDuplicates {α : Type} [BEq α] : List α → Bool
  | []      => false
  | x :: xs => xs.contains x || hasDuplicates xs

/-- セルを囲む上下左右4本の境界辺と、その向こう側の隣接先（`none` は農場外） -/
def cellBorders (c : Coord) : List (FenceEdge × Option Coord) :=
  let up : FenceEdge × Option Coord :=
    (.horiz ⟨c.row.val, by omega⟩ c.col,
     if h : c.row.val > 0 then some ⟨⟨c.row.val - 1, by omega⟩, c.col⟩ else none)
  let down : FenceEdge × Option Coord :=
    (.horiz ⟨c.row.val + 1, by omega⟩ c.col,
     if h : c.row.val + 1 < 3 then some ⟨⟨c.row.val + 1, h⟩, c.col⟩ else none)
  let left : FenceEdge × Option Coord :=
    (.vert c.row ⟨c.col.val, by omega⟩,
     if h : c.col.val > 0 then some ⟨c.row, ⟨c.col.val - 1, by omega⟩⟩ else none)
  let right : FenceEdge × Option Coord :=
    (.vert c.row ⟨c.col.val + 1, by omega⟩,
     if h : c.col.val + 1 < 5 then some ⟨c.row, ⟨c.col.val + 1, h⟩⟩ else none)
  [up, down, left, right]

/-- 1本の境界辺が隔てる両側の領域（`none` は農場外） -/
def edgeSides (e : FenceEdge) : Option Coord × Option Coord :=
  match e with
  | .horiz r col =>
    (if h : r.val > 0 then some ⟨⟨r.val - 1, by omega⟩, col⟩ else none,
     if h : r.val < 3 then some ⟨⟨r.val, h⟩, col⟩ else none)
  | .vert row c =>
    (if h : c.val > 0 then some ⟨row, ⟨c.val - 1, by omega⟩⟩ else none,
     if h : c.val < 5 then some ⟨row, ⟨c.val, h⟩⟩ else none)

/-- 農場外（`none`）から柵を越えずに到達できる全マス（15回不動点反復・完全停止） -/
def outsideReachable (fences : List FenceEdge) : List (Option Coord) :=
  (List.range 15).foldl
    (fun acc _ =>
      allCoords.foldl
        (fun acc' c =>
          if acc'.contains (some c) then
            acc'
          else
            let canReach := (cellBorders c).any fun (edge, nb) =>
              !fences.contains edge && acc'.contains nb
            if canReach then some c :: acc' else acc')
        acc)
    [none]

/-- 開始セル `start` から柵を越えずに到達できるセル集合（閉領域の連結成分） -/
def floodEnclosed (fences : List FenceEdge) (start : Coord) : List Coord :=
  (List.range 15).foldl
    (fun acc _ =>
      acc.foldl
        (fun acc' c =>
          (cellBorders c).foldl
            (fun acc'' (edge, nb) =>
              match nb with
              | none => acc''
              | some nc =>
                if !fences.contains edge && !acc''.contains nc then
                  nc :: acc''
                else
                  acc'')
            acc')
        acc)
    [start]

/-- 柵によって農場外から完全に切り離された閉領域（牧場）の一覧を抽出する -/
def enclosedComponents (fences : List FenceEdge) : List (List Coord) :=
  if fences.isEmpty then [] else
  let outside := outsideReachable fences
  let (_, comps) := allCoords.foldl
    (fun (visited, acc) c =>
      if outside.contains (some c) || visited.contains c then
        (visited, acc)
      else
        let comp := floodEnclosed fences c
        (visited ++ comp, acc ++ [comp]))
    ([], [])
  comps

private def regionOf (comps : List (List Coord)) (v : Option Coord) : Option Nat :=
  match v with
  | none => none
  | some c =>
    let rec go (idx : Nat) : List (List Coord) → Option Nat
      | [] => none
      | comp :: rest => if comp.contains c then some idx else go (idx + 1) rest
    go 0 comps

/-- 柵レイアウトの幾何学検証
1. 柵が非空なら最低1つの閉領域（牧場）が必要
2. 牧場内に部屋・畑を含めてはならない
3. 浮き柵・未閉鎖柵（両側が農場外）および牧場内の突き出し柵（両側が同一牧場）を禁止
4. 複数の牧場がある場合は全体として4近傍で連結していなければならない -/
def validateFenceLayout (f : Farm) (fences : List FenceEdge) : Except String (List (List Coord)) := do
  if fences.isEmpty then
    return []
  let comps := enclosedComponents fences
  if comps.isEmpty then
    throw "fences must enclose at least one pasture"
  -- 条件A：部屋・畑の除外
  for comp in comps do
    for c in comp do
      match (f.getCell c).tile with
      | .room    => throw "pasture cannot contain rooms or fields"
      | .field _ => throw "pasture cannot contain rooms or fields"
      | _        => pure ()
  -- 条件B：浮き柵・突き出し柵の禁止
  for e in fences do
    let (s1, s2) := edgeSides e
    let r1 := regionOf comps s1
    let r2 := regionOf comps s2
    if r1 == none && r2 == none then
      throw "dangling or unclosed fence is not allowed"
    if r1 == r2 then
      throw "internal dead-end fence inside a single pasture is not allowed"
  -- 条件R3：複数牧場の4近傍連結性
  let allPastureCells := comps.foldl (· ++ ·) []
  match allPastureCells with
  | [] => throw "fences must enclose at least one pasture"
  | first :: _ =>
    let reached := (List.range 15).foldl
      (fun acc _ =>
        acc.foldl
          (fun acc' c =>
            c.neighbors.foldl
              (fun acc'' nb =>
                if allPastureCells.contains nb && !acc''.contains nb then
                  nb :: acc''
                else
                  acc'')
              acc')
          acc)
      [first]
    if reached.length != allPastureCells.length then
      throw "all pastures must be orthogonally connected"
  return comps

/-- 牧場の収容キャパシティ（マス数 × 2 × 2^厩数） -/
def pastureCapacity (cellCount stableCount : Nat) : Nat :=
  2 * cellCount * (2 ^ stableCount)

/-- 1つの牧場の幾何・収容情報 -/
structure PastureInfo where
  cells    : List Coord
  stables  : Nat
  capacity : Nat
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 農場上の全牧場情報を取得する -/
def Farm.pastures (f : Farm) : List PastureInfo :=
  (enclosedComponents f.fences.toList).map fun comp =>
    let stables := (comp.filter (fun c => (f.getCell c).hasStable)).length
    { cells := comp, stables := stables, capacity := pastureCapacity comp.length stables }

/-- 牧場数 -/
def Farm.pastureCount (f : Farm) : Nat :=
  f.pastures.length

/-- 柵で囲まれた厩の数（最大4点ぶん得点対象） -/
def Farm.fencedStableCount (f : Farm) : Nat :=
  f.cells.foldl (fun acc c =>
    if c.tile == .pasture && c.hasStable then acc + 1 else acc) 0

/-- 柵外の厩の数（1棟につき任意の家畜1頭を収容可） -/
def Farm.unfencedStableCount (f : Farm) : Nat :=
  f.cells.foldl (fun acc c =>
    if c.tile != .pasture && c.hasStable then acc + 1 else acc) 0

/-- 検証済み閉領域のセルをすべて `.pasture` タイルへ同期する（`hasStable` は維持） -/
def syncPastureTiles (f : Farm) (comps : List (List Coord)) : Farm :=
  let pastureCoords := comps.foldl (· ++ ·) []
  pastureCoords.foldl
    (fun acc c =>
      let cell := acc.getCell c
      acc.setCell c { cell with tile := .pasture })
    f

/-- 家畜の牧場／単体枠（ペット・柵なし厩）割り当て結果 -/
structure AnimalAllocation where
  pastureAssignments    : List (Animal × Nat)
  overflowToSingleSlots : Livestock
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- カード効果による家畜収容ルール補正（角笛・小農夫・家畜庭・動物園・調教師・水飲み場など） -/
structure CapacityModifiers where
  housePetSlots       : Nat := 1
  extraAnySlots       : Nat := 0
  extraTypedSlots     : Livestock := {}
  shepherdPipeActive  : Bool := false -- 角笛(No.29): 羊牧場+2頭、柵なし厩で羊2頭可
  smallholderActive   : Bool := false -- 小農夫(No.286): 容量2の牧場が容量3になる
  drinkingTroughCount : Nat := 0      -- 水飲み場(No.59): 各牧場の収容頭数+2
  stablemasterActive  : Bool := false -- 厩作り(No.208): 柵なし厩1棟を同種3頭枠に拡張
  animalKeeperActive  : Bool := false -- 家畜守(No.216): 牧場内で異種家畜の混在収容可
  unlimitedBoar       : Bool := false -- 森の牧場(No.145): 猪を無制限に収容可
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 各牧場に3種類の家畜を割り当てる全パターンを生成する -/
def allColorings : Nat → List (List Animal)
  | 0     => [[]]
  | n + 1 =>
    let rest := allColorings n
    rest.foldl (fun acc cols =>
      (.sheep :: cols) :: (.boar :: cols) :: (.cattle :: cols) :: acc) []

/-- カード補正を考慮して、指定の家畜数を収容できる割り当てを1つ探索する -/
def findAllocationWithMods (mods : CapacityModifiers) (f : Farm) (l : Livestock) :
    Option AnimalAllocation :=
  let ps := f.pastures
  let unfenced := f.unfencedStableCount
  let hasSM := mods.stablemasterActive && unfenced ≥ 1
  let remUnfenced := if hasSM then unfenced - 1 else unfenced
  let singleSlots := mods.housePetSlots + mods.extraAnySlots + remUnfenced
  let smCandidates : List (Option Animal) :=
    if hasSM then [some .sheep, some .boar, some .cattle] else [none]
  let applySM (sm : Option Animal) (capS capB capC : Nat) : Nat × Nat × Nat :=
    match sm with
    | some .sheep  => (capS + 3, capB, capC)
    | some .boar   => (capS, capB + 3, capC)
    | some .cattle => (capS, capB, capC + 3)
    | none         => (capS, capB, capC)
  if mods.animalKeeperActive then
    -- 家畜守 (No.216): 全牧場容量を混在プールとして扱い、羊・猪・牛を自由に割り当て可
    let totalPastureCap := ps.foldl (fun acc pi =>
      let bc := (if mods.smallholderActive && pi.capacity == 2 then 3 else pi.capacity) + 2 * mods.drinkingTroughCount
      acc + bc) 0
    let pipePastureBonus := if mods.shepherdPipeActive then 2 * ps.length else 0
    smCandidates.findSome? fun sm =>
      let (ts, tb, tc) := applySM sm mods.extraTypedSlots.sheep mods.extraTypedSlots.boar mods.extraTypedSlots.cattle
      let rS0 := l.sheep - ts
      let rS1 := rS0 - pipePastureBonus
      let pipeStable := if mods.shepherdPipeActive then Nat.min rS1 remUnfenced else 0
      let rS2 := rS1 - pipeStable
      let rB := if mods.unlimitedBoar then 0 else l.boar - tb
      let rC := l.cattle - tc
      let totalRem := rS2 + rB + rC
      let overflow := totalRem - totalPastureCap
      if overflow ≤ singleSlots then
        some {
          pastureAssignments := ps.map (fun pi => (.sheep, pi.capacity))
          overflowToSingleSlots := { sheep := Nat.min rS2 overflow }
        }
      else
        none
  else
    (allColorings ps.length).findSome? fun cols =>
      let pairs := List.zip cols (ps.map (·.capacity))
      let (capS0, capB0, capC0) := pairs.foldl
        (fun (s, b, c) (a, rawCap) =>
          let baseCap := (if mods.smallholderActive && rawCap == 2 then 3 else rawCap) + 2 * mods.drinkingTroughCount
          match a with
          | .sheep  => (s + baseCap + (if mods.shepherdPipeActive then 2 else 0), b, c)
          | .boar   => (s, b + baseCap, c)
          | .cattle => (s, b, c + baseCap))
        (mods.extraTypedSlots.sheep, mods.extraTypedSlots.boar, mods.extraTypedSlots.cattle)
      smCandidates.findSome? fun sm =>
        let (capS, capB, capC) := applySM sm capS0 capB0 capC0
        let remS0 := l.sheep - capS
        -- 角笛所持時は残りの通常柵なし厩1つごとに追加で羊1頭（計2頭）を収容できる
        let pipeBonus := if mods.shepherdPipeActive then Nat.min remS0 remUnfenced else 0
        let remS := remS0 - pipeBonus
        let remB := if mods.unlimitedBoar then 0 else l.boar - capB
        let remC := l.cattle - capC
        if remS + remB + remC ≤ singleSlots then
          some {
            pastureAssignments := pairs
            overflowToSingleSlots := { sheep := remS, boar := remB, cattle := remC }
          }
        else
          none

/-- カード補正を考慮して収容可否を判定する -/
def canAccommodateWithMods (mods : CapacityModifiers) (f : Farm) (l : Livestock) : Bool :=
  (findAllocationWithMods mods f l).isSome

/-- カード補正を考慮して、獲得した家畜のうち収容可能な最大頭数だけを加えた `Livestock` を返す -/
def accommodateUpToWithMods (mods : CapacityModifiers) (f : Farm)
    (current : Livestock) (anim : Animal) (gained : Nat) : Livestock :=
  let rec go : Nat → Livestock
    | 0     => current
    | k + 1 =>
      let candidate := current.add anim (k + 1)
      if canAccommodateWithMods mods f candidate then candidate else go k
  go gained

/-- 現在の農場で指定の家畜数を収容できる割り当てを1つ探索する（補正なし） -/
def findAllocation (f : Farm) (l : Livestock) : Option AnimalAllocation :=
  findAllocationWithMods {} f l

/-- 現在の農場で指定の家畜をすべて収容できるか判定する（補正なし） -/
def canAccommodate (f : Farm) (l : Livestock) : Bool :=
  canAccommodateWithMods {} f l

/-- 獲得した家畜 `gained` 頭のうち、収容可能な最大頭数だけを加えた `Livestock` を返す（補正なし） -/
def accommodateUpTo (f : Farm) (current : Livestock) (anim : Animal) (gained : Nat) : Livestock :=
  accommodateUpToWithMods {} f current anim gained

/-! ### Lean 4 による幾何学・収容キャパシティの形式証明 -/

/-- 1マス以上の牧場は常に最低2頭を収容できる -/
theorem pastureCapacity_pos (cells stables : Nat) (h : cells ≥ 1) :
    pastureCapacity cells stables ≥ 2 := by
  unfold pastureCapacity
  have hpow : 1 ≤ 2 ^ stables := Nat.one_le_two_pow
  have h1 : 2 ≤ 2 * cells := by omega
  calc
    2 ≤ 2 * cells := h1
    _ = 2 * cells * 1 := by omega
    _ ≤ 2 * cells * 2 ^ stables := Nat.mul_le_mul_left (2 * cells) hpow

/-- 牧場内の厩を1棟増やすと収容キャパシティは正確に2倍になる -/
theorem pastureCapacity_double_of_add_stable (cells stables : Nat) :
    pastureCapacity cells (stables + 1) = 2 * pastureCapacity cells stables := by
  unfold pastureCapacity
  rw [Nat.pow_succ, ← Nat.mul_assoc, Nat.mul_comm _ 2]

/-- 初期農場には牧場が1つもない -/
theorem initialFarm_no_pastures : Farm.initial.pastureCount = 0 := by decide

/-- 初期農場でもペット枠に羊1頭は収容できる -/
theorem initialFarm_accommodates_one_sheep :
    canAccommodate Farm.initial { sheep := 1 } = true := by decide

/-- 初期農場には羊2頭は収容できない -/
theorem initialFarm_rejects_two_sheep :
    canAccommodate Farm.initial { sheep := 2 } = false := by decide

end Agricola
