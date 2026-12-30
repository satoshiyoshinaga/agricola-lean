import Agricola.Basic

namespace Agricola

open Lean (ToJson FromJson)

/-- 農場グリッド座標（縦3行 × 横5列 = 15マス） -/
structure Coord where
  row : Fin 3
  col : Fin 5
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 畑に植えられている作物 -/
inductive CropKind where
  | grain
  | vegetable
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 農場1マスの状態 -/
inductive Tile where
  | empty
  | room
  | field (crop : Option (CropKind × Nat))
  | pasture
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 1マスごとのセル情報（タイル種別＋厩の有無） -/
structure Cell where
  tile      : Tile := .empty
  hasStable : Bool := false
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- プレイヤー個人の農場状態（15マス） -/
structure Farm where
  houseType : HouseType := .wood
  /-- 3行×5列のフラット配列（長さ15） -/
  cells     : Array Cell := Array.replicate 15 {}
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 座標 (row, col) を 0..14 の配列インデックスへ変換 -/
def Coord.toIndex (c : Coord) : Nat :=
  c.row.val * 5 + c.col.val

/-- 上下左右の有効な隣接座標リストを返す -/
def Coord.neighbors (c : Coord) : List Coord :=
  let up : List Coord :=
    if h : c.row.val > 0 then [⟨⟨c.row.val - 1, by omega⟩, c.col⟩] else []
  let down : List Coord :=
    if h : c.row.val + 1 < 3 then [⟨⟨c.row.val + 1, h⟩, c.col⟩] else []
  let left : List Coord :=
    if h : c.col.val > 0 then [⟨c.row, ⟨c.col.val - 1, by omega⟩⟩] else []
  let right : List Coord :=
    if h : c.col.val + 1 < 5 then [⟨c.row, ⟨c.col.val + 1, h⟩⟩] else []
  up ++ down ++ left ++ right

/-- 指定座標のセルを取得する -/
def Farm.getCell (f : Farm) (c : Coord) : Cell :=
  f.cells.getD c.toIndex {}

/-- 指定座標のセルを更新する -/
def Farm.setCell (f : Farm) (c : Coord) (cell : Cell) : Farm :=
  { f with cells := f.cells.set! c.toIndex cell }

/-- 指定座標の上下左右のいずれかが条件を満たすタイルかどうか -/
def Farm.isAdjacentToTile (f : Farm) (c : Coord) (pred : Tile → Bool) : Bool :=
  c.neighbors.any (fun nb => pred (f.getCell nb).tile)

/-- 初期農場：木の部屋2つ（(0,0) と (1,0)）、残り13マスは空き地 -/
def Farm.initial : Farm :=
  let base := Array.replicate 15 ({ tile := .empty, hasStable := false } : Cell)
  let withRooms :=
    base
      |>.set! 0 { tile := .room, hasStable := false }
      |>.set! 5 { tile := .room, hasStable := false }
  { houseType := .wood, cells := withRooms }

/-- 部屋数を数える -/
def Farm.roomCount (f : Farm) : Nat :=
  f.cells.foldl (fun acc c => if c.tile == .room then acc + 1 else acc) 0

/-- 畑の数を数える -/
def Farm.fieldCount (f : Farm) : Nat :=
  f.cells.foldl (fun acc c => match c.tile with | .field _ => acc + 1 | _ => acc) 0

/-- 未使用の空き地マス（empty かつ 厩なし）を数える -/
def Farm.unusedCount (f : Farm) : Nat :=
  f.cells.foldl (fun acc c =>
    if c.tile == .empty && !c.hasStable then acc + 1 else acc) 0

end Agricola
