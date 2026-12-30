import Agricola.Basic
import Agricola.Farm
import Agricola.Board
import Agricola.Pasture
import Agricola.Scoring

namespace Agricola

open Lean (ToJson FromJson)

/-- プレイヤー個人のゲーム状態 -/
structure PlayerState where
  id               : PlayerId
  supply           : Supply := {}
  livestock        : Livestock := {}
  farm             : Farm := Farm.initial
  familyMembers    : Nat := 2
  availableWorkers : Nat := 2
  /-- 今ラウンドに生まれた家族数（そのラウンドの収穫のみ必要食料1、ラウンド終了時に0へリセット） -/
  newborns         : Nat := 0
  stablesInStock   : Nat := 4
  fencesInStock    : Nat := 15
  beggingCards     : Nat := 0
  occupationsCount : Nat := 0
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 収穫時の食料供給に必要な食料数 -/
def PlayerState.requiredFood (p : PlayerState) : Nat :=
  2 * (p.familyMembers - p.newborns) + p.newborns

/-- 食料供給処理（不足分だけ物乞いカードを受け取り、食料を0にする） -/
def feedPlayer (p : PlayerState) : PlayerState :=
  let req := p.requiredFood
  if p.supply.food >= req then
    { p with supply := { p.supply with food := p.supply.food - req } }
  else
    let shortage := req - p.supply.food
    { p with
      supply := { p.supply with food := 0 }
      beggingCards := p.beggingCards + shortage }

/-- プレイヤーの現在盤面から得点サマリーを生成する -/
def PlayerState.scoreSummary (p : PlayerState) : ScoreSummary :=
  mkScoreSummary p.farm p.supply p.livestock p.familyMembers p.beggingCards

/-- プレイヤーの現在得点を計算する -/
def PlayerState.score (p : PlayerState) : Int :=
  totalScore p.scoreSummary

/-- 公開されているアクションスペース1マスの状態 -/
structure SpaceState where
  id          : ActionSpaceId
  accumulated : Nat := 0
  occupant    : Option PlayerId := none
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- ゲーム進行フェーズ
将来的に、かまど・調理場での変換や職業・小進歩の割り込み選択を扱うための
`PendingChoice` 状態（例：`| awaitingChoice (choice : PendingChoice)`）をここに追加する。 -/
inductive Phase where
  | work (activePlayer : PlayerId)
  | gameOver
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 5人戦ゲーム全体の状態 -/
structure GameState where
  round       : Nat
  phase       : Phase
  startPlayer : PlayerId
  players     : Array PlayerState
  spaces      : Array SpaceState
  roundDeck   : Array ActionSpaceId
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 累積仕様に従ってスペースを補充する -/
def replenishSpace (sp : SpaceState) : SpaceState :=
  match sp.id.accumSpec with
  | .none              => sp
  | .resource _ amount => { sp with accumulated := sp.accumulated + amount }
  | .animal _ amount   => { sp with accumulated := sp.accumulated + amount }

/-- 全公開スペースを補充する -/
def replenishSpaces (spaces : Array SpaceState) : Array SpaceState :=
  spaces.map replenishSpace

/-- 5人戦の初期状態を生成する（旧版ルール：スタートプレイヤーは食料2、他は食料3） -/
def GameState.init5p (roundDeck : Array ActionSpaceId := defaultRoundDeck) : GameState :=
  let mkPlayer (i : Fin 5) : PlayerState :=
    { id := i
      supply := { food := if i.val == 0 then 2 else 3 } }
  let players : Array PlayerState := #[
    mkPlayer ⟨0, by decide⟩,
    mkPlayer ⟨1, by decide⟩,
    mkPlayer ⟨2, by decide⟩,
    mkPlayer ⟨3, by decide⟩,
    mkPlayer ⟨4, by decide⟩
  ]
  let initialSpaceIds :=
    match roundDeck[0]? with
    | some r1 => baseSpaces5p ++ [r1]
    | none    => baseSpaces5p
  let spaces := replenishSpaces (initialSpaceIds.toArray.map (fun id => { id := id }))
  { round := 1
    phase := .work ⟨0, by decide⟩
    startPlayer := ⟨0, by decide⟩
    players := players
    spaces := spaces
    roundDeck := roundDeck }

/-- ワーカー配置時の追加オプション -/
inductive PlacementOption where
  | none
  | plowField (coord : Coord)
  | buildRoomsAndStables (rooms : List Coord) (stables : List Coord)
  | build1RoomOrFood (room : Option Coord)
  | buildFences (edges : List FenceEdge)
  | animalMarket (choice : Animal)
  | familyGrowth
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- プレイヤーがエンジンに送るアクション -/
inductive Action where
  | placeWorker (player : PlayerId) (space : ActionSpaceId) (opt : PlacementOption := .none)
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- ルール違反・未実装エラー -/
inductive GameError where
  | gameAlreadyOver
  | notYourTurn (expected actual : PlayerId)
  | noWorkersLeft (player : PlayerId)
  | spaceNotAvailable (space : ActionSpaceId)
  | spaceAlreadyOccupied (space : ActionSpaceId) (byPlayer : PlayerId)
  | roundRequirementNotMet (space : ActionSpaceId) (minRound currentRound : Nat)
  | insufficientResources (detail : String)
  | invalidOption (detail : String)
  | invalidFarmTarget (detail : String)
  | familyLimitReached
  | noEmptyRoomForFamilyGrowth
  | unimplementedSpace (space : ActionSpaceId)
  deriving Repr, BEq, Inhabited, ToJson, FromJson

private def isHarvestRoundNat (r : Nat) : Bool :=
  match r with
  | 4 | 7 | 9 | 11 | 13 | 14 => true
  | _ => false

/-- 家の材質に応じた増築コスト（5資源＋葦2）を支払えるか確認し、支払後の Supply を返す -/
private def payRoomCost (ht : HouseType) (s : Supply) : Except GameError Supply :=
  if s.reed < 2 then
    .error (.insufficientResources "need 2 reed to build a room")
  else
    match ht with
    | .wood =>
      if s.wood < 5 then .error (.insufficientResources "need 5 wood to build a wooden room")
      else .ok { s with wood := s.wood - 5, reed := s.reed - 2 }
    | .clay =>
      if s.clay < 5 then .error (.insufficientResources "need 5 clay to build a clay room")
      else .ok { s with clay := s.clay - 5, reed := s.reed - 2 }
    | .stone =>
      if s.stone < 5 then .error (.insufficientResources "need 5 stone to build a stone room")
      else .ok { s with stone := s.stone - 5, reed := s.reed - 2 }

/-- 部屋を1つ増築する -/
private def buildSingleRoom (p : PlayerState) (c : Coord) : Except GameError PlayerState := do
  let cell := p.farm.getCell c
  if cell.tile != .empty || cell.hasStable then
    throw (.invalidFarmTarget "room target must be an empty cell without a stable")
  if !p.farm.isAdjacentToTile c (· == .room) then
    throw (.invalidFarmTarget "new room must be orthogonally adjacent to an existing room")
  let newSupply ← payRoomCost p.farm.houseType p.supply
  let newFarm := p.farm.setCell c { tile := .room, hasStable := false }
  pure { p with supply := newSupply, farm := newFarm }

/-- 厩を1つ建てる -/
private def buildSingleStable (p : PlayerState) (c : Coord) : Except GameError PlayerState := do
  if p.stablesInStock == 0 then
    throw (.insufficientResources "no stables left in stock")
  let cell := p.farm.getCell c
  match cell.tile with
  | .room    => throw (.invalidFarmTarget "cannot build a stable on a room")
  | .field _ => throw (.invalidFarmTarget "cannot build a stable on a field")
  | _        =>
    if cell.hasStable then
      throw (.invalidFarmTarget "cell already has a stable")
    if p.supply.wood < 2 then
      throw (.insufficientResources "need 2 wood to build a stable")
    let newSupply := { p.supply with wood := p.supply.wood - 2 }
    let newFarm := p.farm.setCell c { cell with hasStable := true }
    pure { p with supply := newSupply, farm := newFarm, stablesInStock := p.stablesInStock - 1 }

/-- 畑を1つ耕す -/
private def plowSingleField (p : PlayerState) (c : Coord) : Except GameError PlayerState := do
  let cell := p.farm.getCell c
  if cell.tile != .empty || cell.hasStable then
    throw (.invalidFarmTarget "field target must be an empty cell without a stable")
  if p.farm.fieldCount > 0 then
    let isAdj := p.farm.isAdjacentToTile c (fun t => match t with | .field _ => true | _ => false)
    if !isAdj then
      throw (.invalidFarmTarget "new field must be orthogonally adjacent to an existing field")
  let newFarm := p.farm.setCell c { tile := .field none, hasStable := false }
  pure { p with farm := newFarm }

/-- 柵を建設し、幾何学制約・牧場タイル同期・既存家畜の再収容確認を行う -/
private def buildFencesAction (p : PlayerState) (newEdges : List FenceEdge) :
    Except GameError PlayerState := do
  if newEdges.isEmpty then
    throw (.invalidOption "must build at least one fence")
  if hasDuplicates newEdges then
    throw (.invalidOption "duplicate fence edges in request")
  let existing := p.farm.fences.toList
  if newEdges.any (fun e => existing.contains e) then
    throw (.invalidFarmTarget "fence edge already built")
  let cost := newEdges.length
  if p.fencesInStock < cost then
    throw (.insufficientResources s!"need {cost} fences in stock, have {p.fencesInStock}")
  if p.supply.wood < cost then
    throw (.insufficientResources s!"need {cost} wood to build {cost} fences, have {p.supply.wood}")
  let allFences := existing ++ newEdges
  let comps ← match validateFenceLayout p.farm allFences with
    | .ok cs   => pure cs
    | .error m => throw (.invalidFarmTarget m)
  let updatedFarm := syncPastureTiles { p.farm with fences := allFences.toArray } comps
  if !canAccommodate updatedFarm p.livestock then
    throw (.invalidFarmTarget "new fence layout cannot accommodate existing livestock")
  pure { p with
    supply := { p.supply with wood := p.supply.wood - cost }
    fencesInStock := p.fencesInStock - cost
    farm := updatedFarm }

/-- 家族を増やす（空き部屋チェックあり／なし） -/
private def growFamily (p : PlayerState) (requireRoom : Bool) : Except GameError PlayerState := do
  if p.familyMembers >= 5 then
    throw .familyLimitReached
  if requireRoom && p.familyMembers >= p.farm.roomCount then
    throw .noEmptyRoomForFamilyGrowth
  pure { p with familyMembers := p.familyMembers + 1, newborns := p.newborns + 1 }

/-- アクションスペース固有の効果を適用する -/
private def applySpaceEffect (st : GameState) (sp : SpaceState) (p : PlayerState)
    (opt : PlacementOption) : Except GameError (PlayerState × SpaceState × PlayerId) := do
  match sp.id with
  | .wood3 | .wood4 =>
    let p' := { p with supply := p.supply.add .wood sp.accumulated }
    pure (p', { sp with accumulated := 0 }, st.startPlayer)
  | .clay1 | .clay3 =>
    let p' := { p with supply := p.supply.add .clay sp.accumulated }
    pure (p', { sp with accumulated := 0 }, st.startPlayer)
  | .reed1 =>
    let p' := { p with supply := p.supply.add .reed sp.accumulated }
    pure (p', { sp with accumulated := 0 }, st.startPlayer)
  | .fishing =>
    let p' := { p with supply := p.supply.add .food sp.accumulated }
    pure (p', { sp with accumulated := 0 }, st.startPlayer)
  | .roundStone1 | .roundStone2 =>
    let p' := { p with supply := p.supply.add .stone sp.accumulated }
    pure (p', { sp with accumulated := 0 }, st.startPlayer)
  | .reedStoneWood =>
    let s := p.supply.add .reed sp.accumulated |>.add .stone 1 |>.add .wood 1
    pure ({ p with supply := s }, { sp with accumulated := 0 }, st.startPlayer)
  | .roundSheep =>
    let l' := accommodateUpTo p.farm p.livestock .sheep sp.accumulated
    pure ({ p with livestock := l' }, { sp with accumulated := 0 }, st.startPlayer)
  | .roundBoar =>
    let l' := accommodateUpTo p.farm p.livestock .boar sp.accumulated
    pure ({ p with livestock := l' }, { sp with accumulated := 0 }, st.startPlayer)
  | .roundCattle =>
    let l' := accommodateUpTo p.farm p.livestock .cattle sp.accumulated
    pure ({ p with livestock := l' }, { sp with accumulated := 0 }, st.startPlayer)
  | .dayLaborer =>
    pure ({ p with supply := p.supply.add .food 2 }, sp, st.startPlayer)
  | .take1Grain =>
    pure ({ p with supply := p.supply.add .grain 1 }, sp, st.startPlayer)
  | .roundVegetable =>
    pure ({ p with supply := p.supply.add .vegetable 1 }, sp, st.startPlayer)
  | .startingPlayerAndMinor =>
    -- 旧版ルールではスタートプレイヤー獲得に食料は付かない（小進歩プレイは後日対応）
    pure (p, sp, p.id)
  | .animalMarket5p =>
    match opt with
    | .animalMarket .sheep =>
      let l' := accommodateUpTo p.farm p.livestock .sheep 1
      let p' := { p with
        livestock := l'
        supply := p.supply.add .food 1 }
      pure (p', sp, st.startPlayer)
    | .animalMarket .boar =>
      let l' := accommodateUpTo p.farm p.livestock .boar 1
      pure ({ p with livestock := l' }, sp, st.startPlayer)
    | .animalMarket .cattle =>
      if p.supply.food < 1 then
        throw (.insufficientResources "need 1 food for cattle at 5p animal market")
      let l' := accommodateUpTo p.farm p.livestock .cattle 1
      let p' := { p with
        supply := { p.supply with food := p.supply.food - 1 }
        livestock := l' }
      pure (p', sp, st.startPlayer)
    | _ =>
      throw (.invalidOption "animalMarket5p requires animalMarket option")
  | .plow1Field =>
    match opt with
    | .plowField c =>
      let p' ← plowSingleField p c
      pure (p', sp, st.startPlayer)
    | _ =>
      throw (.invalidOption "plow1Field requires plowField(coord) option")
  | .buildRoomsOrStables =>
    match opt with
    | .buildRoomsAndStables rooms stables =>
      if rooms.isEmpty && stables.isEmpty then
        throw (.invalidOption "must build at least one room or stable")
      let p1 ← rooms.foldlM buildSingleRoom p
      let p2 ← stables.foldlM buildSingleStable p1
      pure (p2, sp, st.startPlayer)
    | _ =>
      throw (.invalidOption "buildRoomsOrStables requires buildRoomsAndStables option")
  | .build1RoomOrTravelingPlayers =>
    match opt with
    | .none | .build1RoomOrFood none =>
      let p' := { p with supply := p.supply.add .food sp.accumulated }
      pure (p', { sp with accumulated := 0 }, st.startPlayer)
    | .build1RoomOrFood (some c) =>
      -- 部屋増築を選んだ場合は累積食料をスペースに残す
      let p' ← buildSingleRoom p c
      pure (p', sp, st.startPlayer)
    | _ =>
      throw (.invalidOption "build1RoomOrTravelingPlayers requires none or build1RoomOrFood option")
  | .roundFamilyGrowth =>
    let p' ← growFamily p true
    pure (p', sp, st.startPlayer)
  | .roundFamilyNoRoom =>
    let p' ← growFamily p false
    pure (p', sp, st.startPlayer)
  | .occupationOrFamilyFromR5 =>
    match opt with
    | .familyGrowth =>
      if st.round < 5 then
        throw (.roundRequirementNotMet sp.id 5 st.round)
      let p' ← growFamily p true
      pure (p', sp, st.startPlayer)
    | _ =>
      throw (.unimplementedSpace sp.id)
  | .roundFences =>
    match opt with
    | .buildFences edges =>
      let p' ← buildFencesAction p edges
      pure (p', sp, st.startPlayer)
    | _ =>
      throw (.invalidOption "roundFences requires buildFences(edges) option")
  | .occupationBasic
  | .roundMajorOrMinor
  | .roundSowAndBake
  | .roundRenovation1
  | .roundPlowAndSow
  | .roundRenovation2 =>
    throw (.unimplementedSpace sp.id)

/-- プレイヤーの畑を収穫する（作物が1つ以上ある各畑から1つ収穫） -/
private def harvestFields (p : PlayerState) : PlayerState :=
  let (cells', supply') := p.farm.cells.foldl
    (fun (accCells, accSup) cell =>
      match cell.tile with
      | .field (some (crop, n)) =>
        if n > 0 then
          let sup' := match crop with
            | .grain     => accSup.add .grain 1
            | .vegetable => accSup.add .vegetable 1
          let tile' := if n - 1 == 0 then Tile.field none else Tile.field (some (crop, n - 1))
          (accCells.push { cell with tile := tile' }, sup')
        else
          (accCells.push cell, accSup)
      | _ => (accCells.push cell, accSup))
    (#[], p.supply)
  { p with farm := { p.farm with cells := cells' }, supply := supply' }

/-- 家畜繁殖（各種類2頭以上かつ収容可能な空き枠がある場合に+1頭） -/
private def breedLivestock (p : PlayerState) : PlayerState :=
  let cur := p.livestock
  let cur := if cur.cattle >= 2 then accommodateUpTo p.farm cur .cattle 1 else cur
  let cur := if cur.boar   >= 2 then accommodateUpTo p.farm cur .boar   1 else cur
  let cur := if cur.sheep  >= 2 then accommodateUpTo p.farm cur .sheep  1 else cur
  { p with livestock := cur }

/-- 次の未配置ワーカー持ちプレイヤーを時計回りに探す -/
private def findNextWorker (players : Array PlayerState) (after : PlayerId) : Option PlayerId :=
  Id.run do
    for offset in [1, 2, 3, 4, 5] do
      let idx := (after.val + offset) % 5
      if h : idx < 5 then
        let pid : PlayerId := ⟨idx, h⟩
        if let some p := players[idx]? then
          if p.availableWorkers > 0 then
            return some pid
    return none

/-- ラウンド終了・帰宅・収穫（該当時）・次ラウンド準備 -/
private def advanceRound (st : GameState) : GameState :=
  -- 1. 帰宅（全スペースのワーカーを回収）
  let clearedSpaces := st.spaces.map (fun sp => { sp with occupant := none })
  -- 2. 収穫（4, 7, 9, 11, 13, 14 ラウンド）
  let playersAfterHarvest :=
    if isHarvestRoundNat st.round then
      st.players.map (fun p => breedLivestock (feedPlayer (harvestFields p)))
    else
      st.players
  -- 3. 新生児フラグのリセット
  let playersResetNewborns := playersAfterHarvest.map (fun p => { p with newborns := 0 })
  -- 4. 14ラウンド終了ならゲーム終了
  if st.round >= 14 then
    { st with
      phase := .gameOver
      players := playersResetNewborns
      spaces := clearedSpaces }
  else
    -- 5. 次ラウンドカード公開・資源補充・ワーカー復帰・スタートプレイヤーから開始
    let nextRound := st.round + 1
    let spacesWithNewCard :=
      match st.roundDeck[nextRound - 1]? with
      | some cardId => clearedSpaces.push { id := cardId }
      | none        => clearedSpaces
    let replenished := replenishSpaces spacesWithNewCard
    let readyPlayers := playersResetNewborns.map (fun p =>
      { p with availableWorkers := p.familyMembers })
    { st with
      round := nextRound
      phase := .work st.startPlayer
      players := readyPlayers
      spaces := replenished }

/-- ステートマシン本体：現在の状態とアクションから次の状態（または違反エラー）を返す純粋関数 -/
def step (st : GameState) (act : Action) : Except GameError GameState :=
  match st.phase with
  | .gameOver => .error .gameAlreadyOver
  | .work expected =>
    match act with
    | .placeWorker player space opt => do
      if player != expected then
        throw (.notYourTurn expected player)
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      if p.availableWorkers == 0 then
        throw (.noWorkersLeft player)
      let some spIdx := st.spaces.findIdx? (fun s => s.id == space)
        | throw (.spaceNotAvailable space)
      let some sp := st.spaces[spIdx]?
        | throw (.spaceNotAvailable space)
      if let some occ := sp.occupant then
        throw (.spaceAlreadyOccupied space occ)
      let (pAfter, spAfter, newStartPlayer) ← applySpaceEffect st sp p opt
      let pDone := { pAfter with availableWorkers := pAfter.availableWorkers - 1 }
      let spDone := { spAfter with occupant := some player }
      let players' := st.players.set! player.val pDone
      let spaces' := st.spaces.set! spIdx spDone
      let st' := { st with
        players := players'
        spaces := spaces'
        startPlayer := newStartPlayer }
      match findNextWorker players' player with
      | some nextP => pure { st' with phase := .work nextP }
      | none       => pure (advanceRound st')

/-! ### Lean 4 による状態遷移不変条件の形式証明 -/

/-- 食料が足りていれば、食料供給後に物乞いカードが増えることはない -/
theorem feedPlayer_no_begging_of_enough_food (p : PlayerState)
    (h : p.supply.food ≥ p.requiredFood) :
    (feedPlayer p).beggingCards = p.beggingCards := by
  unfold feedPlayer
  simp [h]

/-- 食料供給処理は家族数を変化させない -/
theorem feedPlayer_preserves_family (p : PlayerState) :
    (feedPlayer p).familyMembers = p.familyMembers := by
  unfold feedPlayer
  dsimp only
  split <;> rfl

/-- ゲーム終了後はどのアクションを送っても必ず `gameAlreadyOver` エラーになる -/
theorem step_gameOver (st : GameState) (act : Action) (h : st.phase = .gameOver) :
    step st act = .error .gameAlreadyOver := by
  unfold step
  simp [h]

end Agricola
