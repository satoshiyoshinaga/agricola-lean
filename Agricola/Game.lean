import Agricola.Basic
import Agricola.Farm
import Agricola.Board
import Agricola.Pasture
import Agricola.Scoring
import Agricola.MajorImprovement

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
  /-- 所有している大進歩 -/
  majors           : List MajorImprovementId := []
  /-- 指定ラウンド開始時に受け取る予約食料 `(targetRound, foodAmount)`（井戸・カード用） -/
  scheduledFood    : List (Nat × Nat) := []
  /-- 現在の収穫フェーズで使用済みの工房リスト -/
  usedWorkshops    : List MajorImprovementId := []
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

/-- プレイヤーの現在盤面から得点サマリーを生成する（大進歩基本点＋ボーナス点込み） -/
def PlayerState.scoreSummary (p : PlayerState) : ScoreSummary :=
  let cardPts := p.majors.foldl (fun acc m => acc + m.basePoints) 0
  let bonusPts := p.majors.foldl (fun acc m => acc + m.bonusPoints p.supply) 0
  mkScoreSummary p.farm p.supply p.livestock p.familyMembers p.beggingCards cardPts bonusPts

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
将来的に、職業・小進歩の割り込み選択を扱うための `PendingChoice` 状態をここに追加する。 -/
inductive Phase where
  | work (activePlayer : PlayerId)
  | harvestFeeding (activePlayer : PlayerId)
  | gameOver
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 5人戦ゲーム全体の状態 -/
structure GameState where
  round           : Nat
  phase           : Phase
  startPlayer     : PlayerId
  players         : Array PlayerState
  spaces          : Array SpaceState
  roundDeck       : Array ActionSpaceId
  availableMajors : List MajorImprovementId := allMajorImprovements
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
    roundDeck := roundDeck
    availableMajors := allMajorImprovements }

/-- 大進歩購入オプション（かまど→調理場アップグレードおよび暖炉の即時パン焼き対応） -/
structure MajorPurchase where
  id            : MajorImprovementId
  upgradeFrom   : Option MajorImprovementId := none
  immediateBake : List (MajorImprovementId × Nat) := []
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- いつでも食料変換オプション -/
inductive FoodConversion where
  | rawGrain
  | rawVegetable
  | cook (imp : MajorImprovementId) (item : CookItem)
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- ワーカー配置時の追加オプション -/
inductive PlacementOption where
  | none
  | plowField (coord : Coord)
  | buildRoomsAndStables (rooms : List Coord) (stables : List Coord)
  | build1RoomOrFood (room : Option Coord)
  | buildFences (edges : List FenceEdge)
  | animalMarket (choice : Animal)
  | familyGrowth
  | buyMajor (purchase : MajorPurchase)
  | sowAndBake (sows : List (Coord × CropKind)) (bakes : List (MajorImprovementId × Nat))
  | plowAndSow (plow : Option Coord) (sows : List (Coord × CropKind))
  | renovateAndMajor (purchase : Option MajorPurchase := none)
  | renovateAndFences (fences : List FenceEdge := [])
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- プレイヤーがエンジンに送るアクション -/
inductive Action where
  | placeWorker (player : PlayerId) (space : ActionSpaceId) (opt : PlacementOption := .none)
  | convertToFood (player : PlayerId) (conv : FoodConversion) (count : Nat)
  | releaseAnimal (player : PlayerId) (anim : Animal) (count : Nat)
  | useWorkshopHarvest (player : PlayerId) (workshop : MajorImprovementId)
  | confirmFeeding (player : PlayerId)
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

/-- 任意の `Supply` コストを支払えるか検査し、支払後の `Supply` を返す -/
private def paySupply (s cost : Supply) (label : String) : Except GameError Supply := do
  if s.wood < cost.wood then throw (.insufficientResources s!"need {cost.wood} wood for {label}")
  if s.clay < cost.clay then throw (.insufficientResources s!"need {cost.clay} clay for {label}")
  if s.reed < cost.reed then throw (.insufficientResources s!"need {cost.reed} reed for {label}")
  if s.stone < cost.stone then throw (.insufficientResources s!"need {cost.stone} stone for {label}")
  if s.food < cost.food then throw (.insufficientResources s!"need {cost.food} food for {label}")
  if s.grain < cost.grain then throw (.insufficientResources s!"need {cost.grain} grain for {label}")
  if s.vegetable < cost.vegetable then throw (.insufficientResources s!"need {cost.vegetable} vegetable for {label}")
  pure {
    wood      := s.wood - cost.wood
    clay      := s.clay - cost.clay
    reed      := s.reed - cost.reed
    stone     := s.stone - cost.stone
    food      := s.food - cost.food
    grain     := s.grain - cost.grain
    vegetable := s.vegetable - cost.vegetable
  }

/-- 家の材質に応じた増築コスト（5資源＋葦2）を支払えるか確認し、支払後の Supply を返す -/
private def payRoomCost (ht : HouseType) (s : Supply) : Except GameError Supply :=
  let cost : Supply := match ht with
    | .wood  => { wood := 5, reed := 2 }
    | .clay  => { clay := 5, reed := 2 }
    | .stone => { stone := 5, reed := 2 }
  paySupply s cost "building a room"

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

/-- パン焼き処理（同一設備の重複利用不可） -/
private def bakeBread (p : PlayerState) (bakes : List (MajorImprovementId × Nat)) :
    Except GameError PlayerState := do
  if hasDuplicates (bakes.map Prod.fst) then
    throw (.invalidOption "duplicate improvement in bake plan")
  bakes.foldlM (fun acc (imp, cnt) => do
    if cnt == 0 then
      throw (.invalidOption "bake count must be at least 1")
    if !acc.majors.contains imp then
      throw (.insufficientResources s!"player does not own {reprStr imp}")
    let some (maxOpt, rate) := imp.bakeSpec
      | throw (.invalidOption s!"{reprStr imp} cannot bake bread")
    if let some maxG := maxOpt then
      if cnt > maxG then
        throw (.invalidOption s!"{reprStr imp} can bake at most {maxG} grain per action")
    if acc.supply.grain < cnt then
      throw (.insufficientResources s!"need {cnt} grain to bake, have {acc.supply.grain}")
    let sup := { acc.supply with
      grain := acc.supply.grain - cnt
      food  := acc.supply.food + cnt * rate }
    pure { acc with supply := sup }
  ) p

/-- 種まき処理（空の畑に小麦→3個 / 野菜→2個を配置） -/
private def sowFields (p : PlayerState) (sows : List (Coord × CropKind)) :
    Except GameError PlayerState := do
  sows.foldlM (fun acc (coord, crop) => do
    let cell := acc.farm.getCell coord
    match cell.tile with
    | .field none =>
      match crop with
      | .grain =>
        if acc.supply.grain < 1 then
          throw (.insufficientResources "need 1 grain to sow")
        let sup := { acc.supply with grain := acc.supply.grain - 1 }
        let farm := acc.farm.setCell coord { cell with tile := .field (some (.grain, 3)) }
        pure { acc with supply := sup, farm := farm }
      | .vegetable =>
        if acc.supply.vegetable < 1 then
          throw (.insufficientResources "need 1 vegetable to sow")
        let sup := { acc.supply with vegetable := acc.supply.vegetable - 1 }
        let farm := acc.farm.setCell coord { cell with tile := .field (some (.vegetable, 2)) }
        pure { acc with supply := sup, farm := farm }
    | _ =>
      throw (.invalidFarmTarget "can only sow on an empty field")
  ) p

/-- 大進歩購入処理（かまど→調理場無料アップグレード、井戸の食料予約、暖炉即時パン焼き対応） -/
private def buyMajorAction (round : Nat) (avail : List MajorImprovementId)
    (p : PlayerState) (mp : MajorPurchase) :
    Except GameError (PlayerState × List MajorImprovementId) := do
  if !avail.contains mp.id then
    throw (.invalidOption s!"major improvement {reprStr mp.id} is not available")
  let (p1, avail1) ← match mp.upgradeFrom with
    | some fp =>
      if !mp.id.isCookingHearth || !fp.isFireplace then
        throw (.invalidOption "can only upgrade a Fireplace into a Cooking Hearth")
      if !p.majors.contains fp then
        throw (.insufficientResources "player does not own that Fireplace")
      let majors' := mp.id :: (p.majors.erase fp)
      let avail' := fp :: (avail.erase mp.id)
      pure ({ p with majors := majors' }, avail')
    | none =>
      let newSupply ← paySupply p.supply mp.id.cost (reprStr mp.id)
      let majors' := mp.id :: p.majors
      let avail' := avail.erase mp.id
      pure ({ p with supply := newSupply, majors := majors' }, avail')
  let p2 := if mp.id == .well then
    let futureRounds := ([1, 2, 3, 4, 5].map (round + ·)).filter (· ≤ 14)
    let added := futureRounds.map (fun r => (r, 1))
    { p1 with scheduledFood := p1.scheduledFood ++ added }
  else
    p1
  let p3 ← if mp.immediateBake.isEmpty then
    pure p2
  else
    if !mp.id.grantsImmediateBake then
      throw (.invalidOption "only ovens grant immediate bake")
    bakeBread p2 mp.immediateBake
  pure (p3, avail1)

/-- 家の改築処理（木→レンガ：部屋数ぶんのレンガ＋葦1、レンガ→石：部屋数ぶんの石＋葦1） -/
private def renovateHouse (p : PlayerState) : Except GameError PlayerState := do
  let rooms := p.farm.roomCount
  match p.farm.houseType with
  | .wood =>
    let newSupply ← paySupply p.supply { clay := rooms, reed := 1 } "renovating wood to clay"
    pure { p with supply := newSupply, farm := { p.farm with houseType := .clay } }
  | .clay =>
    let newSupply ← paySupply p.supply { stone := rooms, reed := 1 } "renovating clay to stone"
    pure { p with supply := newSupply, farm := { p.farm with houseType := .stone } }
  | .stone =>
    throw (.invalidFarmTarget "stone house cannot be renovated further")

/-- アクションスペース固有の効果を適用する -/
private def applySpaceEffect (st : GameState) (sp : SpaceState) (p : PlayerState)
    (opt : PlacementOption) :
    Except GameError (PlayerState × SpaceState × PlayerId × List MajorImprovementId) := do
  match sp.id with
  | .wood3 | .wood4 =>
    let p' := { p with supply := p.supply.add .wood sp.accumulated }
    pure (p', { sp with accumulated := 0 }, st.startPlayer, st.availableMajors)
  | .clay1 | .clay3 =>
    let p' := { p with supply := p.supply.add .clay sp.accumulated }
    pure (p', { sp with accumulated := 0 }, st.startPlayer, st.availableMajors)
  | .reed1 =>
    let p' := { p with supply := p.supply.add .reed sp.accumulated }
    pure (p', { sp with accumulated := 0 }, st.startPlayer, st.availableMajors)
  | .fishing =>
    let p' := { p with supply := p.supply.add .food sp.accumulated }
    pure (p', { sp with accumulated := 0 }, st.startPlayer, st.availableMajors)
  | .roundStone1 | .roundStone2 =>
    let p' := { p with supply := p.supply.add .stone sp.accumulated }
    pure (p', { sp with accumulated := 0 }, st.startPlayer, st.availableMajors)
  | .reedStoneWood =>
    let s := p.supply.add .reed sp.accumulated |>.add .stone 1 |>.add .wood 1
    pure ({ p with supply := s }, { sp with accumulated := 0 }, st.startPlayer, st.availableMajors)
  | .roundSheep =>
    let l' := accommodateUpTo p.farm p.livestock .sheep sp.accumulated
    pure ({ p with livestock := l' }, { sp with accumulated := 0 }, st.startPlayer, st.availableMajors)
  | .roundBoar =>
    let l' := accommodateUpTo p.farm p.livestock .boar sp.accumulated
    pure ({ p with livestock := l' }, { sp with accumulated := 0 }, st.startPlayer, st.availableMajors)
  | .roundCattle =>
    let l' := accommodateUpTo p.farm p.livestock .cattle sp.accumulated
    pure ({ p with livestock := l' }, { sp with accumulated := 0 }, st.startPlayer, st.availableMajors)
  | .dayLaborer =>
    pure ({ p with supply := p.supply.add .food 2 }, sp, st.startPlayer, st.availableMajors)
  | .take1Grain =>
    pure ({ p with supply := p.supply.add .grain 1 }, sp, st.startPlayer, st.availableMajors)
  | .roundVegetable =>
    pure ({ p with supply := p.supply.add .vegetable 1 }, sp, st.startPlayer, st.availableMajors)
  | .startingPlayerAndMinor =>
    -- 旧版ルールではスタートプレイヤー獲得に食料は付かない（小進歩プレイは後日対応）
    pure (p, sp, p.id, st.availableMajors)
  | .animalMarket5p =>
    match opt with
    | .animalMarket .sheep =>
      let l' := accommodateUpTo p.farm p.livestock .sheep 1
      let p' := { p with
        livestock := l'
        supply := p.supply.add .food 1 }
      pure (p', sp, st.startPlayer, st.availableMajors)
    | .animalMarket .boar =>
      let l' := accommodateUpTo p.farm p.livestock .boar 1
      pure ({ p with livestock := l' }, sp, st.startPlayer, st.availableMajors)
    | .animalMarket .cattle =>
      if p.supply.food < 1 then
        throw (.insufficientResources "need 1 food for cattle at 5p animal market")
      let l' := accommodateUpTo p.farm p.livestock .cattle 1
      let p' := { p with
        supply := { p.supply with food := p.supply.food - 1 }
        livestock := l' }
      pure (p', sp, st.startPlayer, st.availableMajors)
    | _ =>
      throw (.invalidOption "animalMarket5p requires animalMarket option")
  | .plow1Field =>
    match opt with
    | .plowField c =>
      let p' ← plowSingleField p c
      pure (p', sp, st.startPlayer, st.availableMajors)
    | _ =>
      throw (.invalidOption "plow1Field requires plowField(coord) option")
  | .buildRoomsOrStables =>
    match opt with
    | .buildRoomsAndStables rooms stables =>
      if rooms.isEmpty && stables.isEmpty then
        throw (.invalidOption "must build at least one room or stable")
      let p1 ← rooms.foldlM buildSingleRoom p
      let p2 ← stables.foldlM buildSingleStable p1
      pure (p2, sp, st.startPlayer, st.availableMajors)
    | _ =>
      throw (.invalidOption "buildRoomsOrStables requires buildRoomsAndStables option")
  | .build1RoomOrTravelingPlayers =>
    match opt with
    | .none | .build1RoomOrFood none =>
      let p' := { p with supply := p.supply.add .food sp.accumulated }
      pure (p', { sp with accumulated := 0 }, st.startPlayer, st.availableMajors)
    | .build1RoomOrFood (some c) =>
      -- 部屋増築を選んだ場合は累積食料をスペースに残す
      let p' ← buildSingleRoom p c
      pure (p', sp, st.startPlayer, st.availableMajors)
    | _ =>
      throw (.invalidOption "build1RoomOrTravelingPlayers requires none or build1RoomOrFood option")
  | .roundFamilyGrowth =>
    let p' ← growFamily p true
    pure (p', sp, st.startPlayer, st.availableMajors)
  | .roundFamilyNoRoom =>
    let p' ← growFamily p false
    pure (p', sp, st.startPlayer, st.availableMajors)
  | .occupationOrFamilyFromR5 =>
    match opt with
    | .familyGrowth =>
      if st.round < 5 then
        throw (.roundRequirementNotMet sp.id 5 st.round)
      let p' ← growFamily p true
      pure (p', sp, st.startPlayer, st.availableMajors)
    | _ =>
      throw (.unimplementedSpace sp.id)
  | .roundFences =>
    match opt with
    | .buildFences edges =>
      let p' ← buildFencesAction p edges
      pure (p', sp, st.startPlayer, st.availableMajors)
    | _ =>
      throw (.invalidOption "roundFences requires buildFences(edges) option")
  | .roundMajorOrMinor =>
    match opt with
    | .buyMajor mp =>
      let (p', avail') ← buyMajorAction st.round st.availableMajors p mp
      pure (p', sp, st.startPlayer, avail')
    | _ =>
      throw (.invalidOption "roundMajorOrMinor requires buyMajor option (minor improvements not yet implemented)")
  | .roundSowAndBake =>
    match opt with
    | .sowAndBake sows bakes =>
      if sows.isEmpty && bakes.isEmpty then
        throw (.invalidOption "sowAndBake requires at least one sow or bake")
      let p1 ← sowFields p sows
      let p2 ← bakeBread p1 bakes
      pure (p2, sp, st.startPlayer, st.availableMajors)
    | _ =>
      throw (.invalidOption "roundSowAndBake requires sowAndBake option")
  | .roundPlowAndSow =>
    match opt with
    | .plowAndSow optPlow sows =>
      if optPlow.isNone && sows.isEmpty then
        throw (.invalidOption "plowAndSow requires a plow or at least one sow")
      let p1 ← match optPlow with
        | some c => plowSingleField p c
        | none   => pure p
      let p2 ← sowFields p1 sows
      pure (p2, sp, st.startPlayer, st.availableMajors)
    | _ =>
      throw (.invalidOption "roundPlowAndSow requires plowAndSow option")
  | .roundRenovation1 =>
    match opt with
    | .none =>
      let p' ← renovateHouse p
      pure (p', sp, st.startPlayer, st.availableMajors)
    | .renovateAndMajor optMp =>
      let p1 ← renovateHouse p
      match optMp with
      | none    => pure (p1, sp, st.startPlayer, st.availableMajors)
      | some mp =>
        let (p2, avail') ← buyMajorAction st.round st.availableMajors p1 mp
        pure (p2, sp, st.startPlayer, avail')
    | _ =>
      throw (.invalidOption "roundRenovation1 requires none or renovateAndMajor option")
  | .roundRenovation2 =>
    match opt with
    | .none =>
      let p' ← renovateHouse p
      pure (p', sp, st.startPlayer, st.availableMajors)
    | .renovateAndFences edges =>
      let p1 ← renovateHouse p
      let p2 ← if edges.isEmpty then pure p1 else buildFencesAction p1 edges
      pure (p2, sp, st.startPlayer, st.availableMajors)
    | _ =>
      throw (.invalidOption "roundRenovation2 requires none or renovateAndFences option")
  | .occupationBasic =>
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

/-- 指定ラウンドの予約食料（井戸など）をプレイヤーへ配布する -/
private def collectScheduledFood (targetRound : Nat) (p : PlayerState) : PlayerState :=
  let (due, remaining) := p.scheduledFood.partition (fun (r, _) => r == targetRound)
  let gained := due.foldl (fun acc (_, amt) => acc + amt) 0
  { p with
    supply := p.supply.add .food gained
    scheduledFood := remaining }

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

/-- 次ラウンド準備または14ラウンド終了時のゲーム終了処理 -/
private def startNextRoundOrEnd (st : GameState) (players : Array PlayerState)
    (clearedSpaces : Array SpaceState) : GameState :=
  let cleaned := players.map (fun p => { p with newborns := 0, usedWorkshops := [] })
  if st.round >= 14 then
    { st with
      phase := .gameOver
      players := cleaned
      spaces := clearedSpaces }
  else
    let nextRound := st.round + 1
    let spacesWithNewCard :=
      match st.roundDeck[nextRound - 1]? with
      | some cardId => clearedSpaces.push { id := cardId }
      | none        => clearedSpaces
    let replenished := replenishSpaces spacesWithNewCard
    let readyPlayers := cleaned.map (fun p =>
      let p1 := collectScheduledFood nextRound p
      { p1 with availableWorkers := p1.familyMembers })
    { st with
      round := nextRound
      phase := .work st.startPlayer
      players := readyPlayers
      spaces := replenished }

/-- ラウンド終了・帰宅・収穫フェーズ開始（または即次ラウンド遷移） -/
private def finishWorkPhase (st : GameState) : GameState :=
  let clearedSpaces := st.spaces.map (fun sp => { sp with occupant := none })
  if isHarvestRoundNat st.round then
    -- ① 畑収穫を適用し、② 対話的な食料供給フェーズへ遷移する
    let playersAfterFields := st.players.map (fun p =>
      { harvestFields p with usedWorkshops := [] })
    { st with
      phase := .harvestFeeding st.startPlayer
      players := playersAfterFields
      spaces := clearedSpaces }
  else
    startNextRoundOrEnd st st.players clearedSpaces

/-- いつでも食料変換の適用 -/
private def applyFoodConversion (p : PlayerState) (conv : FoodConversion) (count : Nat) :
    Except GameError PlayerState := do
  if count == 0 then
    throw (.invalidOption "conversion count must be at least 1")
  match conv with
  | .rawGrain =>
    if p.supply.grain < count then
      throw (.insufficientResources s!"need {count} grain, have {p.supply.grain}")
    pure { p with supply := { p.supply with
      grain := p.supply.grain - count
      food  := p.supply.food + count } }
  | .rawVegetable =>
    if p.supply.vegetable < count then
      throw (.insufficientResources s!"need {count} vegetable, have {p.supply.vegetable}")
    pure { p with supply := { p.supply with
      vegetable := p.supply.vegetable - count
      food      := p.supply.food + count } }
  | .cook imp item =>
    if !p.majors.contains imp then
      throw (.insufficientResources s!"player does not own {reprStr imp}")
    let some rate := imp.cookRate item
      | throw (.invalidOption s!"{reprStr imp} cannot cook {reprStr item}")
    match item with
    | .vegetable =>
      if p.supply.vegetable < count then
        throw (.insufficientResources s!"need {count} vegetable, have {p.supply.vegetable}")
      pure { p with supply := { p.supply with
        vegetable := p.supply.vegetable - count
        food      := p.supply.food + count * rate } }
    | .sheep =>
      if p.livestock.sheep < count then
        throw (.insufficientResources s!"need {count} sheep, have {p.livestock.sheep}")
      pure { p with
        livestock := { p.livestock with sheep := p.livestock.sheep - count }
        supply := p.supply.add .food (count * rate) }
    | .boar =>
      if p.livestock.boar < count then
        throw (.insufficientResources s!"need {count} boar, have {p.livestock.boar}")
      pure { p with
        livestock := { p.livestock with boar := p.livestock.boar - count }
        supply := p.supply.add .food (count * rate) }
    | .cattle =>
      if p.livestock.cattle < count then
        throw (.insufficientResources s!"need {count} cattle, have {p.livestock.cattle}")
      pure { p with
        livestock := { p.livestock with cattle := p.livestock.cattle - count }
        supply := p.supply.add .food (count * rate) }

/-- 家畜を逃がす処理 -/
private def applyReleaseAnimal (p : PlayerState) (anim : Animal) (count : Nat) :
    Except GameError PlayerState := do
  if count == 0 then
    throw (.invalidOption "release count must be at least 1")
  match anim with
  | .sheep =>
    if p.livestock.sheep < count then
      throw (.insufficientResources "not enough sheep to release")
    pure { p with livestock := { p.livestock with sheep := p.livestock.sheep - count } }
  | .boar =>
    if p.livestock.boar < count then
      throw (.insufficientResources "not enough boar to release")
    pure { p with livestock := { p.livestock with boar := p.livestock.boar - count } }
  | .cattle =>
    if p.livestock.cattle < count then
      throw (.insufficientResources "not enough cattle to release")
    pure { p with livestock := { p.livestock with cattle := p.livestock.cattle - count } }

/-- 収穫フェーズ中の工房食料変換（各収穫・各工房につき1回まで） -/
private def applyWorkshopHarvest (p : PlayerState) (workshop : MajorImprovementId) :
    Except GameError PlayerState := do
  if !p.majors.contains workshop then
    throw (.insufficientResources s!"player does not own {reprStr workshop}")
  if p.usedWorkshops.contains workshop then
    throw (.invalidOption s!"{reprStr workshop} already used in this harvest")
  let some (res, foodGain) := workshop.harvestWorkshopSpec
    | throw (.invalidOption s!"{reprStr workshop} is not a harvest workshop")
  let supAfter ← match res with
    | .wood =>
      if p.supply.wood < 1 then throw (.insufficientResources "need 1 wood for joinery")
      pure { p.supply with wood := p.supply.wood - 1, food := p.supply.food + foodGain }
    | .clay =>
      if p.supply.clay < 1 then throw (.insufficientResources "need 1 clay for pottery")
      pure { p.supply with clay := p.supply.clay - 1, food := p.supply.food + foodGain }
    | .reed =>
      if p.supply.reed < 1 then throw (.insufficientResources "need 1 reed for basketmakersWorkshop")
      pure { p.supply with reed := p.supply.reed - 1, food := p.supply.food + foodGain }
    | _ =>
      throw (.invalidOption "unsupported workshop resource")
  pure { p with supply := supAfter, usedWorkshops := workshop :: p.usedWorkshops }

/-- ステートマシン本体：現在の状態とアクションから次の状態（または違反エラー）を返す純粋関数 -/
def step (st : GameState) (act : Action) : Except GameError GameState :=
  match st.phase with
  | .gameOver => .error .gameAlreadyOver
  | .harvestFeeding expected =>
    match act with
    | .convertToFood player conv count => do
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      let p' ← applyFoodConversion p conv count
      pure { st with players := st.players.set! player.val p' }
    | .releaseAnimal player anim count => do
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      let p' ← applyReleaseAnimal p anim count
      pure { st with players := st.players.set! player.val p' }
    | .useWorkshopHarvest player workshop => do
      if player != expected then
        throw (.notYourTurn expected player)
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      let p' ← applyWorkshopHarvest p workshop
      pure { st with players := st.players.set! player.val p' }
    | .confirmFeeding player => do
      if player != expected then
        throw (.notYourTurn expected player)
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      let players' := st.players.set! player.val (feedPlayer p)
      let nextIdx := (expected.val + 1) % 5
      if nextIdx == st.startPlayer.val then
        -- ③ 全員食料供給完了 → 繁殖フェーズを適用し、次ラウンドまたはゲーム終了へ
        let playersAfterBreed := players'.map breedLivestock
        pure (startNextRoundOrEnd st playersAfterBreed st.spaces)
      else if h : nextIdx < 5 then
        pure { st with players := players', phase := .harvestFeeding ⟨nextIdx, h⟩ }
      else
        throw (.invalidOption "invalid next player index")
    | .placeWorker .. =>
      .error (.invalidOption "cannot place worker during harvestFeeding phase")
  | .work expected =>
    match act with
    | .convertToFood player conv count => do
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      let p' ← applyFoodConversion p conv count
      pure { st with players := st.players.set! player.val p' }
    | .releaseAnimal player anim count => do
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      let p' ← applyReleaseAnimal p anim count
      pure { st with players := st.players.set! player.val p' }
    | .useWorkshopHarvest .. =>
      .error (.invalidOption "workshop harvest conversion is only allowed during harvestFeeding phase")
    | .confirmFeeding .. =>
      .error (.invalidOption "confirmFeeding is only allowed during harvestFeeding phase")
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
      let (pAfter, spAfter, newStartPlayer, newAvailMajors) ← applySpaceEffect st sp p opt
      let pDone := { pAfter with availableWorkers := pAfter.availableWorkers - 1 }
      let spDone := { spAfter with occupant := some player }
      let players' := st.players.set! player.val pDone
      let spaces' := st.spaces.set! spIdx spDone
      let st' := { st with
        players := players'
        spaces := spaces'
        startPlayer := newStartPlayer
        availableMajors := newAvailMajors }
      match findNextWorker players' player with
      | some nextP => pure { st' with phase := .work nextP }
      | none       => pure (finishWorkPhase st')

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
