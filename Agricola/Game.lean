import Agricola.Basic
import Agricola.Farm
import Agricola.Board
import Agricola.Pasture
import Agricola.Scoring
import Agricola.MajorImprovement
import Agricola.Card
import Agricola.Cards

namespace Agricola

open Lean (ToJson FromJson)

/-- プレイヤー個人のゲーム状態 -/
structure PlayerState where
  id                 : PlayerId
  supply             : Supply := {}
  livestock          : Livestock := {}
  farm               : Farm := Farm.initial
  familyMembers      : Nat := 2
  availableWorkers   : Nat := 2
  /-- 今ラウンドに生まれた家族数（そのラウンドの収穫のみ必要食料1、ラウンド終了時に0へリセット） -/
  newborns           : Nat := 0
  stablesInStock     : Nat := 4
  fencesInStock      : Nat := 15
  beggingCards       : Nat := 0
  occupationsCount   : Nat := 0
  /-- 所有している大進歩 -/
  majors             : List MajorImprovementId := []
  /-- 指定ラウンド開始時に受け取る予約食料 `(targetRound, foodAmount)`（井戸・カード用） -/
  scheduledFood      : List (Nat × Nat) := []
  /-- 指定ラウンド開始時に受け取る汎用予約資源 `(targetRound, resource, amount)` -/
  scheduledResources : List (Nat × Resource × Nat) := []
  /-- 現在の収穫フェーズで使用済みの工房リスト -/
  usedWorkshops      : List MajorImprovementId := []
  /-- 非公開：職業・小さい進歩の手札 -/
  handOccupations    : List CardId := []
  handMinors         : List CardId := []
  /-- 公開：プレイ済みの職業・小さい進歩 -/
  playedOccupations  : List CardId := []
  playedMinors       : List CardId := []
  /-- 場に出たカードの動的ランタイム状態（仮想畑・積み資源・回数フラグ等） -/
  cardStates         : List CardRuntimeState := []
  /-- アクション中に確定獲得したボーナス点（レンガ置き場・酒場など） -/
  bonusPointsEarned  : Int := 0
  /-- 非公開：ドラフト中の現在のパックと今巡の選択済みフラグ -/
  draftOccPack       : List CardId := []
  draftMinorPack     : List CardId := []
  draftPicked        : Bool := false
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 指定カードを自分の場にプレイ済みか -/
def PlayerState.hasCard (p : PlayerState) (cid : CardId) : Bool :=
  p.playedOccupations.contains cid || p.playedMinors.contains cid

/-- 収穫時の食料供給に必要な基本食料数（カード補正なし） -/
def PlayerState.requiredFood (p : PlayerState) : Nat :=
  2 * (p.familyMembers - p.newborns) + p.newborns

/-- カード効果（コック No.181 等）を反映した実際の必要食料数 -/
def PlayerState.effectiveRequiredFood (p : PlayerState) : Nat :=
  let adults := p.familyMembers - p.newborns
  if p.hasCard 181 then
    Nat.min adults 2 + p.familyMembers
  else
    2 * adults + p.newborns

/-- カード効果（家畜庭 No.58・角笛 No.29・水飲み場 No.59 等）を反映した家畜収容補正 -/
def PlayerState.capacityMods (p : PlayerState) : CapacityModifiers :=
  { extraAnySlots       := if p.hasCard 58 then 2 else 0
    shepherdPipeActive  := p.hasCard 29
    drinkingTroughCount := if p.hasCard 59 then 1 else 0 }

/-- 食料供給処理（不足分だけ物乞いカードを受け取り、食料を0にする） -/
def feedPlayer (p : PlayerState) : PlayerState :=
  let req := p.effectiveRequiredFood
  if p.supply.food >= req then
    { p with supply := { p.supply with food := p.supply.food - req } }
  else
    let shortage := req - p.supply.food
    { p with
      supply := { p.supply with food := 0 }
      beggingCards := p.beggingCards + shortage }

/-- プレイ済みカードの基本勝利点合計 -/
private def playedCardBasePoints (p : PlayerState) : Int :=
  let occPts := p.playedOccupations.foldl (fun acc cid =>
    match findCardSpec cid with
    | some spec => acc + spec.basePoints
    | none      => acc) 0
  let minorPts := p.playedMinors.foldl (fun acc cid =>
    match findCardSpec cid with
    | some spec => acc + spec.basePoints
    | none      => acc) 0
  occPts + minorPts

/-- プレイ済みカードによるゲーム終了時ボーナス点合計 -/
private def cardEndgameBonus (p : PlayerState) : Int :=
  let halfTimbered :=
    if p.hasCard 21 && !p.hasCard 144 && p.farm.houseType == .stone then
      (p.farm.roomCount : Int)
    else 0
  let manger : Int :=
    if p.hasCard 23 then
      let pastureCells : Nat := p.farm.pastures.foldl (fun acc pi => acc + pi.cells.length) 0
      if pastureCells ≥ 9 then 4
      else if pastureCells == 8 then 3
      else if pastureCells == 7 then 2
      else if pastureCells == 6 then 1
      else 0
    else 0
  let clogs :=
    if p.hasCard 28 then
      match p.farm.houseType with
      | .wood  => 0
      | .clay  => 1
      | .stone => 2
    else 0
  halfTimbered + manger + clogs

/-- プレイヤーの現在盤面から得点サマリーを生成する（大進歩＋職業＋小進歩＋獲得・終了時ボーナス点込み） -/
def PlayerState.scoreSummary (p : PlayerState) : ScoreSummary :=
  let majorPts := p.majors.foldl (fun acc m => acc + m.basePoints) 0
  let cardPts := majorPts + playedCardBasePoints p
  let bonusPts := p.majors.foldl (fun acc m => acc + m.bonusPoints p.supply) 0 + p.bonusPointsEarned + cardEndgameBonus p
  mkScoreSummary p.farm p.supply p.livestock p.familyMembers p.beggingCards cardPts bonusPts

/-- プレイヤーの現在得点を計算する -/
def PlayerState.score (p : PlayerState) : Int :=
  totalScore p.scoreSummary

/-- 公開されているアクションスペース1マスの状態（相乗り占有・スペース上ボーナス食料対応） -/
structure SpaceState where
  id          : ActionSpaceId
  accumulated : Nat := 0
  occupants   : List PlayerId := []
  bonusFood   : Nat := 0
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 割り込み選択（`PendingChoice`）の選択肢 -/
inductive ChoiceOption where
  | pass
  | confirm
  | chooseResource (res : Resource)
  | plowCoord (coord : Coord)
  | buildFreeStableCoord (coord : Coord)
  | buildFreeRoomCoord (coord : Coord)
  | playOccupation (cardId : CardId) (payment : CostPayment := {})
  | takeClayOrPoints (takePoints : Bool)
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 自分または他家のアクションで発生する割り込みプロンプト -/
structure PendingPrompt where
  id          : String
  player      : PlayerId
  sourceCard  : CardId
  description : String
  options     : List ChoiceOption
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- ゲーム進行フェーズ -/
inductive Phase where
  | draft (pickRound : Nat)
  | work (activePlayer : PlayerId)
  | awaitingChoice (prompt : PendingPrompt)
  | harvestFeeding (activePlayer : PlayerId)
  | gameOver
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 5人戦ゲーム全体の状態 -/
structure GameState where
  round                 : Nat
  phase                 : Phase
  startPlayer           : PlayerId
  players               : Array PlayerState
  spaces                : Array SpaceState
  roundDeck             : Array ActionSpaceId
  availableMajors       : List MajorImprovementId := allMajorImprovements
  choiceQueue           : List PendingPrompt := []
  resumeTurnAfterPlayer : Option PlayerId := none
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

/-- 5人戦の初期状態を生成する（カードなし・旧版ルール：スタートプレイヤーは食料2、他は食料3） -/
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

/-- 職業・小さい進歩プールをシャッフルして配布（またはドラフト開始）する5人戦初期化 -/
def GameState.init5pWithCards (occPool minorPool : List CardId) (seed : Nat)
    (useDraft : Bool := true) : GameState :=
  let deck := shuffleRoundDeck seed
  let base := GameState.init5p deck
  let (occShuf, rng1) := shuffleList occPool (nextRand (seed + 101))
  let (minorShuf, _) := shuffleList minorPool rng1
  let perOcc := Nat.min 7 (occShuf.length / 5)
  let perMinor := Nat.min 7 (minorShuf.length / 5)
  let players' := base.players.map fun p =>
    let occHand := (occShuf.drop (p.id.val * perOcc)).take perOcc
    let minHand := (minorShuf.drop (p.id.val * perMinor)).take perMinor
    if useDraft then
      { p with draftOccPack := occHand, draftMinorPack := minHand, draftPicked := false }
    else
      { p with handOccupations := occHand, handMinors := minHand }
  let startPhase := if useDraft && (perOcc > 0 || perMinor > 0) then .draft 1 else .work base.startPlayer
  { base with players := players', phase := startPhase }

/-- 大進歩購入オプション（かまど→調理場アップグレードおよび暖炉の即時パン焼き対応） -/
structure MajorPurchase where
  id            : MajorImprovementId
  upgradeFrom   : Option MajorImprovementId := none
  immediateBake : List (MajorImprovementId × Nat) := []
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 小さい進歩プレイオプション -/
structure MinorPlay where
  cardId  : CardId
  payment : CostPayment := {}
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
  | familyAndMinor (minor : Option MinorPlay := none)
  | playOccupation (cardId : CardId) (payment : CostPayment := {})
  | playMinor (play : MinorPlay)
  | startingPlayer (minor : Option MinorPlay := none)
  | buyMajor (purchase : MajorPurchase)
  | sowAndBake (sows : List (Coord × CropKind)) (bakes : List (MajorImprovementId × Nat)) (sowCards : List CardId := [])
  | plowAndSow (plow : Option Coord) (sows : List (Coord × CropKind)) (sowCards : List CardId := [])
  | renovateAndMajor (purchase : Option MajorPurchase := none)
  | renovateAndMinor (play : MinorPlay)
  | renovateAndFences (fences : List FenceEdge := [])
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- プレイヤーがエンジンに送るアクション -/
inductive Action where
  | draftPick (player : PlayerId) (occupation : CardId) (minor : CardId)
  | placeWorker (player : PlayerId) (space : ActionSpaceId) (opt : PlacementOption := .none)
  | resolveChoice (player : PlayerId) (choice : ChoiceOption)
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

/-- 耕すことのできる空き地座標一覧を返す（`畑 No.11` 等のプロンプト用） -/
private def validPlowCoords (f : Farm) : List Coord :=
  let hasField := f.fieldCount > 0
  allCoords.filter fun c =>
    let cell := f.getCell c
    if cell.tile != .empty || cell.hasStable then false
    else if !hasField then true
    else f.isAdjacentToTile c (fun t => match t with | .field _ => true | _ => false)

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
  if !canAccommodateWithMods p.capacityMods updatedFarm p.livestock then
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

/-- 通常畑への種まき処理（空の畑に小麦→3個 / 野菜→2個を配置） -/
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
        -- じゃがいも掘り (No.32): 野菜を新しく植えた畑にもう1つ追加
        let qty := if acc.hasCard 32 then 3 else 2
        let farm := acc.farm.setCell coord { cell with tile := .field (some (.vegetable, qty)) }
        pure { acc with supply := sup, farm := farm }
    | _ =>
      throw (.invalidFarmTarget "can only sow on an empty field")
  ) p

/-- 資源1つを `Supply` から消費できるか検査して減算する -/
private def deductSingleResource (s : Supply) (r : Resource) (n : Nat) (label : String) :
    Except GameError Supply :=
  match r with
  | .wood =>
    if s.wood < n then .error (.insufficientResources s!"need {n} wood for {label}")
    else .ok { s with wood := s.wood - n }
  | .clay =>
    if s.clay < n then .error (.insufficientResources s!"need {n} clay for {label}")
    else .ok { s with clay := s.clay - n }
  | .reed =>
    if s.reed < n then .error (.insufficientResources s!"need {n} reed for {label}")
    else .ok { s with reed := s.reed - n }
  | .stone =>
    if s.stone < n then .error (.insufficientResources s!"need {n} stone for {label}")
    else .ok { s with stone := s.stone - n }
  | .food =>
    if s.food < n then .error (.insufficientResources s!"need {n} food for {label}")
    else .ok { s with food := s.food - n }
  | .grain =>
    if s.grain < n then .error (.insufficientResources s!"need {n} grain for {label}")
    else .ok { s with grain := s.grain - n }
  | .vegetable =>
    if s.vegetable < n then .error (.insufficientResources s!"need {n} vegetable for {label}")
    else .ok { s with vegetable := s.vegetable - n }

/-- 仮想畑スロットリストの先頭の空きスロット1つに種をまく -/
private def sowOneVirtualSlot (bonusVeg : Nat) : List VirtualFieldSlot → Except GameError (List VirtualFieldSlot × Resource)
  | [] => .error (.invalidFarmTarget "no empty virtual field slot on card")
  | slot :: rest =>
    if slot.remaining == 0 then
      let amt := if slot.seed == .vegetable then slot.yieldAmount + bonusVeg else slot.yieldAmount
      .ok ({ slot with remaining := amt } :: rest, slot.seed)
    else
      do
        let (rest', seed) ← sowOneVirtualSlot bonusVeg rest
        pure (slot :: rest', seed)

/-- カード上の仮想畑（マメ畑 No.18 等）へ種をまく -/
private def sowVirtualFields (p : PlayerState) (sowCards : List CardId) :
    Except GameError PlayerState :=
  sowCards.foldlM (fun acc cid => do
    if !acc.hasCard cid then
      throw (.insufficientResources s!"player does not have card {cid} in play")
    let some csIdx := acc.cardStates.findIdx? (fun cs => cs.cardId == cid)
      | throw (.invalidFarmTarget s!"card {cid} has no virtual fields")
    let some cs := acc.cardStates[csIdx]?
      | throw (.invalidFarmTarget s!"card {cid} has no virtual fields")
    let bonusVeg := if acc.hasCard 32 then 1 else 0
    let (vfields', seed) ← sowOneVirtualSlot bonusVeg cs.virtualFields
    let sup' ← deductSingleResource acc.supply seed 1 s!"sowing card {cid}"
    let cs' := { cs with virtualFields := vfields' }
    let cardStates' := acc.cardStates.set csIdx cs'
    pure { acc with supply := sup', cardStates := cardStates' }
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

/-- 作物指定で通常畑＋仮想畑の植え付け済み数を数える -/
private def countPlantedFields (p : PlayerState) (filter : Option CropKind) : Nat :=
  let farmCnt := p.farm.cells.foldl (fun acc cell =>
    match cell.tile, filter with
    | .field (some (_, n)), none        => if n > 0 then acc + 1 else acc
    | .field (some (c, n)), some target => if c == target && n > 0 then acc + 1 else acc
    | _, _                              => acc) 0
  let virtualCnt := p.cardStates.foldl (fun acc cs =>
    acc + cs.virtualFields.foldl (fun a vf =>
      if vf.remaining == 0 then a
      else
        match filter, vf.seed with
        | none, _                  => a + 1
        | some .grain, .grain      => a + 1
        | some .vegetable, .vegetable => a + 1
        | _, _                     => a) 0) 0
  farmCnt + virtualCnt

/-- カード前提条件 DSL の評価 -/
private def checkPrereq (st : GameState) (p : PlayerState) : CardPrereq → Except GameError Unit
  | .none => pure ()
  | .occupationsAtLeast n =>
    if p.playedOccupations.length >= n then pure ()
    else .error (.insufficientResources s!"need at least {n} played occupations")
  | .noOccupations =>
    if p.playedOccupations.isEmpty then pure ()
    else .error (.invalidOption "requires no played occupations")
  | .improvementsAtLeast n =>
    if p.majors.length + p.playedMinors.length >= n then pure ()
    else .error (.insufficientResources s!"need at least {n} played improvements")
  | .sheepAtLeast n =>
    if p.livestock.sheep >= n then pure ()
    else .error (.insufficientResources s!"need at least {n} sheep")
  | .cattleAtLeast n =>
    if p.livestock.cattle >= n then pure ()
    else .error (.insufficientResources s!"need at least {n} cattle")
  | .totalLivestockAtLeast n =>
    if p.livestock.sheep + p.livestock.boar + p.livestock.cattle >= n then pure ()
    else .error (.insufficientResources s!"need at least {n} total livestock")
  | .grainFieldsAtLeast n =>
    if countPlantedFields p (some .grain) >= n then pure ()
    else .error (.insufficientResources s!"need at least {n} grain fields")
  | .vegFieldsAtLeast n =>
    if countPlantedFields p (some .vegetable) >= n then pure ()
    else .error (.insufficientResources s!"need at least {n} vegetable fields")
  | .plantedFieldsAtLeast n =>
    if countPlantedFields p none >= n then pure ()
    else .error (.insufficientResources s!"need at least {n} planted fields")
  | .ownsBakingOven =>
    let hasMajor := p.majors.any (fun m => m.bakeSpec.isSome)
    let hasMinor := p.playedMinors.any fun cid =>
      match findCardSpec cid with
      | some spec => spec.bakeSpec.isSome
      | none      => false
    if hasMajor || hasMinor then pure ()
    else .error (.insufficientResources "requires a baking improvement")
  | .houseTypeIs ht =>
    if p.farm.houseType == ht then pure ()
    else .error (.invalidOption s!"house type must be {reprStr ht}")
  | .otherPlayerOccupationsUnder n =>
    let ok := st.players.any (fun opp => opp.id != p.id && opp.playedOccupations.length < n)
    if ok then pure ()
    else .error (.invalidOption s!"requires another player with fewer than {n} occupations")
  | .maxRound r =>
    if st.round <= r then pure ()
    else .error (.invalidOption s!"can only be played through round {r}")
  | .all conds =>
    let rec go : List CardPrereq → Except GameError Unit
      | [] => pure ()
      | c :: cs => do
        checkPrereq st p c
        go cs
    go conds

/-- カードコスト DSL の支払い処理 -/
private def payCardCost (cost : CardCost) (p : PlayerState) (avail : List MajorImprovementId)
    (branches : List Bool) (payment : CostPayment) (label : String) :
    Except GameError (PlayerState × List MajorImprovementId × List Bool) :=
  match cost with
  | .free => .ok (p, avail, branches)
  | .supply s => do
    let sup' ← paySupply p.supply s label
    pure ({ p with supply := sup' }, avail, branches)
  | .livestock anim cnt =>
    match anim with
    | .sheep =>
      if p.livestock.sheep < cnt then .error (.insufficientResources s!"need {cnt} sheep for {label}")
      else .ok ({ p with livestock := { p.livestock with sheep := p.livestock.sheep - cnt } }, avail, branches)
    | .boar =>
      if p.livestock.boar < cnt then .error (.insufficientResources s!"need {cnt} boar for {label}")
      else .ok ({ p with livestock := { p.livestock with boar := p.livestock.boar - cnt } }, avail, branches)
    | .cattle =>
      if p.livestock.cattle < cnt then .error (.insufficientResources s!"need {cnt} cattle for {label}")
      else .ok ({ p with livestock := { p.livestock with cattle := p.livestock.cattle - cnt } }, avail, branches)
  | .returnFireplace =>
    match payment.returnedMajor with
    | some fp =>
      if fp.isFireplace && p.majors.contains fp then
        .ok ({ p with majors := p.majors.erase fp }, fp :: avail, branches)
      else .error (.invalidOption s!"must return an owned Fireplace for {label}")
    | none =>
      match p.majors.find? (·.isFireplace) with
      | some fp => .ok ({ p with majors := p.majors.erase fp }, fp :: avail, branches)
      | none    => .error (.insufficientResources s!"need a Fireplace to return for {label}")
  | .returnCookingHearth =>
    match payment.returnedMajor with
    | some ch =>
      if ch.isCookingHearth && p.majors.contains ch then
        .ok ({ p with majors := p.majors.erase ch }, ch :: avail, branches)
      else .error (.invalidOption s!"must return an owned Cooking Hearth for {label}")
    | none =>
      match p.majors.find? (·.isCookingHearth) with
      | some ch => .ok ({ p with majors := p.majors.erase ch }, ch :: avail, branches)
      | none    => .error (.insufficientResources s!"need a Cooking Hearth to return for {label}")
  | .returnOven =>
    match payment.returnedMajor with
    | some ov =>
      if ov.grantsImmediateBake && p.majors.contains ov then
        .ok ({ p with majors := p.majors.erase ov }, ov :: avail, branches)
      else .error (.invalidOption s!"must return an owned Oven for {label}")
    | none =>
      match p.majors.find? (·.grantsImmediateBake) with
      | some ov => .ok ({ p with majors := p.majors.erase ov }, ov :: avail, branches)
      | none    => .error (.insufficientResources s!"need an Oven to return for {label}")
  | .returnMajor mid =>
    if p.majors.contains mid then
      .ok ({ p with majors := p.majors.erase mid }, mid :: avail, branches)
    else .error (.insufficientResources s!"need {reprStr mid} to return for {label}")
  | .sacrificeImprovements cnt => do
    if payment.sacrificed.length != cnt then
      throw (.invalidOption s!"must sacrifice {cnt} improvements for {label}")
    let (p', avail') ← payment.sacrificed.foldlM (fun (accP, accAv) ref =>
      match ref with
      | .major mid =>
        if accP.majors.contains mid then
          pure ({ accP with majors := accP.majors.erase mid }, mid :: accAv)
        else throw (.insufficientResources s!"player does not own {reprStr mid}")
      | .card cid =>
        if accP.playedMinors.contains cid then
          pure ({ accP with
            playedMinors := accP.playedMinors.erase cid
            cardStates := accP.cardStates.filter (fun cs => cs.cardId != cid) }, accAv)
        else throw (.insufficientResources s!"player does not have minor {cid} in play")
    ) (p, avail)
    pure (p', avail', branches)
  | .either a b =>
    match branches with
    | false :: rest => payCardCost a p avail rest payment label
    | true  :: rest => payCardCost b p avail rest payment label
    | []            => payCardCost a p avail [] payment label
  | .both a b => do
    let (p1, av1, br1) ← payCardCost a p avail branches payment label
    payCardCost b p1 av1 br1 payment label

/-- カードの初期ランタイム状態を生成（必要な場合のみ） -/
private def initCardRuntime? (spec : CardSpec) : Option CardRuntimeState :=
  if spec.initialVirtualFields.isEmpty && spec.initialResourceStack.isEmpty then
    none
  else
    some {
      cardId := spec.id
      virtualFields := spec.initialVirtualFields
      resourceStack := spec.initialResourceStack
    }

/-- 職業カードをプレイする -/
private def playOccupationAction (st : GameState) (p : PlayerState) (cardId : CardId)
    (extraFoodCost : Nat) (payment : CostPayment) :
    Except GameError (PlayerState × List MajorImprovementId) := do
  if !p.handOccupations.contains cardId then
    throw (.insufficientResources s!"occupation {cardId} is not in hand")
  let some spec := findCardSpec cardId
    | throw (.invalidOption s!"unknown occupation card {cardId}")
  if spec.kind != .occupation then
    throw (.invalidOption s!"card {cardId} is not an occupation")
  checkPrereq st p spec.prereq
  let supAfterFee ← paySupply p.supply { food := extraFoodCost } s!"occupation {spec.nameJa}"
  let pFee := { p with supply := supAfterFee }
  let (pPaid, avail', _) ← payCardCost spec.cost pFee st.availableMajors payment.branchChoices payment spec.nameJa
  let cs' := match initCardRuntime? spec with
    | some rt => rt :: pPaid.cardStates
    | none    => pPaid.cardStates
  let pDone := { pPaid with
    handOccupations   := pPaid.handOccupations.erase cardId
    playedOccupations := cardId :: pPaid.playedOccupations
    occupationsCount  := pPaid.occupationsCount + 1
    cardStates        := cs' }
  pure (pDone, avail')

/-- 小さい進歩カードをプレイする（左隣渡し・動的アクションスペース生成・即座プロンプト対応） -/
private def playMinorAction (st : GameState) (p : PlayerState) (mp : MinorPlay) :
    Except GameError (PlayerState × Option (PlayerId × CardId) × List MajorImprovementId × List SpaceState × List PendingPrompt) := do
  if !p.handMinors.contains mp.cardId then
    throw (.insufficientResources s!"minor improvement {mp.cardId} is not in hand")
  let some spec := findCardSpec mp.cardId
    | throw (.invalidOption s!"unknown minor improvement card {mp.cardId}")
  if spec.kind != .minorImprovement then
    throw (.invalidOption s!"card {mp.cardId} is not a minor improvement")
  checkPrereq st p spec.prereq
  let (pPaid, avail', _) ← payCardCost spec.cost p st.availableMajors mp.payment.branchChoices mp.payment spec.nameJa
  let pRemoved := { pPaid with handMinors := pPaid.handMinors.erase mp.cardId }
  let (pBase, passLeftOpt) :=
    if spec.passLeft then
      let leftIdx := (p.id.val + 1) % 5
      let leftPid : PlayerId := ⟨leftIdx, Nat.mod_lt _ (by decide)⟩
      (pRemoved, some (leftPid, mp.cardId))
    else
      let cs' := match initCardRuntime? spec with
        | some rt => rt :: pRemoved.cardStates
        | none    => pRemoved.cardStates
      ({ pRemoved with
        playedMinors := mp.cardId :: pRemoved.playedMinors
        cardStates   := cs' }, none)
  -- プレイ時即座の資源・家畜獲得および未来ラウンド予約効果
  let allFutureRounds := ((List.range 14).map (· + 1)).filter (· > st.round)
  let pAfter :=
    match mp.cardId with
    | 24 =>
      { pBase with scheduledFood := pBase.scheduledFood ++ allFutureRounds.map (fun r => (r, 2)) }
    | 31 =>
      let oddFuture := allFutureRounds.filter (fun r => r % 2 == 1)
      { pBase with scheduledFood := pBase.scheduledFood ++ oddFuture.map (fun r => (r, 1)) }
    | 39 =>
      { pBase with supply := pBase.supply.add .vegetable 1 }
    | 43 =>
      let rs := ([8, 9, 10, 11, 12, 13, 14] : List Nat).filter (· > st.round)
      { pBase with scheduledFood := pBase.scheduledFood ++ rs.map (fun r => (r, 1)) }
    | 45 =>
      let evenFuture := allFutureRounds.filter (fun r => r % 2 == 0)
      { pBase with scheduledResources := pBase.scheduledResources ++ evenFuture.map (fun r => (r, .wood, 1)) }
    | 46 =>
      let rs := ([5, 8, 11, 14] : List Nat).filter (· > st.round)
      { pBase with scheduledResources := pBase.scheduledResources ++ rs.map (fun r => (r, .grain, 1)) }
    | 48 =>
      let rs := ([1, 2, 3].map (st.round + ·)).filter (· ≤ 14)
      { pBase with scheduledResources := pBase.scheduledResources ++ rs.map (fun r => (r, .reed, 1)) }
    | 57 =>
      let rs := ([10, 11, 12, 13, 14] : List Nat).filter (· > st.round)
      { pBase with scheduledFood := pBase.scheduledFood ++ rs.map (fun r => (r, 1)) }
    | 60 =>
      let l' := accommodateUpToWithMods pBase.capacityMods pBase.farm pBase.livestock .cattle 1
      { pBase with livestock := l' }
    | _ => pBase
  let newSpaces : List SpaceState :=
    if spec.createsActionSpace then
      [{ id := .cardSpace spec.id p.id }]
    else []
  let prompts : List PendingPrompt :=
    match mp.cardId with
    | 11 =>
      let targets := validPlowCoords pAfter.farm
      [{ id := "field-11-plow"
         player := p.id
         sourceCard := 11
         description := "畑 (No.11): 最大1つ耕す（またはパス）"
         options := .pass :: targets.map .plowCoord }]
    | 16 =>
      [{ id := "building-material-16"
         player := p.id
         sourceCard := 16
         description := "建築資材 (No.16): 木材1 または レンガ1 を選ぶ"
         options := [.chooseResource .wood, .chooseResource .clay] }]
    | 42 =>
      [{ id := "helpful-neighbors-42"
         player := p.id
         sourceCard := 42
         description := "親切な隣人 (No.42): 石材1 または 葦1 を選ぶ"
         options := [.chooseResource .stone, .chooseResource .reed] }]
    | 52 =>
      let coords := allCoords.filter fun c =>
        let cell := pAfter.farm.getCell c
        match cell.tile with
        | .room    => false
        | .field _ => false
        | _        => !cell.hasStable
      if pAfter.stablesInStock > 0 && !coords.isEmpty then
        [{ id := "free-stable-52"
           player := p.id
           sourceCard := 52
           description := "厩 (No.52): 無料の厩配置マスを選ぶ（またはパス）"
           options := .pass :: coords.map .buildFreeStableCoord }]
      else []
    | 55 =>
      let coords := allCoords.filter fun c =>
        let cell := pAfter.farm.getCell c
        cell.tile == .empty && !cell.hasStable && pAfter.farm.isAdjacentToTile c (· == .room)
      if !coords.isEmpty then
        [{ id := "stone-house-ext-55"
           player := p.id
           sourceCard := 55
           description := "石の家増築 (No.55): 増築するマスを選ぶ"
           options := coords.map .buildFreeRoomCoord }]
      else []
    | _ => []
  pure (pAfter, passLeftOpt, avail', newSpaces, prompts)

/-- 左隣渡し結果をプレイヤー配列に反映する -/
private def applyPassLeft (players : Array PlayerState) (passOpt : Option (PlayerId × CardId)) :
    Array PlayerState :=
  match passOpt with
  | none => players
  | some (target, cid) =>
    players.modify target.val (fun tp => { tp with handMinors := cid :: tp.handMinors })

/-- 増築・家族成長スペースか判定（家長 No.159 の相乗り対象） -/
private def isRoomOrFamilyAction (space : ActionSpaceId) (opt : PlacementOption) : Bool :=
  match space, opt with
  | .buildRoomsOrStables, _ => true
  | .roundFamilyGrowth, _ => true
  | .roundFamilyNoRoom, _ => true
  | .build1RoomOrTravelingPlayers, .build1RoomOrFood (some _) => true
  | .occupationOrFamilyFromR5, .familyGrowth => true
  | .occupationOrFamilyFromR5, .familyAndMinor _ => true
  | _, _ => false

/-- 占有済みスペースへの相乗り可否を判定する -/
private def canShareSpace (p : PlayerState) (sp : SpaceState) (opt : PlacementOption) : Bool :=
  !sp.occupants.contains p.id && p.hasCard 159 && isRoomOrFamilyAction sp.id opt

/-- 小劇場アクション後の他家割り込みフック（人形使い No.249 等） -/
private def collectTravelingPlayersPrompts (players : Array PlayerState) (actor : PlayerId) :
    List PendingPrompt :=
  players.toList.filterMap fun opp =>
    if opp.id != actor && opp.hasCard 249 && opp.supply.food ≥ 1 && !opp.handOccupations.isEmpty then
      some {
        id := s!"puppeteer-249-p{opp.id.val}"
        player := opp.id
        sourceCard := 249
        description := "人形使い (No.249): 食料1を払って手札の職業1枚を出す（またはパス）"
        options := .pass :: opp.handOccupations.map (fun cid => .playOccupation cid)
      }
    else
      none

/-- アクションスペース実行後のカードフック結果 -/
structure EffectResult where
  player          : PlayerState
  space           : SpaceState
  startPlayer     : PlayerId
  availableMajors : List MajorImprovementId
  passLeft        : Option (PlayerId × CardId) := none
  addedSpaces     : List SpaceState := []
  prompts         : List PendingPrompt := []
  otherFoodGift   : Option (PlayerId × Nat) := none

/-- アクションスペース固有の効果を適用する -/
private def applySpaceEffect (st : GameState) (sp : SpaceState) (p : PlayerState)
    (opt : PlacementOption) : Except GameError EffectResult := do
  -- スペース上のボーナス食料（職場長 No.308 等）を先に回収
  let p := if sp.bonusFood > 0 then { p with supply := p.supply.add .food sp.bonusFood } else p
  let sp := { sp with bonusFood := 0 }
  let mkRes (p' : PlayerState) (sp' : SpaceState := sp) (spId : PlayerId := st.startPlayer)
      (av : List MajorImprovementId := st.availableMajors) : EffectResult :=
    { player := p', space := sp', startPlayer := spId, availableMajors := av }
  match sp.id with
  | .wood3 | .wood4 =>
    pure (mkRes { p with supply := p.supply.add .wood sp.accumulated } { sp with accumulated := 0 })
  | .clay1 | .clay3 =>
    pure (mkRes { p with supply := p.supply.add .clay sp.accumulated } { sp with accumulated := 0 })
  | .reed1 =>
    pure (mkRes { p with supply := p.supply.add .reed sp.accumulated } { sp with accumulated := 0 })
  | .fishing =>
    let p1 := { p with supply := p.supply.add .food sp.accumulated }
    let p2 := if p1.hasCard 12 then
      { p1 with supply := p1.supply.add .food (if st.round >= 8 then 2 else 1) }
    else p1
    let p3 := if p2.hasCard 30 then
      { p2 with supply := p2.supply.add .food 1 |>.add .reed 1 }
    else p2
    let prompts := if p3.hasCard 22 then
      [{ id := "raft-22"
         player := p3.id
         sourceCard := 22
         description := "いかだ (No.22): 食料1 または 葦1 を選ぶ"
         options := [.chooseResource .food, .chooseResource .reed] }]
    else []
    pure { mkRes p3 { sp with accumulated := 0 } with prompts := prompts }
  | .roundStone1 | .roundStone2 =>
    let p1 := { p with supply := p.supply.add .stone sp.accumulated }
    let p2 := if p1.hasCard 56 then { p1 with supply := p1.supply.add .stone 1 } else p1
    pure (mkRes p2 { sp with accumulated := 0 })
  | .reedStoneWood =>
    let s := p.supply.add .reed sp.accumulated |>.add .stone 1 |>.add .wood 1
    pure (mkRes { p with supply := s } { sp with accumulated := 0 })
  | .roundSheep =>
    let l' := accommodateUpToWithMods p.capacityMods p.farm p.livestock .sheep sp.accumulated
    pure (mkRes { p with livestock := l' } { sp with accumulated := 0 })
  | .roundBoar =>
    let l' := accommodateUpToWithMods p.capacityMods p.farm p.livestock .boar sp.accumulated
    pure (mkRes { p with livestock := l' } { sp with accumulated := 0 })
  | .roundCattle =>
    let l' := accommodateUpToWithMods p.capacityMods p.farm p.livestock .cattle sp.accumulated
    pure (mkRes { p with livestock := l' } { sp with accumulated := 0 })
  | .dayLaborer =>
    let p1 := { p with supply := p.supply.add .food 2 }
    -- 石切り場 (No.54): 日雇い労働者のたび追加で石材3
    let p2 := if p1.hasCard 54 then { p1 with supply := p1.supply.add .stone 3 } else p1
    -- 季節労働者 (No.202): R1-5 は小麦1自動、R6+ は小麦1/野菜1の選択
    let (p3, prompts) :=
      if p2.hasCard 202 then
        if st.round < 6 then
          ({ p2 with supply := p2.supply.add .grain 1 }, [])
        else
          (p2, [{
            id := "seasonal-worker-202"
            player := p2.id
            sourceCard := 202
            description := "季節労働者 (No.202): 小麦1 または 野菜1 を選ぶ"
            options := [.chooseResource .grain, .chooseResource .vegetable]
          }])
      else (p2, [])
    pure { mkRes p3 with prompts := prompts }
  | .take1Grain =>
    let p1 := { p with supply := p.supply.add .grain 1 }
    let p2 := if p1.hasCard 35 then { p1 with supply := p1.supply.add .grain 1 } else p1
    pure (mkRes p2)
  | .roundVegetable =>
    pure (mkRes { p with supply := p.supply.add .vegetable 1 })
  | .startingPlayerAndMinor =>
    match opt with
    | .none | .startingPlayer none =>
      pure (mkRes p sp p.id)
    | .startingPlayer (some mp) | .playMinor mp =>
      let (p', passLeft, av', addedSpaces, prompts) ← playMinorAction st p mp
      pure { player := p', space := sp, startPlayer := p.id, availableMajors := av',
             passLeft := passLeft, addedSpaces := addedSpaces, prompts := prompts }
    | _ =>
      throw (.invalidOption "startingPlayerAndMinor requires none, startingPlayer, or playMinor option")
  | .occupationBasic =>
    match opt with
    | .playOccupation cid payment =>
      let fee := if p.occupationsCount == 0 then 0 else 1
      let (p', av') ← playOccupationAction st p cid fee payment
      pure (mkRes p' sp st.startPlayer av')
    | _ =>
      throw (.invalidOption "occupationBasic requires playOccupation option")
  | .animalMarket5p =>
    match opt with
    | .animalMarket .sheep =>
      let l' := accommodateUpToWithMods p.capacityMods p.farm p.livestock .sheep 1
      pure (mkRes { p with livestock := l', supply := p.supply.add .food 1 })
    | .animalMarket .boar =>
      let l' := accommodateUpToWithMods p.capacityMods p.farm p.livestock .boar 1
      pure (mkRes { p with livestock := l' })
    | .animalMarket .cattle =>
      if p.supply.food < 1 then
        throw (.insufficientResources "need 1 food for cattle at 5p animal market")
      let l' := accommodateUpToWithMods p.capacityMods p.farm p.livestock .cattle 1
      pure (mkRes { p with supply := { p.supply with food := p.supply.food - 1 }, livestock := l' })
    | _ =>
      throw (.invalidOption "animalMarket5p requires animalMarket option")
  | .plow1Field =>
    match opt with
    | .plowField c =>
      let p' ← plowSingleField p c
      pure (mkRes p')
    | _ =>
      throw (.invalidOption "plow1Field requires plowField(coord) option")
  | .buildRoomsOrStables =>
    match opt with
    | .buildRoomsAndStables rooms stables =>
      if rooms.isEmpty && stables.isEmpty then
        throw (.invalidOption "must build at least one room or stable")
      let p1 ← rooms.foldlM buildSingleRoom p
      let p2 ← stables.foldlM buildSingleStable p1
      pure (mkRes p2)
    | _ =>
      throw (.invalidOption "buildRoomsOrStables requires buildRoomsAndStables option")
  | .build1RoomOrTravelingPlayers =>
    match opt with
    | .none | .build1RoomOrFood none =>
      let p' := { p with supply := p.supply.add .food sp.accumulated }
      let prompts := collectTravelingPlayersPrompts st.players p.id
      pure { mkRes p' { sp with accumulated := 0 } with prompts := prompts }
    | .build1RoomOrFood (some c) =>
      let p' ← buildSingleRoom p c
      pure (mkRes p')
    | _ =>
      throw (.invalidOption "build1RoomOrTravelingPlayers requires none or build1RoomOrFood option")
  | .roundFamilyGrowth =>
    match opt with
    | .none | .familyGrowth | .familyAndMinor none =>
      let p' ← growFamily p true
      pure (mkRes p')
    | .familyAndMinor (some mp) =>
      let p1 ← growFamily p true
      let (p2, passLeft, av', addedSpaces, prompts) ← playMinorAction st p1 mp
      pure { player := p2, space := sp, startPlayer := st.startPlayer, availableMajors := av',
             passLeft := passLeft, addedSpaces := addedSpaces, prompts := prompts }
    | _ =>
      throw (.invalidOption "roundFamilyGrowth requires none, familyGrowth, or familyAndMinor option")
  | .roundFamilyNoRoom =>
    match opt with
    | .none | .familyGrowth | .familyAndMinor none =>
      let p' ← growFamily p false
      pure (mkRes p')
    | .familyAndMinor (some mp) =>
      let p1 ← growFamily p false
      let (p2, passLeft, av', addedSpaces, prompts) ← playMinorAction st p1 mp
      pure { player := p2, space := sp, startPlayer := st.startPlayer, availableMajors := av',
             passLeft := passLeft, addedSpaces := addedSpaces, prompts := prompts }
    | _ =>
      throw (.invalidOption "roundFamilyNoRoom requires none, familyGrowth, or familyAndMinor option")
  | .occupationOrFamilyFromR5 =>
    match opt with
    | .familyGrowth | .familyAndMinor none =>
      if st.round < 5 then
        throw (.roundRequirementNotMet sp.id 5 st.round)
      let p' ← growFamily p true
      pure (mkRes p')
    | .familyAndMinor (some mp) =>
      if st.round < 5 then
        throw (.roundRequirementNotMet sp.id 5 st.round)
      let p1 ← growFamily p true
      let (p2, passLeft, av', addedSpaces, prompts) ← playMinorAction st p1 mp
      pure { player := p2, space := sp, startPlayer := st.startPlayer, availableMajors := av',
             passLeft := passLeft, addedSpaces := addedSpaces, prompts := prompts }
    | .playOccupation cid payment =>
      let fee := if p.occupationsCount < 2 then 1 else 2
      let (p', av') ← playOccupationAction st p cid fee payment
      pure (mkRes p' sp st.startPlayer av')
    | _ =>
      throw (.invalidOption "occupationOrFamilyFromR5 requires playOccupation or familyGrowth option")
  | .roundFences =>
    match opt with
    | .buildFences edges =>
      let p' ← buildFencesAction p edges
      pure (mkRes p')
    | _ =>
      throw (.invalidOption "roundFences requires buildFences(edges) option")
  | .roundMajorOrMinor =>
    match opt with
    | .buyMajor mp =>
      let (p', av') ← buyMajorAction st.round st.availableMajors p mp
      pure (mkRes p' sp st.startPlayer av')
    | .playMinor mp =>
      let (p', passLeft, av', addedSpaces, prompts) ← playMinorAction st p mp
      pure { player := p', space := sp, startPlayer := st.startPlayer, availableMajors := av',
             passLeft := passLeft, addedSpaces := addedSpaces, prompts := prompts }
    | _ =>
      throw (.invalidOption "roundMajorOrMinor requires buyMajor or playMinor option")
  | .roundSowAndBake =>
    match opt with
    | .sowAndBake sows bakes sowCards =>
      if sows.isEmpty && bakes.isEmpty && sowCards.isEmpty then
        throw (.invalidOption "sowAndBake requires at least one sow, bake, or virtual sow")
      let p1 ← sowFields p sows
      let p2 ← sowVirtualFields p1 sowCards
      let p3 ← bakeBread p2 bakes
      pure (mkRes p3)
    | _ =>
      throw (.invalidOption "roundSowAndBake requires sowAndBake option")
  | .roundPlowAndSow =>
    match opt with
    | .plowAndSow optPlow sows sowCards =>
      if optPlow.isNone && sows.isEmpty && sowCards.isEmpty then
        throw (.invalidOption "plowAndSow requires a plow or at least one sow")
      let p1 ← match optPlow with
        | some c => plowSingleField p c
        | none   => pure p
      let p2 ← sowFields p1 sows
      let p3 ← sowVirtualFields p2 sowCards
      pure (mkRes p3)
    | _ =>
      throw (.invalidOption "roundPlowAndSow requires plowAndSow option")
  | .roundRenovation1 =>
    match opt with
    | .none =>
      let p' ← renovateHouse p
      pure (mkRes p')
    | .renovateAndMajor optMp =>
      let p1 ← renovateHouse p
      match optMp with
      | none    => pure (mkRes p1)
      | some mp =>
        let (p2, av') ← buyMajorAction st.round st.availableMajors p1 mp
        pure (mkRes p2 sp st.startPlayer av')
    | .renovateAndMinor mp =>
      let p1 ← renovateHouse p
      let (p2, passLeft, av', addedSpaces, prompts) ← playMinorAction st p1 mp
      pure { player := p2, space := sp, startPlayer := st.startPlayer, availableMajors := av',
             passLeft := passLeft, addedSpaces := addedSpaces, prompts := prompts }
    | _ =>
      throw (.invalidOption "roundRenovation1 requires none, renovateAndMajor, or renovateAndMinor option")
  | .roundRenovation2 =>
    match opt with
    | .none =>
      let p' ← renovateHouse p
      pure (mkRes p')
    | .renovateAndFences edges =>
      let p1 ← renovateHouse p
      let p2 ← if edges.isEmpty then pure p1 else buildFencesAction p1 edges
      pure (mkRes p2)
    | _ =>
      throw (.invalidOption "roundRenovation2 requires none or renovateAndFences option")
  | .cardSpace 337 owner =>
    if p.id == owner then
      pure { mkRes p with prompts := [{
        id := "clay-deposit-337-owner"
        player := owner
        sourceCard := 337
        description := "レンガ置き場 (No.337): レンガ5 または ボーナス2点 を選ぶ"
        options := [.takeClayOrPoints false, .takeClayOrPoints true]
      }] }
    else
      if p.supply.food < 1 then
        throw (.insufficientResources "need 1 food to pay owner of Clay Deposit")
      let p' := { p with supply := { p.supply with food := p.supply.food - 1 } |>.add .clay 5 }
      pure { mkRes p' with otherFoodGift := some (owner, 1) }
  | .cardSpace cid _ =>
    throw (.unimplementedSpace (.cardSpace cid p.id))

/-- プレイヤーの畑（通常畑＋カード上仮想畑）を収穫する -/
private def harvestFields (p : PlayerState) : PlayerState :=
  let (cells', supply1) := p.farm.cells.foldl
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
  let (cardStates', supply2) := p.cardStates.foldl
    (fun (accCs, accSup) cs =>
      let (vfs', sup') := cs.virtualFields.foldl
        (fun (accVf, s) vf =>
          if vf.remaining > 0 then
            (accVf ++ [{ vf with remaining := vf.remaining - 1 }], s.add vf.seed 1)
          else
            (accVf ++ [vf], s))
        ([], accSup)
      (accCs ++ [{ cs with virtualFields := vfs' }], sup'))
    ([], supply1)
  let supply3 :=
    let s1 := if p.hasCard 51 then
      if p.livestock.sheep ≥ 5 then supply2.add .food 2
      else if p.livestock.sheep ≥ 3 then supply2.add .food 1
      else supply2
    else supply2
    if p.hasCard 53 then
      s1.add .food (p.livestock.sheep / 3 + p.livestock.cattle / 2)
    else s1
  { p with farm := { p.farm with cells := cells' }, supply := supply3, cardStates := cardStates' }

/-- 家畜繁殖（各種類2頭以上かつカード補正込みで収容可能な空き枠がある場合に+1頭） -/
private def breedLivestock (p : PlayerState) : PlayerState :=
  let mods := p.capacityMods
  let cur := p.livestock
  let cur := if cur.cattle >= 2 then accommodateUpToWithMods mods p.farm cur .cattle 1 else cur
  let cur := if cur.boar   >= 2 then accommodateUpToWithMods mods p.farm cur .boar   1 else cur
  let cur := if cur.sheep  >= 2 then accommodateUpToWithMods mods p.farm cur .sheep  1 else cur
  { p with livestock := cur }

/-- 指定ラウンドの予約食料（井戸など）および汎用予約資源をプレイヤーへ配布する -/
private def collectScheduled (targetRound : Nat) (p : PlayerState) : PlayerState :=
  let (dueFood, remFood) := p.scheduledFood.partition (fun (r, _) => r == targetRound)
  let foodGained := dueFood.foldl (fun acc (_, amt) => acc + amt) 0
  let (dueRes, remRes) := p.scheduledResources.partition (fun (r, _, _) => r == targetRound)
  let sup1 := p.supply.add .food foodGained
  let sup2 := dueRes.foldl (fun s (_, res, amt) => s.add res amt) sup1
  { p with
    supply := sup2
    scheduledFood := remFood
    scheduledResources := remRes }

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
      spaces := clearedSpaces
      choiceQueue := []
      resumeTurnAfterPlayer := none }
  else
    let nextRound := st.round + 1
    let spacesWithNewCard :=
      match st.roundDeck[nextRound - 1]? with
      | some cardId => clearedSpaces.push { id := cardId }
      | none        => clearedSpaces
    let replenished := replenishSpaces spacesWithNewCard
    let readyPlayers := cleaned.map (fun p =>
      let p1 := collectScheduled nextRound p
      { p1 with availableWorkers := p1.familyMembers })
    { st with
      round := nextRound
      phase := .work st.startPlayer
      players := readyPlayers
      spaces := replenished
      choiceQueue := []
      resumeTurnAfterPlayer := none }

/-- ラウンド終了・帰宅・収穫フェーズ開始（または即次ラウンド遷移） -/
private def finishWorkPhase (st : GameState) : GameState :=
  let clearedSpaces := st.spaces.map (fun sp => { sp with occupants := [] })
  if isHarvestRoundNat st.round then
    let playersAfterFields := st.players.map (fun p =>
      { harvestFields p with usedWorkshops := [] })
    { st with
      phase := .harvestFeeding st.startPlayer
      players := playersAfterFields
      spaces := clearedSpaces
      choiceQueue := []
      resumeTurnAfterPlayer := none }
  else
    startNextRoundOrEnd st st.players clearedSpaces

/-- アクションおよび割り込み解決完了後に次の手番へ進める -/
private def resumeAfterTurn (st : GameState) (lastPlayer : PlayerId) : GameState :=
  let st' := { st with choiceQueue := [], resumeTurnAfterPlayer := none }
  match findNextWorker st'.players lastPlayer with
  | some nextP => { st' with phase := .work nextP }
  | none       => finishWorkPhase st'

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

/-- ドラフト選択処理（全員選択したら残りパックを左隣へ回し、空になったら労働フェーズ開始） -/
private def draftPickAction (st : GameState) (pickRound : Nat) (player : PlayerId)
    (occ minor : CardId) : Except GameError GameState := do
  let some p := st.players[player.val]?
    | throw (.invalidOption s!"player {player.val} missing")
  if p.draftPicked then
    throw (.invalidOption s!"player {player.val} already picked in draft round {pickRound}")
  if !p.draftOccPack.contains occ then
    throw (.invalidOption s!"occupation {occ} is not in player {player.val}'s draft pack")
  if !p.draftMinorPack.contains minor then
    throw (.invalidOption s!"minor improvement {minor} is not in player {player.val}'s draft pack")
  let p' := { p with
    draftOccPack    := p.draftOccPack.erase occ
    draftMinorPack  := p.draftMinorPack.erase minor
    handOccupations := occ :: p.handOccupations
    handMinors      := minor :: p.handMinors
    draftPicked     := true }
  let players' := st.players.set! player.val p'
  if players'.all (·.draftPicked) then
    -- 左隣へ残りパックを渡す（player i の残りを player (i+1)%5 へ）
    let rotated := players'.map fun tp =>
      let srcIdx := (tp.id.val + 4) % 5
      let src := players'[srcIdx]!
      { tp with
        draftOccPack   := src.draftOccPack
        draftMinorPack := src.draftMinorPack
        draftPicked    := false }
    if rotated.all (fun tp => tp.draftOccPack.isEmpty && tp.draftMinorPack.isEmpty) then
      pure { st with players := rotated, phase := .work st.startPlayer }
    else
      pure { st with players := rotated, phase := .draft (pickRound + 1) }
  else
    pure { st with players := players' }

/-- 選択肢がプロンプトで許可されているか判定（`playOccupation` は payment 差分を許容） -/
private def choiceAllowed (opts : List ChoiceOption) (choice : ChoiceOption) : Bool :=
  match choice with
  | .playOccupation cid _ =>
    opts.any fun o => match o with | .playOccupation oc _ => oc == cid | _ => false
  | _ => opts.contains choice

/-- 割り込み選択 `PendingPrompt` の解決 -/
private def resolveChoiceAction (st : GameState) (prompt : PendingPrompt) (player : PlayerId)
    (choice : ChoiceOption) : Except GameError GameState := do
  if player != prompt.player then
    throw (.notYourTurn prompt.player player)
  if !choiceAllowed prompt.options choice then
    throw (.invalidOption s!"choice {reprStr choice} is not valid for prompt {prompt.id}")
  let some p := st.players[player.val]?
    | throw (.invalidOption s!"player {player.val} missing")
  let (p', av') ← match prompt.sourceCard, choice with
    | 11, .pass => pure (p, st.availableMajors)
    | 11, .plowCoord c =>
      let p1 ← plowSingleField p c
      pure (p1, st.availableMajors)
    | 16, .chooseResource r | 22, .chooseResource r | 42, .chooseResource r | 202, .chooseResource r =>
      pure ({ p with supply := p.supply.add r 1 }, st.availableMajors)
    | 52, .pass => pure (p, st.availableMajors)
    | 52, .buildFreeStableCoord c =>
      if p.stablesInStock == 0 then
        throw (.insufficientResources "no stables left in stock")
      let cell := p.farm.getCell c
      match cell.tile with
      | .room    => throw (.invalidFarmTarget "cannot build a stable on a room")
      | .field _ => throw (.invalidFarmTarget "cannot build a stable on a field")
      | _        =>
        if cell.hasStable then
          throw (.invalidFarmTarget "cell already has a stable")
        let farm' := p.farm.setCell c { cell with hasStable := true }
        pure ({ p with farm := farm', stablesInStock := p.stablesInStock - 1 }, st.availableMajors)
    | 55, .buildFreeRoomCoord c =>
      let cell := p.farm.getCell c
      if cell.tile != .empty || cell.hasStable then
        throw (.invalidFarmTarget "room target must be an empty cell without a stable")
      if !p.farm.isAdjacentToTile c (· == .room) then
        throw (.invalidFarmTarget "new room must be orthogonally adjacent to an existing room")
      let farm' := p.farm.setCell c { tile := .room, hasStable := false }
      pure ({ p with farm := farm' }, st.availableMajors)
    | 249, .pass => pure (p, st.availableMajors)
    | 249, .playOccupation cid payment =>
      playOccupationAction st p cid 1 payment
    | 337, .takeClayOrPoints false =>
      pure ({ p with supply := p.supply.add .clay 5 }, st.availableMajors)
    | 337, .takeClayOrPoints true =>
      pure ({ p with bonusPointsEarned := p.bonusPointsEarned + 2 }, st.availableMajors)
    | _, _ =>
      throw (.invalidOption s!"unhandled prompt resolution for card {prompt.sourceCard}")
  let st1 := { st with
    players := st.players.set! player.val p'
    availableMajors := av' }
  match st.choiceQueue with
  | next :: rest =>
    pure { st1 with phase := .awaitingChoice next, choiceQueue := rest }
  | [] =>
    pure (resumeAfterTurn st1 (st.resumeTurnAfterPlayer.getD prompt.player))

/-- ステートマシン本体：現在の状態とアクションから次の状態（または違反エラー）を返す純粋関数 -/
def step (st : GameState) (act : Action) : Except GameError GameState :=
  match st.phase with
  | .gameOver => .error .gameAlreadyOver
  | .draft pickRound =>
    match act with
    | .draftPick player occ minor => draftPickAction st pickRound player occ minor
    | _ => .error (.invalidOption "only draftPick is allowed during draft phase")
  | .awaitingChoice prompt =>
    match act with
    | .resolveChoice player choice => resolveChoiceAction st prompt player choice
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
    | _ => .error (.invalidOption s!"must resolve pending choice '{prompt.id}' first")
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
        let playersAfterBreed := players'.map breedLivestock
        pure (startNextRoundOrEnd st playersAfterBreed st.spaces)
      else if h : nextIdx < 5 then
        pure { st with players := players', phase := .harvestFeeding ⟨nextIdx, h⟩ }
      else
        throw (.invalidOption "invalid next player index")
    | _ =>
      .error (.invalidOption "action not allowed during harvestFeeding phase")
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
    | .draftPick .. =>
      .error (.invalidOption "draftPick is only allowed during draft phase")
    | .resolveChoice .. =>
      .error (.invalidOption "no pending choice to resolve")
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
      if !sp.occupants.isEmpty && !canShareSpace p sp opt then
        let firstOcc := sp.occupants.headD player
        throw (.spaceAlreadyOccupied space firstOcc)
      let res ← applySpaceEffect st sp p opt
      let pDone := { res.player with availableWorkers := res.player.availableWorkers - 1 }
      let spDone := { res.space with occupants := res.space.occupants ++ [player] }
      let players0 := st.players.set! player.val pDone
      let players1 := applyPassLeft players0 res.passLeft
      let players' := match res.otherFoodGift with
        | some (target, amt) =>
          players1.modify target.val (fun tp => { tp with supply := tp.supply.add .food amt })
        | none => players1
      let spaces0 := st.spaces.set! spIdx spDone
      let spaces' := res.addedSpaces.foldl (fun acc ns => acc.push ns) spaces0
      let st' := { st with
        players := players'
        spaces := spaces'
        startPlayer := res.startPlayer
        availableMajors := res.availableMajors }
      match res.prompts with
      | first :: rest =>
        pure { st' with
          phase := .awaitingChoice first
          choiceQueue := rest
          resumeTurnAfterPlayer := some player }
      | [] =>
        pure (resumeAfterTurn st' player)

/-! ### Lean 4 による状態遷移・カード効果不変条件の形式証明 -/

/-- コック（No.181）所持時の必要食料は通常時以下（増えて損することはない） -/
theorem cook_requiredFood_le (p : PlayerState) :
    p.effectiveRequiredFood ≤ p.requiredFood := by
  unfold PlayerState.effectiveRequiredFood PlayerState.requiredFood
  dsimp only
  split
  · simp only [Nat.min_def]
    split <;> omega
  · omega

/-- 食料が足りていれば、食料供給後に物乞いカードが増えることはない -/
theorem feedPlayer_no_begging_of_enough_food (p : PlayerState)
    (h : p.supply.food ≥ p.requiredFood) :
    (feedPlayer p).beggingCards = p.beggingCards := by
  have hle : p.effectiveRequiredFood ≤ p.requiredFood := cook_requiredFood_le p
  have h' : p.supply.food ≥ p.effectiveRequiredFood := Nat.le_trans hle h
  unfold feedPlayer
  simp [h']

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
