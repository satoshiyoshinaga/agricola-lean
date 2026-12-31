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
  /-- 指定ラウンド開始時に受け取る予約家畜 `(targetRound, animal, amount)` -/
  scheduledAnimals   : List (Nat × Animal × Nat) := []
  /-- 現在の収穫フェーズで使用済みの工房リスト -/
  usedWorkshops      : List MajorImprovementId := []
  /-- 現在の収穫フェーズで使用済みの収穫カードIDリスト -/
  usedHarvestCards   : List CardId := []
  /-- 三つ足やかん（No.19）用の端数フラグ（同手番・同収穫内で鍋食料化が奇数回か） -/
  crockPendingItem   : Bool := false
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

/-- カードのランタイムカウンタを取得する -/
def PlayerState.getCardCounter (p : PlayerState) (cid : CardId) (key : String) : Nat :=
  match p.cardStates.find? (fun cs => cs.cardId == cid) with
  | none    => 0
  | some cs =>
    match cs.counters.find? (fun (k, _) => k == key) with
    | some (_, v) => v
    | none        => 0

/-- カードのランタイムカウンタを更新する（エントリが無ければ作成） -/
def PlayerState.setCardCounter (p : PlayerState) (cid : CardId) (key : String) (val : Nat) :
    PlayerState :=
  match p.cardStates.findIdx? (fun cs => cs.cardId == cid) with
  | some idx =>
    let cs := p.cardStates[idx]!
    let counters' :=
      if cs.counters.any (fun (k, _) => k == key) then
        cs.counters.map (fun (k, v) => if k == key then (k, val) else (k, v))
      else
        (key, val) :: cs.counters
    { p with cardStates := p.cardStates.set idx { cs with counters := counters' } }
  | none =>
    { p with cardStates := { cardId := cid, counters := [(key, val)] } :: p.cardStates }

/-- カードの「ゲーム中1回」使用済みフラグを参照する -/
def PlayerState.isCardUsedOnce (p : PlayerState) (cid : CardId) : Bool :=
  match p.cardStates.find? (fun cs => cs.cardId == cid) with
  | some cs => cs.usedOnce
  | none    => false

/-- カードの「ゲーム中1回」使用済みフラグを立てる -/
def PlayerState.markCardUsedOnce (p : PlayerState) (cid : CardId) : PlayerState :=
  match p.cardStates.findIdx? (fun cs => cs.cardId == cid) with
  | some idx =>
    let cs := p.cardStates[idx]!
    { p with cardStates := p.cardStates.set idx { cs with usedOnce := true } }
  | none =>
    { p with cardStates := { cardId := cid, usedOnce := true } :: p.cardStates }

/-- 大学者（No.148）補正込みの職業枚数 -/
def PlayerState.effectiveOccupationCount (p : PlayerState) : Nat :=
  p.playedOccupations.length + (if p.hasCard 148 then 1 else 0)

/-- 暖炉系設備（レンガ暖炉・石の暖炉・パン焼き暖炉・木の暖炉）を所有しているか -/
def PlayerState.ownsOven (p : PlayerState) : Bool :=
  p.majors.any (·.grantsImmediateBake) ||
  p.playedMinors.any (fun cid =>
    match findCardSpec cid with
    | some spec => spec.isOven
    | none      => false)

/-- パンアイコン付きの設備（かまど・調理場・暖炉・簡易かまど等）を所有しているか -/
def PlayerState.ownsBreadImprovement (p : PlayerState) : Bool :=
  p.majors.any (fun m => m.bakeSpec.isSome) ||
  p.playedMinors.any (fun cid =>
    match findCardSpec cid with
    | some spec => spec.hasBreadIcon
    | none      => false)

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

/-- カード効果（家畜庭 No.58・角笛 No.29・水飲み場 No.59・厩作り No.208・家畜守 No.216 等）を反映した家畜収容補正 -/
def PlayerState.capacityMods (p : PlayerState) : CapacityModifiers :=
  { extraAnySlots       := if p.hasCard 58 then 2 else 0
    shepherdPipeActive  := p.hasCard 29
    drinkingTroughCount := if p.hasCard 59 then 1 else 0
    stablemasterActive  := p.hasCard 208
    animalKeeperActive  := p.hasCard 216 }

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
  let brushMaker : Int :=
    if p.hasCard 156 then
      let n := p.getCardCounter 156 "boarCount"
      if n ≥ 4 then 3
      else if n == 3 then 2
      else if n == 2 then 1
      else 0
    else 0
  let yeoman : Int :=
    if p.hasCard 165 then
      let s := mkScoreSummary p.farm p.supply p.livestock p.familyMembers p.beggingCards 0 0
      let negCount :=
        (if scoreFields s.fields < 0 then 1 else 0) +
        (if scorePastures s.pastures < 0 then 1 else 0) +
        (if scoreGrainOrSheep s.grain < 0 then 1 else 0) +
        (if scoreVegetables s.vegetable < 0 then 1 else 0) +
        (if scoreGrainOrSheep s.sheep < 0 then 1 else 0) +
        (if scoreBoar s.boar < 0 then 1 else 0) +
        (if scoreCattle s.cattle < 0 then 1 else 0)
      (negCount : Int)
    else 0
  let chief : Int :=
    if p.hasCard 172 && p.farm.houseType == .stone then (p.farm.roomCount : Int) else 0
  let chiefsDaughter : Int :=
    if p.hasCard 173 then
      match p.farm.houseType with
      | .wood  => 0
      | .clay  => 1
      | .stone => 3
    else 0
  let tutor : Int :=
    if p.hasCard 174 then
      ((p.playedOccupations.takeWhile (· != 174)).length : Int)
    else 0
  let woodenHutBuilder : Int :=
    if p.hasCard 177 && p.farm.houseType == .wood then (p.farm.roomCount : Int) else 0
  let lordOfTheManor : Int :=
    if p.hasCard 189 then
      let s := mkScoreSummary p.farm p.supply p.livestock p.familyMembers p.beggingCards 0 0
      let maxCount :=
        (if scoreFields s.fields == 4 then 1 else 0) +
        (if scorePastures s.pastures == 4 then 1 else 0) +
        (if scoreGrainOrSheep s.grain == 4 then 1 else 0) +
        (if scoreVegetables s.vegetable == 4 then 1 else 0) +
        (if scoreGrainOrSheep s.sheep == 4 then 1 else 0) +
        (if scoreBoar s.boar == 4 then 1 else 0) +
        (if scoreCattle s.cattle == 4 then 1 else 0) +
        (if s.fencedStables ≥ 4 then 1 else 0)
      (maxCount : Int)
    else 0
  let braggart : Int :=
    if p.hasCard 197 then
      let imps := p.majors.length + p.playedMinors.length
      if imps ≥ 9 then 9
      else if imps == 8 then 7
      else if imps == 7 then 5
      else if imps == 6 then 3
      else if imps == 5 then 1
      else 0
    else 0
  let tenantFarmer : Int :=
    if p.hasCard 215 then
      let bestDelta (scoreFn : Nat → Int) (n : Nat) : Int :=
        if n == 0 then -1
        else
          let retDelta := scoreFn (n - 1) - scoreFn n
          if retDelta > -1 then retDelta else -1
      bestDelta scoreGrainOrSheep p.livestock.sheep +
      bestDelta scoreBoar p.livestock.boar +
      bestDelta scoreCattle p.livestock.cattle
    else 0
  halfTimbered + manger + clogs + brushMaker + yeoman + chief + chiefsDaughter + tutor + woodenHutBuilder + lordOfTheManor + braggart + tenantFarmer

/-- プレイヤーの現在盤面から得点サマリーを生成する（単体計算用） -/
def PlayerState.scoreSummary (p : PlayerState) : ScoreSummary :=
  let majorPts := p.majors.foldl (fun acc m => acc + m.basePoints) 0
  let cardPts := majorPts + playedCardBasePoints p
  let bonusPts := p.majors.foldl (fun acc m => acc + m.bonusPoints p.supply) 0 + p.bonusPointsEarned + cardEndgameBonus p
  let effBegging :=
    if p.hasCard 153 then p.beggingCards - Nat.min p.beggingCards 2
    else p.beggingCards
  mkScoreSummary p.farm p.supply p.livestock p.familyMembers effBegging cardPts bonusPts

/-- 他家比較が必要な終了時ボーナス（大農場管理人 No.170、代官 No.217）込みの得点サマリー -/
def PlayerState.scoreSummaryInGame (p : PlayerState) (allPlayers : Array PlayerState) : ScoreSummary :=
  let base := p.scoreSummary
  let estateMgr : Int :=
    if p.hasCard 170 then
      let notBehind := allPlayers.all fun opp =>
        opp.id == p.id ||
        (p.livestock.sheep ≥ opp.livestock.sheep &&
         p.livestock.boar ≥ opp.livestock.boar &&
         p.livestock.cattle ≥ opp.livestock.cattle)
      if notBehind then
        if allPlayers.size ≥ 5 then 4
        else if allPlayers.size == 4 then 3
        else 2
      else 0
    else 0
  let reeve : Int :=
    if allPlayers.any (·.hasCard 217) then
      let maxOcc := allPlayers.foldl (fun m pl => Nat.max m pl.effectiveOccupationCount) 0
      if p.effectiveOccupationCount == maxOcc then 3 else 0
    else 0
  { base with bonusPoints := base.bonusPoints + estateMgr + reeve }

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

/-- 大進歩購入オプション（かまど→調理場アップグレード、暖炉の即時パン焼き、任意資材割引対応） -/
structure MajorPurchase where
  id            : MajorImprovementId
  upgradeFrom   : Option MajorImprovementId := none
  immediateBake : List (MajorImprovementId × Nat) := []
  discountRes   : Option Resource := none
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 小さい進歩プレイオプション -/
structure MinorPlay where
  cardId  : CardId
  payment : CostPayment := {}
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 割り込み選択（`PendingChoice`）の選択肢 -/
inductive ChoiceOption where
  | pass
  | confirm
  | chooseResource (res : Resource)
  | plowCoord (coord : Coord)
  | buildFreeStableCoord (coord : Coord)
  | buildFreeRoomCoord (coord : Coord)
  | buildMiniPasture (coord : Coord)
  | bakeBread (bakes : List (EquipmentRef × Nat))
  | leaveWoodOnSpace (space : ActionSpaceId) (amount : Nat)
  | leaveFoodOnSpace (space : ActionSpaceId)
  | fishermanDouble (extraFood : Nat)
  | playOccupation (cardId : CardId) (payment : CostPayment := {})
  | playMinorChoice (play : MinorPlay)
  | buyMajorChoice (purchase : MajorPurchase)
  | sowVegCoord (coord : Coord)
  | sowVirtualCard (cardId : CardId)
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
  resumePhase           : Option Phase := none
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

/-- いつでも食料変換オプション -/
inductive FoodConversion where
  | rawGrain
  | rawVegetable
  | windmillGrain
  | cook (imp : MajorImprovementId) (item : CookItem)
  | cookCard (cardId : CardId) (item : CookItem)
  | turnerWood
  | meatSeller (item : CookItem)
  | quarrymanStone
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- いつでも発動できるカード能力の引数 -/
inductive CardAbilityArg where
  | trowelRenovate (clayForReed : Nat := 0)
  | freeBuildRoom (coord : Coord)
  | dockWorkerTrade (fromRes toRes : Resource)
  | grocerBuy
  | clayFirer (bulk : Bool)
  | claySellerRes (res : Resource)
  | claySellerAnimal (anim : Animal)
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 収穫フェーズ各1回発動できるカード能力の引数 -/
inductive HarvestCardArg where
  | none
  | feedPellets (anim : Animal)
  | bakerBake (bakes : List (EquipmentRef × Nat))
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- ワーカー配置時の追加オプション -/
inductive PlacementOption where
  | none
  | plowField (coord : Coord) (extraCoords : List Coord := [])
  | buildRoomsAndStables (rooms : List Coord) (stables : List Coord) (clayForReed : Nat := 0) (useClaySupports : Bool := false)
  | build1RoomOrFood (room : Option Coord) (clayForReed : Nat := 0) (useClaySupports : Bool := false)
  | buildFences (edges : List FenceEdge)
  | animalMarket (choice : Animal)
  | familyGrowth
  | familyAndMinor (minor : Option MinorPlay := none) (majorAsMinor : Option MajorPurchase := none)
  | playOccupation (cardId : CardId) (payment : CostPayment := {})
  | playMinor (play : MinorPlay)
  | startingPlayer (minor : Option MinorPlay := none) (majorAsMinor : Option MajorPurchase := none)
  | buyMajor (purchase : MajorPurchase)
  | sowAndBake (sows : List (Coord × CropKind)) (bakes : List (MajorImprovementId × Nat)) (sowCards : List CardId := []) (cardBakes : List (CardId × Nat) := [])
  | plowAndSow (plow : Option Coord) (sows : List (Coord × CropKind)) (sowCards : List CardId := []) (extraPlows : List Coord := [])
  | renovateAndMajor (purchase : Option MajorPurchase := none) (clayForReed : Nat := 0) (skipToStone : Bool := false)
  | renovateAndMinor (play : MinorPlay) (clayForReed : Nat := 0) (skipToStone : Bool := false)
  | renovateAndFences (fences : List FenceEdge := []) (clayForReed : Nat := 0) (skipToStone : Bool := false)
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- プレイヤーがエンジンに送るアクション -/
inductive Action where
  | draftPick (player : PlayerId) (occupation : CardId) (minor : CardId)
  | placeWorker (player : PlayerId) (space : ActionSpaceId) (opt : PlacementOption := .none)
  | resolveChoice (player : PlayerId) (choice : ChoiceOption)
  | convertToFood (player : PlayerId) (conv : FoodConversion) (count : Nat)
  | releaseAnimal (player : PlayerId) (anim : Animal) (count : Nat)
  | useCardAbility (player : PlayerId) (cardId : CardId) (arg : CardAbilityArg)
  | useHarvestCard (player : PlayerId) (cardId : CardId) (arg : HarvestCardArg := .none)
  | useWorkshopHarvest (player : PlayerId) (workshop : MajorImprovementId) (planeExtraWood : Bool := false)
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

/-- 家の材質に応じた増築コスト（斧 No.13 / 大工 No.218 / 石切り No.211 / レンガの柱 No.37 / レンガの屋根 No.36 / 屋根がけ No.157 対応） -/
private def payRoomCost (p : PlayerState) (clayForReed : Nat := 0) (useClaySupports : Bool := false) :
    Except GameError Supply := do
  let (baseMat, rawReed) : Supply × Nat :=
    match p.farm.houseType with
    | .wood  =>
      let w := if p.hasCard 13 then 2 else if p.hasCard 218 then 3 else 5
      ({ wood := w }, 2)
    | .clay  =>
      if useClaySupports && p.hasCard 37 then
        ({ clay := 2, wood := 2 }, 1)
      else
        ({ clay := if p.hasCard 218 then 3 else 5 }, 2)
    | .stone =>
      let st0 := if p.hasCard 218 then 3 else 5
      let st1 := if p.hasCard 211 && st0 > 0 then st0 - 1 else st0
      ({ stone := st1 }, 2)
  let baseReed := if p.hasCard 157 && rawReed > 0 then rawReed - 1 else rawReed
  let claySub :=
    if p.hasCard 36 then
      if clayForReed > 0 then Nat.min clayForReed baseReed
      else if p.supply.reed < baseReed then Nat.min (baseReed - p.supply.reed) baseReed
      else 0
    else 0
  if clayForReed > 0 && !p.hasCard 36 then
    throw (.invalidOption "need Clay Roof (No.36) to substitute clay for reed")
  if clayForReed > baseReed then
    throw (.invalidOption s!"cannot substitute more than {baseReed} reed with clay")
  if useClaySupports && !p.hasCard 37 then
    throw (.invalidOption "need Clay Supports (No.37) to use clay support room cost")
  let cost : Supply := { baseMat with reed := baseReed - claySub, clay := baseMat.clay + claySub }
  match paySupply p.supply cost "building a room" with
  | .ok s => pure s
  | .error e =>
    -- レンガの柱 (No.37) 所持時、通常コスト不足なら自動で代替コストを試す
    if p.farm.houseType == .clay && !useClaySupports && p.hasCard 37 then
      let csReed := if p.hasCard 157 then 0 else 1
      let sub := if p.hasCard 36 && csReed > 0 then
        if clayForReed > 0 then Nat.min clayForReed csReed
        else if p.supply.reed < csReed then csReed else 0
      else 0
      paySupply p.supply { clay := 2 + sub, wood := 2, reed := csReed - sub } "building a room (Clay Supports)"
    else
      throw e

/-- 部屋を1つ増築する -/
private def buildSingleRoom (p : PlayerState) (c : Coord) (clayForReed : Nat := 0)
    (useClaySupports : Bool := false) : Except GameError PlayerState := do
  let cell := p.farm.getCell c
  if cell.tile != .empty || cell.hasStable then
    throw (.invalidFarmTarget "room target must be an empty cell without a stable")
  if !p.farm.isAdjacentToTile c (· == .room) then
    throw (.invalidFarmTarget "new room must be orthogonally adjacent to an existing room")
  let newSupply ← payRoomCost p clayForReed useClaySupports
  let newFarm := p.farm.setCell c { tile := .room, hasStable := false }
  pure { p with supply := newSupply, farm := newFarm }

/-- 家畜の世話人 (No.213): 2棟目の厩で牛1、3棟目で猪1、4棟目で羊1を収容可能な範囲で付与 -/
private def applyStockmanReward (p : PlayerState) (builtBefore builtAfter : Nat) : PlayerState :=
  if !p.hasCard 213 then p
  else
    let l1 := if builtBefore < 2 && builtAfter ≥ 2 then
      accommodateUpToWithMods p.capacityMods p.farm p.livestock .cattle 1
    else p.livestock
    let l2 := if builtBefore < 3 && builtAfter ≥ 3 then
      accommodateUpToWithMods p.capacityMods p.farm l1 .boar 1
    else l1
    let l3 := if builtBefore < 4 && builtAfter ≥ 4 then
      accommodateUpToWithMods p.capacityMods p.farm l2 .sheep 1
    else l2
    { p with livestock := l3 }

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
    let builtBefore := 4 - p.stablesInStock
    let newSupply := { p.supply with wood := p.supply.wood - 2 }
    let newFarm := p.farm.setCell c { cell with hasStable := true }
    let p1 := { p with supply := newSupply, farm := newFarm, stablesInStock := p.stablesInStock - 1 }
    pure (applyStockmanReward p1 builtBefore (builtBefore + 1))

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

/-- 指定セル1マスを囲む4本の境界辺 -/
private def edgesAroundCell (c : Coord) : List FenceEdge :=
  (cellBorders c).map Prod.fst

/-- 小牧場（No.40）で無料1マス牧場として設置できる空き地座標一覧 -/
private def validMiniPastureCoords (p : PlayerState) : List Coord :=
  let existing := p.farm.fences.toList
  allCoords.filter fun c =>
    let cell := p.farm.getCell c
    if cell.tile != .empty then false
    else
      let needed := (edgesAroundCell c).filter (fun e => !existing.contains e)
      if p.fencesInStock < needed.length then false
      else
        match validateFenceLayout p.farm (existing ++ needed) with
        | .ok comps =>
          let updated := syncPastureTiles { p.farm with fences := (existing ++ needed).toArray } comps
          canAccommodateWithMods p.capacityMods updated p.livestock
        | .error _ => false

/-- 任意の1マスを木材消費なしで柵で囲み牧場にする（小牧場 No.40 用） -/
private def buildMiniPastureAction (p : PlayerState) (c : Coord) : Except GameError PlayerState := do
  let cell := p.farm.getCell c
  if cell.tile != .empty then
    throw (.invalidFarmTarget "mini pasture target must be an empty cell")
  let existing := p.farm.fences.toList
  let needed := (edgesAroundCell c).filter (fun e => !existing.contains e)
  if p.fencesInStock < needed.length then
    throw (.insufficientResources s!"need {needed.length} fences in stock for Mini Pasture")
  let allFences := existing ++ needed
  let comps ← match validateFenceLayout p.farm allFences with
    | .ok cs   => pure cs
    | .error m => throw (.invalidFarmTarget m)
  let updatedFarm := syncPastureTiles { p.farm with fences := allFences.toArray } comps
  if !canAccommodateWithMods p.capacityMods updatedFarm p.livestock then
    throw (.invalidFarmTarget "new fence layout cannot accommodate existing livestock")
  pure { p with
    fencesInStock := p.fencesInStock - needed.length
    farm := updatedFarm }

/-- 鋤車（No.61）または折り返し鋤（No.62）を1回消費して追加2マス耕す権利を得る -/
private def consumeMultiPlowCard (p : PlayerState) : Except GameError PlayerState :=
  let c61 := p.getCardCounter 61 "usesLeft"
  let c62 := p.getCardCounter 62 "usesLeft"
  if p.hasCard 62 && c62 > 0 then
    .ok (p.setCardCounter 62 "usesLeft" (c62 - 1))
  else if p.hasCard 61 && c61 > 0 then
    .ok (p.setCardCounter 61 "usesLeft" (c61 - 1))
  else
    .error (.invalidOption "no multi-plow uses available (need Riding Plough No.61 or Turnwrest Plow No.62)")

/-- 複数マス耕作（通常1マス＋鋤鍛冶 No.195 食料1で+1マス＋鋤車 No.61 / 折り返し鋤 No.62 で+2マス、最大4マス） -/
private def plowMultipleFields (p : PlayerState) (coords : List Coord) : Except GameError PlayerState := do
  match coords with
  | [] => pure p
  | [_] => coords.foldlM plowSingleField p
  | [_, _] =>
    if p.hasCard 195 && p.supply.food ≥ 1 then
      let p1 := { p with supply := { p.supply with food := p.supply.food - 1 } }
      coords.foldlM plowSingleField p1
    else
      let p1 ← consumeMultiPlowCard p
      coords.foldlM plowSingleField p1
  | [_, _, _] =>
    let p1 ← consumeMultiPlowCard p
    coords.foldlM plowSingleField p1
  | [_, _, _, _] =>
    if !p.hasCard 195 || p.supply.food < 1 then
      throw (.invalidOption "need Plough Maker (No.195) and 1 food to plow 4 fields")
    let p1 ← consumeMultiPlowCard { p with supply := { p.supply with food := p.supply.food - 1 } }
    coords.foldlM plowSingleField p1
  | _ =>
    throw (.invalidOption "cannot plow more than 4 fields in one action")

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
  -- 柵管理人 (No.175): 柵の木材コストを最大3軽減（柵在庫は実本数消費）
  let woodCost := if p.hasCard 175 then (if cost > 3 then cost - 3 else 0) else cost
  if p.supply.wood < woodCost then
    throw (.insufficientResources s!"need {woodCost} wood to build {cost} fences, have {p.supply.wood}")
  let allFences := existing ++ newEdges
  let comps ← match validateFenceLayout p.farm allFences with
    | .ok cs   => pure cs
    | .error m => throw (.invalidFarmTarget m)
  let updatedFarm := syncPastureTiles { p.farm with fences := allFences.toArray } comps
  if !canAccommodateWithMods p.capacityMods updatedFarm p.livestock then
    throw (.invalidFarmTarget "new fence layout cannot accommodate existing livestock")
  let p1 := { p with
    supply := { p.supply with wood := p.supply.wood - woodCost }
    fencesInStock := p.fencesInStock - cost
    farm := updatedFarm }
  -- 農場主 (No.160): 初回の柵建設で猪1、2回目以降の柵建設のたび牛1
  if p1.hasCard 160 then
    if p1.getCardCounter 160 "fencedOnce" == 0 then
      let l' := accommodateUpToWithMods p1.capacityMods p1.farm p1.livestock .boar 1
      pure ((p1.setCardCounter 160 "fencedOnce" 1) |> fun px => { px with livestock := l' })
    else
      let l' := accommodateUpToWithMods p1.capacityMods p1.farm p1.livestock .cattle 1
      pure { p1 with livestock := l' }
  else
    pure p1

/-- 家族を増やす（空き部屋チェックあり／なし） -/
private def growFamily (p : PlayerState) (requireRoom : Bool) : Except GameError PlayerState := do
  if p.familyMembers >= 5 then
    throw .familyLimitReached
  if requireRoom && p.familyMembers >= p.farm.roomCount then
    throw .noEmptyRoomForFamilyGrowth
  pure { p with familyMembers := p.familyMembers + 1, newborns := p.newborns + 1 }

/-- 指定の `EquipmentRef` のパン焼き仕様 `(maxGrainOpt, foodPerGrain)` を返す -/
private def equipmentBakeSpec (p : PlayerState) (ref : EquipmentRef) :
    Except GameError (Option Nat × Nat) :=
  match ref with
  | .major imp => do
    if !p.majors.contains imp then
      throw (.insufficientResources s!"player does not own {reprStr imp}")
    let some spec := imp.bakeSpec
      | throw (.invalidOption s!"{reprStr imp} cannot bake bread")
    pure spec
  | .card cid => do
    if !p.hasCard cid then
      throw (.insufficientResources s!"player does not have card {cid} in play")
    let some cspec := findCardSpec cid
      | throw (.invalidOption s!"unknown card {cid}")
    let some bspec := cspec.bakeSpec
      | throw (.invalidOption s!"card {cid} cannot bake bread")
    pure bspec

/-- 設備リスト（大進歩＋小進歩）でパン焼きを行い、`(更新後PlayerState, 焼いた総小麦数)` を返す -/
private def bakeEquipmentRaw (p : PlayerState) (bakes : List (EquipmentRef × Nat)) :
    Except GameError (PlayerState × Nat) := do
  if bakes.isEmpty then
    return (p, 0)
  if hasDuplicates (bakes.map Prod.fst) then
    throw (.invalidOption "duplicate improvement in bake plan")
  let (p1, totalGrain) ← bakes.foldlM (fun (acc, tot) (ref, cnt) => do
    if cnt == 0 then
      throw (.invalidOption "bake count must be at least 1")
    let (maxOpt, rate) ← equipmentBakeSpec acc ref
    if let some maxG := maxOpt then
      if cnt > maxG then
        throw (.invalidOption s!"{reprStr ref} can bake at most {maxG} grain per action")
    if acc.supply.grain < cnt then
      throw (.insufficientResources s!"need {cnt} grain to bake, have {acc.supply.grain}")
    let sup := { acc.supply with
      grain := acc.supply.grain - cnt
      food  := acc.supply.food + cnt * rate }
    pure ({ acc with supply := sup }, tot + cnt)
  ) (p, 0)
  -- 石臼 (No.41): 1回のパン焼きアクションにつき追加食料+2
  let p2 := if totalGrain > 0 && p1.hasCard 41 then
    { p1 with supply := p1.supply.add .food 2 }
  else p1
  pure (p2, totalGrain)

/-- パン焼き処理（大進歩のみの互換ラッパー） -/
private def bakeBread (p : PlayerState) (bakes : List (MajorImprovementId × Nat)) :
    Except GameError PlayerState := do
  let (p', _) ← bakeEquipmentRaw p (bakes.map (fun (m, n) => (.major m, n)))
  pure p'

/-- パン焼き処理（大進歩＋小進歩の併用） -/
private def bakeMixed (p : PlayerState) (majBakes : List (MajorImprovementId × Nat))
    (cardBakes : List (CardId × Nat)) : Except GameError (PlayerState × Nat) :=
  let refs := majBakes.map (fun (m, n) => (.major m, n)) ++ cardBakes.map (fun (c, n) => (.card c, n))
  bakeEquipmentRaw p refs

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

/-- 任意の1資材を1つ割引した `Supply` コストを返す（パン焼き桶 No.15 用） -/
private def applyOneResDiscount (cost : Supply) (res : Resource) : Except GameError Supply :=
  match res with
  | .wood      => if cost.wood > 0 then .ok { cost with wood := cost.wood - 1 } else .error (.invalidOption "cost has no wood to discount")
  | .clay      => if cost.clay > 0 then .ok { cost with clay := cost.clay - 1 } else .error (.invalidOption "cost has no clay to discount")
  | .reed      => if cost.reed > 0 then .ok { cost with reed := cost.reed - 1 } else .error (.invalidOption "cost has no reed to discount")
  | .stone     => if cost.stone > 0 then .ok { cost with stone := cost.stone - 1 } else .error (.invalidOption "cost has no stone to discount")
  | .food      => if cost.food > 0 then .ok { cost with food := cost.food - 1 } else .error (.invalidOption "cost has no food to discount")
  | .grain     => if cost.grain > 0 then .ok { cost with grain := cost.grain - 1 } else .error (.invalidOption "cost has no grain to discount")
  | .vegetable => if cost.vegetable > 0 then .ok { cost with vegetable := cost.vegetable - 1 } else .error (.invalidOption "cost has no vegetable to discount")

/-- パン焼き桶 (No.15) 等で1資材割引された場合のコスト調整 -/
private def maybeApplyMajorDiscount (p : PlayerState) (mp : MajorPurchase) (baseCost : Supply) :
    Except GameError Supply := do
  let isOvenMajor := mp.id == .clayOven || mp.id == .stoneOven
  match mp.discountRes with
  | some r =>
    if isOvenMajor && p.hasCard 15 then
      applyOneResDiscount baseCost r
    else
      throw (.invalidOption "discountRes is only allowed for Clay/Stone Oven with Baking Tray (No.15)")
  | none => pure baseCost

/-- 大進歩購入処理（かまど→調理場無料アップグレード、井戸の食料予約、暖炉即時パン焼き、パン焼き桶 No.15、陶器 No.33 対応） -/
private def buyMajorAction (round : Nat) (avail : List MajorImprovementId)
    (p : PlayerState) (mp : MajorPurchase) (asMinorSlot : Bool := false) :
    Except GameError (PlayerState × List MajorImprovementId × Nat) := do
  if asMinorSlot then
    let okTray := (mp.id == .clayOven || mp.id == .stoneOven) && p.hasCard 15
    let okCeramics := mp.id == .pottery && p.hasCard 33
    if !okTray && !okCeramics then
      throw (.invalidOption s!"{reprStr mp.id} cannot be built in a minor improvement slot")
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
      let baseCost :=
        if mp.id == .pottery && p.hasCard 33 then ({} : Supply)
        else mp.id.cost
      -- 石切り (No.211): 大進歩の石材コスト-1
      let rawCost :=
        if p.hasCard 211 && baseCost.stone > 0 then { baseCost with stone := baseCost.stone - 1 }
        else baseCost
      let effCost ← if rawCost == ({} : Supply) && mp.discountRes.isNone then
        pure rawCost
      else
        maybeApplyMajorDiscount p mp rawCost
      let newSupply ← paySupply p.supply effCost (reprStr mp.id)
      let majors' := mp.id :: p.majors
      let avail' := avail.erase mp.id
      -- ギルド長 (No.341): 家具製作所/製陶所/かご製作所建設時のボーナス
      let supGuild :=
        if p.hasCard 341 then
          match mp.id with
          | .joinery              => newSupply.add .wood 4
          | .pottery              => newSupply.add .clay 4
          | .basketmakersWorkshop => newSupply.add .reed 3
          | _                     => newSupply
        else newSupply
      pure ({ p with supply := supGuild, majors := majors' }, avail')
  let p2 := if mp.id == .well then
    let futureRounds := ([1, 2, 3, 4, 5].map (round + ·)).filter (· ≤ 14)
    let added := futureRounds.map (fun r => (r, 1))
    { p1 with scheduledFood := p1.scheduledFood ++ added }
  else
    p1
  let (p3, immGrain) ← if mp.immediateBake.isEmpty then
    pure (p2, 0)
  else
    if !mp.id.grantsImmediateBake then
      throw (.invalidOption "only ovens grant immediate bake")
    bakeEquipmentRaw p2 (mp.immediateBake.map (fun (m, n) => (.major m, n)))
  pure (p3, avail1, immGrain)

/-- メイド (No.190): レンガ/石の家になったら一度だけ残り全未来ラウンドに食料1を予約 -/
private def maybeTriggerMaid (round : Nat) (p : PlayerState) : PlayerState :=
  if p.hasCard 190 && !p.isCardUsedOnce 190 && (p.farm.houseType == .clay || p.farm.houseType == .stone) then
    let futureRounds := ((List.range 14).map (· + 1)).filter (· > round)
    let p1 := { p with scheduledFood := p.scheduledFood ++ futureRounds.map (fun r => (r, 1)) }
    p1.markCardUsedOnce 190
  else p

/-- 牧師 (No.193): 自分だけが2部屋であれば1度だけ木材3・レンガ2・葦1・石材1を付与 -/
private def maybeTriggerPastor (players : Array PlayerState) : Array PlayerState :=
  players.map fun p =>
    if p.hasCard 193 && !p.isCardUsedOnce 193 && p.farm.roomCount == 2 then
      let onlyOne := players.all fun opp => opp.id == p.id || opp.farm.roomCount > 2
      if onlyOne then
        let s := p.supply.add .wood 3 |>.add .clay 2 |>.add .reed 1 |>.add .stone 1
        ({ p with supply := s }).markCardUsedOnce 193
      else p
    else p

/-- 家の改築処理（レンガの屋根 No.36 / 屋根がけ No.157 / 改築屋 No.199 / 修理屋 No.200 / 石切り No.211 / メイド No.190 対応） -/
private def renovateHouse (round : Nat) (p : PlayerState) (clayForReed : Nat := 0)
    (skipToStone : Bool := false) : Except GameError PlayerState := do
  let rooms := p.farm.roomCount
  let baseReed := if p.hasCard 157 then 0 else 1
  let effClaySub :=
    if p.hasCard 36 && baseReed > 0 then
      if clayForReed > 0 then Nat.min clayForReed baseReed
      else if p.supply.reed < baseReed then baseReed
      else 0
    else 0
  if clayForReed > 0 && !p.hasCard 36 then
    throw (.invalidOption "need Clay Roof (No.36) to substitute clay for reed")
  if clayForReed > 1 then
    throw (.invalidOption "renovation only requires 1 reed")
  if skipToStone && !p.hasCard 200 then
    throw (.invalidOption "need Conservator (No.200) to renovate directly from wood to stone")
  let stoneDiscount := (if p.hasCard 199 then 2 else 0) + (if p.hasCard 211 then 1 else 0)
  match p.farm.houseType with
  | .wood =>
    if skipToStone then
      let stoneReq := rooms - Nat.min rooms stoneDiscount
      let newSupply ← paySupply p.supply { stone := stoneReq, clay := effClaySub, reed := baseReed - effClaySub } "renovating wood to stone"
      pure (maybeTriggerMaid round { p with supply := newSupply, farm := { p.farm with houseType := .stone } })
    else
      let clayReq := if p.hasCard 199 then (if rooms > 2 then rooms - 2 else 0) else rooms
      let newSupply ← paySupply p.supply { clay := clayReq + effClaySub, reed := baseReed - effClaySub } "renovating wood to clay"
      pure (maybeTriggerMaid round { p with supply := newSupply, farm := { p.farm with houseType := .clay } })
  | .clay =>
    let stoneReq := rooms - Nat.min rooms stoneDiscount
    let newSupply ← paySupply p.supply { stone := stoneReq, clay := effClaySub, reed := baseReed - effClaySub } "renovating clay to stone"
    pure (maybeTriggerMaid round { p with supply := newSupply, farm := { p.farm with houseType := .stone } })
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
    if p.effectiveOccupationCount >= n then pure ()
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
    if p.ownsOven then pure ()
    else .error (.insufficientResources "requires an oven improvement")
  | .houseTypeIs ht =>
    if p.farm.houseType == ht then pure ()
    else .error (.invalidOption s!"house type must be {reprStr ht}")
  | .otherPlayerOccupationsUnder n =>
    let ok := st.players.any (fun opp => opp.id != p.id && opp.effectiveOccupationCount < n)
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
  if spec.initialVirtualFields.isEmpty && spec.initialResourceStack.isEmpty && spec.initialCounters.isEmpty then
    none
  else
    some {
      cardId := spec.id
      virtualFields := spec.initialVirtualFields
      resourceStack := spec.initialResourceStack
      counters := spec.initialCounters
    }

/-- パン焼き用プロンプトの選択肢を構築する（簡易化のため所有設備と所持小麦から最大1設備ずつ） -/
private def mkImmediateBakePrompt (p : PlayerState) (cardId : CardId) (desc : String) :
    Option PendingPrompt :=
  if p.supply.grain == 0 then none
  else
    let majOpts := p.majors.filterMap fun m =>
      match m.bakeSpec with
      | some (maxOpt, _) =>
        let cap := maxOpt.getD p.supply.grain
        let n := Nat.min cap p.supply.grain
        if n > 0 then some (ChoiceOption.bakeBread [(.major m, n)]) else none
      | none => none
    let minOpts := p.playedMinors.filterMap fun cid =>
      match findCardSpec cid with
      | some spec =>
        match spec.bakeSpec with
        | some (maxOpt, _) =>
          let cap := maxOpt.getD p.supply.grain
          let n := Nat.min cap p.supply.grain
          if n > 0 then some (ChoiceOption.bakeBread [(.card cid, n)]) else none
        | none => none
      | none => none
    let allOpts := majOpts ++ minOpts
    if allOpts.isEmpty then none
    else
      some {
        id := s!"bake-{cardId}"
        player := p.id
        sourceCard := cardId
        description := desc
        options := .pass :: allOpts
      }

/-- 炭焼き (No.182): パンアイコン付き進歩が建設されたら全炭焼き所有者へ食料1＋木材1 -/
private def applyCharcoalBurner (players : Array PlayerState) (hasBread : Bool) : Array PlayerState :=
  if !hasBread then players
  else
    players.map fun pl =>
      if pl.hasCard 182 then
        { pl with supply := pl.supply.add .food 1 |>.add .wood 1 }
      else pl

/-- 大進歩がパンアイコンを持つか判定 -/
private def majorHasBreadIcon (id : MajorImprovementId) : Bool :=
  id.bakeSpec.isSome

/-- 販売人 (No.179): 進歩アクション後、食料1で追加の進歩1回を選べるプロンプト -/
private def mkMerchantPrompt (st : GameState) (p : PlayerState) : Option PendingPrompt :=
  if !p.hasCard 179 || p.supply.food < 1 then none
  else
    let minorOpts := p.handMinors.map (fun cid => ChoiceOption.playMinorChoice { cardId := cid })
    let majorOpts := st.availableMajors.map (fun mid => ChoiceOption.buyMajorChoice { id := mid })
    let allOpts := minorOpts ++ majorOpts
    if allOpts.isEmpty then none
    else
      some {
        id := "merchant-179"
        player := p.id
        sourceCard := 179
        description := "販売人 (No.179): 食料1を払って追加の進歩1枚を出す（またはパス）"
        options := .pass :: allOpts
      }

/-- 小さい庭師 (No.180): 獲得した野菜1を即座に植えるプロンプト -/
private def mkHobbyFarmerPrompt (p : PlayerState) : Option PendingPrompt :=
  if p.supply.vegetable < 1 then none
  else
    let emptyFields := allCoords.filter fun c =>
      match (p.farm.getCell c).tile with | .field none => true | _ => false
    let virtualCards := p.cardStates.filterMap fun cs =>
      if cs.virtualFields.any (fun vf => vf.seed == .vegetable && vf.remaining == 0) then
        some (ChoiceOption.sowVirtualCard cs.cardId)
      else none
    let opts := emptyFields.map ChoiceOption.sowVegCoord ++ virtualCards
    if opts.isEmpty then none
    else
      some {
        id := "hobby-farmer-180"
        player := p.id
        sourceCard := 180
        description := "小さい庭師 (No.180): 野菜1をすぐ植える（またはパス）"
        options := .pass :: opts
      }

/-- 職業カードをプレイする（追加スペース・即座効果・即座プロンプト対応） -/
private def playOccupationAction (st : GameState) (p : PlayerState) (cardId : CardId)
    (extraFoodCost : Nat) (payment : CostPayment) :
    Except GameError (PlayerState × List MajorImprovementId × List SpaceState × List PendingPrompt) := do
  if !p.handOccupations.contains cardId then
    throw (.insufficientResources s!"occupation {cardId} is not in hand")
  let some spec := findCardSpec cardId
    | throw (.invalidOption s!"unknown occupation card {cardId}")
  if spec.kind != .occupation then
    throw (.invalidOption s!"card {cardId} is not an occupation")
  checkPrereq st p spec.prereq
  -- パトロン (No.192): 以降職業を出すたびに食料2（今回のコスト支払いにも充当可）
  let pPatron := if p.hasCard 192 then { p with supply := p.supply.add .food 2 } else p
  let supAfterFee ← paySupply pPatron.supply { food := extraFoodCost } s!"occupation {spec.nameJa}"
  let pFee := { pPatron with supply := supAfterFee }
  let (pPaid, avail', _) ← payCardCost spec.cost pFee st.availableMajors payment.branchChoices payment spec.nameJa
  let cs' := match initCardRuntime? spec with
    | some rt => rt :: pPaid.cardStates
    | none    => pPaid.cardStates
  let pBase := { pPaid with
    handOccupations   := pPaid.handOccupations.erase cardId
    playedOccupations := cardId :: pPaid.playedOccupations
    occupationsCount  := pPaid.occupationsCount + 1
    cardStates        := cs' }
  let pGuild :=
    if pBase.hasCard 341 then
      match cardId with
      | 258 => { pBase with supply := pBase.supply.add .wood 4 }
      | 214 => { pBase with supply := pBase.supply.add .clay 4 }
      | 183 => { pBase with supply := pBase.supply.add .reed 3 }
      | _   => pBase
    else pBase
  let pAfter :=
    match cardId with
    | 147 => { pGuild with supply := pGuild.supply.add .vegetable 1 }
    | 178 =>
      if st.round ≤ 4 then pGuild.setCardCounter 178 "triggerR11" 1
      else pGuild
    | 180 => { pGuild with supply := pGuild.supply.add .vegetable 1 }
    | 187 =>
      let rs := ([6, 7, 8, 9, 10, 11, 12, 13, 14] : List Nat).filter (· > st.round)
      { pGuild with scheduledResources := pGuild.scheduledResources ++ rs.map (fun r => (r, .clay, 1)) }
    | 190 => maybeTriggerMaid st.round pGuild
    | 201 =>
      let rs := ([st.round + 5, st.round + 9] : List Nat).filter (· ≤ 14)
      { pGuild with scheduledAnimals := pGuild.scheduledAnimals ++ rs.map (fun r => (r, .cattle, 1)) }
    | 204 =>
      let rs := ([st.round + 1, st.round + 2, st.round + 3] : List Nat).filter (· ≤ 14)
      { pGuild with scheduledAnimals := pGuild.scheduledAnimals ++ rs.map (fun r => (r, .sheep, 1)) }
    | 205 =>
      let rs := ([st.round + 1, st.round + 2, st.round + 3, st.round + 4] : List Nat).filter (· ≤ 14)
      { pGuild with scheduledResources := pGuild.scheduledResources ++ rs.map (fun r => (r, .reed, 1)) }
    | 215 =>
      let l1 := accommodateUpToWithMods pGuild.capacityMods pGuild.farm pGuild.livestock .sheep 1
      let l2 := accommodateUpToWithMods pGuild.capacityMods pGuild.farm l1 .boar 1
      let l3 := accommodateUpToWithMods pGuild.capacityMods pGuild.farm l2 .cattle 1
      { pGuild with livestock := l3 }
    | 217 =>
      let rem := 14 - st.round
      let w :=
        if rem ≥ 9 then 4
        else if rem ≥ 6 then 3
        else if rem ≥ 3 then 2
        else if rem ≥ 1 then 1
        else 0
      { pGuild with supply := pGuild.supply.add .wood w }
    | 341 =>
      let w := (if pGuild.majors.contains .joinery then 2 else 0) + (if pGuild.hasCard 258 then 2 else 0)
      let c := (if pGuild.majors.contains .pottery then 2 else 0) + (if pGuild.hasCard 214 then 2 else 0)
      let r := (if pGuild.majors.contains .basketmakersWorkshop then 2 else 0) + (if pGuild.hasCard 183 then 2 else 0)
      { pGuild with supply := pGuild.supply.add .wood w |>.add .clay c |>.add .reed r }
    | _   => pGuild
  let newSpaces : List SpaceState :=
    if spec.createsActionSpace then
      [{ id := .cardSpace spec.id p.id }]
    else []
  let prompts : List PendingPrompt :=
    match cardId with
    | 150 =>
      match mkImmediateBakePrompt pAfter 150 "パン職人 (No.150): 即時パン焼き" with
      | some pr => [pr]
      | none    => []
    | 172 =>
      st.players.toList.filterMap fun opp =>
        if opp.id != p.id && opp.handOccupations.contains 173 then
          some {
            id := s!"chiefs-daughter-173-p{opp.id.val}"
            player := opp.id
            sourceCard := 173
            description := "族長の娘 (No.173): 族長に応じて無料で出す（またはパス）"
            options := [.pass, .playOccupation 173]
          }
        else none
    | 180 =>
      match mkHobbyFarmerPrompt pAfter with
      | some pr => [pr]
      | none    => []
    | _ => []
  pure (pAfter, avail', newSpaces, prompts)

/-- 屋根がけ (No.157) の対象小さい進歩IDか判定 -/
private def isThatcherTarget (cid : CardId) : Bool :=
  cid == 21 || cid == 71 || cid == 84 || cid == 86 || cid == 103 || cid == 144

/-- 漁師 (No.161) で他家へ食料を支払う対象となる釣具カードID一覧 -/
private def fishingToolIds : List CardId := [12, 22, 30, 95, 126]

/-- パン焼き後に パン焼き長老 (No.149) と パン屋 (No.155) の効果を適用する -/
private def applyBakeGlobalEffects (players : Array PlayerState) (actor : PlayerId)
    (bakedGrain : Nat) : Array PlayerState × List PendingPrompt :=
  if bakedGrain == 0 then (players, [])
  else
    let players1 := players.map fun pl =>
      let elderBonus := if pl.id == actor && pl.hasCard 149 then 1 else 0
      let sellerBonus := if pl.hasCard 155 then bakedGrain else 0
      if elderBonus + sellerBonus > 0 then
        { pl with supply := pl.supply.add .food (elderBonus + sellerBonus) }
      else pl
    let elderPrompts := players1.toList.filterMap fun opp =>
      if opp.id != actor && opp.hasCard 149 && opp.ownsBreadImprovement && opp.supply.grain ≥ 1 then
        mkImmediateBakePrompt opp 149 "パン焼き長老 (No.149): 他家のパン焼きに便乗して焼く"
      else none
    (players1, elderPrompts)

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
  let effCost0 : CardCost :=
    if isThatcherTarget mp.cardId && p.hasCard 157 then
      match spec.cost with
      | .supply s => .supply { s with reed := if s.reed > 0 then s.reed - 1 else 0 }
      | other     => other
    else spec.cost
  -- 石切り (No.211): 小さい進歩の石材コスト-1
  let effCost : CardCost :=
    if p.hasCard 211 then
      match effCost0 with
      | .supply s => .supply { s with stone := if s.stone > 0 then s.stone - 1 else 0 }
      | other     => other
    else effCost0
  let (pPaid, avail', _) ←
    if mp.cardId == 27 && p.hasCard 15 then
      match mp.payment.discountRes with
      | some r =>
        let baseCost : Supply := { wood := 3, stone := 1 }
        let effCost' ← applyOneResDiscount baseCost r
        let sup' ← paySupply p.supply effCost' spec.nameJa
        pure ({ p with supply := sup' }, st.availableMajors, mp.payment.branchChoices)
      | none =>
        payCardCost effCost p st.availableMajors mp.payment.branchChoices mp.payment spec.nameJa
    else
      payCardCost effCost p st.availableMajors mp.payment.branchChoices mp.payment spec.nameJa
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
    | 33 =>
      { pBase with supply := pBase.supply.add .food 2 }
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
    | 14 =>
      match mkImmediateBakePrompt pAfter 14 "パン焼き暖炉 (No.14): 即時パン焼き" with
      | some pr => [pr]
      | none    => []
    | 16 =>
      [{ id := "building-material-16"
         player := p.id
         sourceCard := 16
         description := "建築資材 (No.16): 木材1 または レンガ1 を選ぶ"
         options := [.chooseResource .wood, .chooseResource .clay] }]
    | 27 =>
      match mkImmediateBakePrompt pAfter 27 "木の暖炉 (No.27): 即時パン焼き" with
      | some pr => [pr]
      | none    => []
    | 40 =>
      let targets := validMiniPastureCoords pAfter
      if targets.isEmpty then []
      else
        [{ id := "mini-pasture-40"
           player := p.id
           sourceCard := 40
           description := "小牧場 (No.40): 1マス牧場を設置（木材不要）"
           options := targets.map .buildMiniPasture }]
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
  if sp.occupants.contains p.id then false
  else
    let hof := p.hasCard 159 && isRoomOrFamilyAction sp.id opt
    let fw := p.hasCard 163 && match sp.id with
      | .roundVegetable | .plow1Field | .roundPlowAndSow => true
      | _ => false
    hof || fw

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
  bakedGrain      : Nat := 0
  builtBread      : Bool := false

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
    let gained := sp.accumulated
    let bonus := if p.hasCard 176 then 1 else 0
    let p1 := { p with supply := p.supply.add .wood (gained + bonus) }
    let p2 := if p1.hasCard 152 then { p1 with supply := p1.supply.add .food 1 } else p1
    let basketPr :=
      if p2.hasCard 34 && gained >= 2 then
        [{ id := "basket-34"
           player := p2.id
           sourceCard := 34
           description := "かご (No.34): 木材2を残して食料3を得る（またはパス）"
           options := [.pass, .leaveWoodOnSpace sp.id 2] }]
      else []
    let mushPr :=
      if p2.hasCard 196 && gained >= 1 then
        [{ id := "mushroom-collector-196"
           player := p2.id
           sourceCard := 196
           description := "キノコ探し (No.196): 木材1を残して食料2を得る（またはパス）"
           options := [.pass, .leaveWoodOnSpace sp.id 1] }]
      else []
    pure { mkRes p2 { sp with accumulated := 0 } with prompts := basketPr ++ mushPr }
  | .clay1 | .clay3 =>
    let bonus := if p.hasCard 188 then 2 else 0
    pure (mkRes { p with supply := p.supply.add .clay (sp.accumulated + bonus) } { sp with accumulated := 0 })
  | .reed1 =>
    pure (mkRes { p with supply := p.supply.add .reed sp.accumulated } { sp with accumulated := 0 })
  | .fishing =>
    let baseFood := sp.accumulated
    let p1 := { p with supply := p.supply.add .food baseFood }
    let p2 := if p1.hasCard 12 then
      { p1 with supply := p1.supply.add .food (if st.round >= 8 then 2 else 1) }
    else p1
    let p3 := if p2.hasCard 30 then
      { p2 with supply := p2.supply.add .food 1 |>.add .reed 1 }
    else p2
    let raftPrompts := if p3.hasCard 22 then
      [{ id := "raft-22"
         player := p3.id
         sourceCard := 22
         description := "いかだ (No.22): 食料1 または 葦1 を選ぶ"
         options := [.chooseResource .food, .chooseResource .reed] }]
    else []
    let fishPrompts := if p3.hasCard 161 && baseFood ≥ 1 then
      [{ id := "fisherman-161"
         player := p3.id
         sourceCard := 161
         description := "漁師 (No.161): 累積食料を2倍にする（釣具所有者へ各1支払い）"
         options := [.pass, .fishermanDouble baseFood] }]
    else []
    pure { mkRes p3 { sp with accumulated := 0 } with prompts := fishPrompts ++ raftPrompts }
  | .roundStone1 | .roundStone2 =>
    let p1 := { p with supply := p.supply.add .stone sp.accumulated }
    let p2 := if p1.hasCard 56 then { p1 with supply := p1.supply.add .stone 1 } else p1
    let p3 := if p2.hasCard 210 then { p2 with supply := p2.supply.add .stone 1 } else p2
    pure (mkRes p3 { sp with accumulated := 0 })
  | .reedStoneWood =>
    let s := p.supply.add .reed sp.accumulated |>.add .stone 1 |>.add .wood (if p.hasCard 176 then 2 else 1)
    let s := if p.hasCard 152 then s.add .food 1 else s
    let p1 := { p with supply := s }
    let prompts :=
      if p1.hasCard 210 && p1.supply.food ≥ 1 then
        [{ id := "stone-carrier-210"
           player := p1.id
           sourceCard := 210
           description := "石運び (No.210): 食料1を払って石材1を追加で得る（またはパス）"
           options := [.pass, .confirm] }]
      else []
    pure { mkRes p1 { sp with accumulated := 0 } with prompts := prompts }
  | .roundSheep =>
    let l' := accommodateUpToWithMods p.capacityMods p.farm p.livestock .sheep sp.accumulated
    pure (mkRes { p with livestock := l' } { sp with accumulated := 0 })
  | .roundBoar =>
    let extra := if p.hasCard 206 then 1 else 0
    let l' := accommodateUpToWithMods p.capacityMods p.farm p.livestock .boar (sp.accumulated + extra)
    pure (mkRes { p with livestock := l' } { sp with accumulated := 0 })
  | .roundCattle =>
    let l' := accommodateUpToWithMods p.capacityMods p.farm p.livestock .cattle sp.accumulated
    pure (mkRes { p with livestock := l' } { sp with accumulated := 0 })
  | .dayLaborer =>
    let p1 := { p with supply := p.supply.add .food 2 }
    -- 庭職人 (No.166): 日雇い労働者のたび追加で野菜1
    let p1 := if p1.hasCard 166 then { p1 with supply := p1.supply.add .vegetable 1 } else p1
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
    let p3 := if p2.hasCard 168 then { p2 with supply := p2.supply.add .vegetable 1 } else p2
    pure (mkRes p3)
  | .roundVegetable =>
    let p1 := { p with supply := p.supply.add .vegetable 1 }
    let p2 := if p1.hasCard 147 then { p1 with supply := p1.supply.add .grain 1 } else p1
    pure (mkRes p2)
  | .startingPlayerAndMinor =>
    match opt with
    | .none | .startingPlayer none none =>
      pure (mkRes p sp p.id)
    | .startingPlayer (some mp) none | .playMinor mp =>
      let (p', passLeft, av', addedSpaces, prompts) ← playMinorAction st p mp
      let isBread := ((findCardSpec mp.cardId).map (·.hasBreadIcon)).getD false
      let mPr := (mkMerchantPrompt st p').toList
      pure { player := p', space := sp, startPlayer := p.id, availableMajors := av',
             passLeft := passLeft, addedSpaces := addedSpaces, prompts := prompts ++ mPr, builtBread := isBread }
    | .startingPlayer none (some maj) =>
      let (p', av', bg) ← buyMajorAction st.round st.availableMajors p maj true
      let mPr := (mkMerchantPrompt { st with availableMajors := av' } p').toList
      pure { mkRes p' sp p.id av' with bakedGrain := bg, prompts := mPr, builtBread := majorHasBreadIcon maj.id }
    | _ =>
      throw (.invalidOption "startingPlayerAndMinor requires none, startingPlayer, or playMinor option")
  | .occupationBasic =>
    match opt with
    | .playOccupation cid payment =>
      let fee := if p.occupationsCount == 0 then 0 else 1
      let (p', av', addedSpaces, occPrompts) ← playOccupationAction st p cid fee payment
      let wdPrompts :=
        if p'.hasCard 49 && p'.supply.food + (if p'.hasCard 192 then 2 else 0) >= 2 && !p'.handOccupations.isEmpty then
          [{ id := "writing-desk-49"
             player := p'.id
             sourceCard := 49
             description := "書き机 (No.49): 食料2を払って2枚目の職業を出す（またはパス）"
             options := .pass :: p'.handOccupations.map (fun oid => .playOccupation oid) }]
        else []
      pure { mkRes p' sp st.startPlayer av' with addedSpaces := addedSpaces, prompts := occPrompts ++ wdPrompts }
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
    | .plowField c extra =>
      let p' ← plowMultipleFields p (c :: extra)
      pure (mkRes p')
    | _ =>
      throw (.invalidOption "plow1Field requires plowField(coord) option")
  | .buildRoomsOrStables =>
    match opt with
    | .buildRoomsAndStables rooms stables clayForReed useClaySupports =>
      if rooms.isEmpty && stables.isEmpty then
        throw (.invalidOption "must build at least one room or stable")
      let p1 ← rooms.foldlM (fun acc c => buildSingleRoom acc c clayForReed useClaySupports) p
      let p2 ← stables.foldlM buildSingleStable p1
      pure (mkRes p2)
    | _ =>
      throw (.invalidOption "buildRoomsOrStables requires buildRoomsAndStables option")
  | .build1RoomOrTravelingPlayers =>
    match opt with
    | .none | .build1RoomOrFood none _ _ =>
      let rawFood := sp.accumulated
      -- 踊り手 (No.212): 食料1〜3しか置いていなくても食料4を得る
      let foodAmt := if p.hasCard 212 && rawFood ≥ 1 && rawFood ≤ 3 then 4 else rawFood
      let p1 := { p with supply := p.supply.add .food foodAmt }
      -- 奇術師 (No.167): 小劇場で追加小麦1
      let p2 := if p1.hasCard 167 then { p1 with supply := p1.supply.add .grain 1 } else p1
      let storyPr := if p2.hasCard 169 && foodAmt ≥ 1 then
        [{ id := "storyteller-169"
           player := p2.id
           sourceCard := 169
           description := "昔語り (No.169): 食料1を残して野菜1を得る（またはパス）"
           options := [.pass, .leaveFoodOnSpace sp.id] }]
      else []
      let prompts := storyPr ++ collectTravelingPlayersPrompts st.players p.id
      pure { mkRes p2 { sp with accumulated := 0 } with prompts := prompts }
    | .build1RoomOrFood (some c) clayForReed useClaySupports =>
      let p' ← buildSingleRoom p c clayForReed useClaySupports
      pure (mkRes p')
    | _ =>
      throw (.invalidOption "build1RoomOrTravelingPlayers requires none or build1RoomOrFood option")
  | .roundFamilyGrowth =>
    match opt with
    | .none | .familyGrowth | .familyAndMinor none none =>
      let p' ← growFamily p true
      pure (mkRes p')
    | .familyAndMinor (some mp) none =>
      let p1 ← growFamily p true
      let (p2, passLeft, av', addedSpaces, prompts) ← playMinorAction st p1 mp
      let isBread := ((findCardSpec mp.cardId).map (·.hasBreadIcon)).getD false
      let mPr := (mkMerchantPrompt st p2).toList
      pure { player := p2, space := sp, startPlayer := st.startPlayer, availableMajors := av',
             passLeft := passLeft, addedSpaces := addedSpaces, prompts := prompts ++ mPr, builtBread := isBread }
    | .familyAndMinor none (some maj) =>
      let p1 ← growFamily p true
      let (p2, av', bg) ← buyMajorAction st.round st.availableMajors p1 maj true
      let mPr := (mkMerchantPrompt { st with availableMajors := av' } p2).toList
      pure { mkRes p2 sp st.startPlayer av' with bakedGrain := bg, prompts := mPr, builtBread := majorHasBreadIcon maj.id }
    | _ =>
      throw (.invalidOption "roundFamilyGrowth requires none, familyGrowth, or familyAndMinor option")
  | .roundFamilyNoRoom =>
    match opt with
    | .none | .familyGrowth | .familyAndMinor none none =>
      let p' ← growFamily p false
      pure (mkRes p')
    | .familyAndMinor (some mp) none =>
      let p1 ← growFamily p false
      let (p2, passLeft, av', addedSpaces, prompts) ← playMinorAction st p1 mp
      let isBread := ((findCardSpec mp.cardId).map (·.hasBreadIcon)).getD false
      let mPr := (mkMerchantPrompt st p2).toList
      pure { player := p2, space := sp, startPlayer := st.startPlayer, availableMajors := av',
             passLeft := passLeft, addedSpaces := addedSpaces, prompts := prompts ++ mPr, builtBread := isBread }
    | .familyAndMinor none (some maj) =>
      let p1 ← growFamily p false
      let (p2, av', bg) ← buyMajorAction st.round st.availableMajors p1 maj true
      let mPr := (mkMerchantPrompt { st with availableMajors := av' } p2).toList
      pure { mkRes p2 sp st.startPlayer av' with bakedGrain := bg, prompts := mPr, builtBread := majorHasBreadIcon maj.id }
    | _ =>
      throw (.invalidOption "roundFamilyNoRoom requires none, familyGrowth, or familyAndMinor option")
  | .occupationOrFamilyFromR5 =>
    match opt with
    | .familyGrowth | .familyAndMinor none none =>
      if st.round < 5 then
        throw (.roundRequirementNotMet sp.id 5 st.round)
      let p' ← growFamily p true
      pure (mkRes p')
    | .familyAndMinor (some mp) none =>
      if st.round < 5 then
        throw (.roundRequirementNotMet sp.id 5 st.round)
      let p1 ← growFamily p true
      let (p2, passLeft, av', addedSpaces, prompts) ← playMinorAction st p1 mp
      let isBread := ((findCardSpec mp.cardId).map (·.hasBreadIcon)).getD false
      let mPr := (mkMerchantPrompt st p2).toList
      pure { player := p2, space := sp, startPlayer := st.startPlayer, availableMajors := av',
             passLeft := passLeft, addedSpaces := addedSpaces, prompts := prompts ++ mPr, builtBread := isBread }
    | .familyAndMinor none (some maj) =>
      if st.round < 5 then
        throw (.roundRequirementNotMet sp.id 5 st.round)
      let p1 ← growFamily p true
      let (p2, av', bg) ← buyMajorAction st.round st.availableMajors p1 maj true
      let mPr := (mkMerchantPrompt { st with availableMajors := av' } p2).toList
      pure { mkRes p2 sp st.startPlayer av' with bakedGrain := bg, prompts := mPr, builtBread := majorHasBreadIcon maj.id }
    | .playOccupation cid payment =>
      let fee := if p.occupationsCount < 2 then 1 else 2
      let (p', av', addedSpaces, occPrompts) ← playOccupationAction st p cid fee payment
      let wdPrompts :=
        if p'.hasCard 49 && p'.supply.food + (if p'.hasCard 192 then 2 else 0) >= 2 && !p'.handOccupations.isEmpty then
          [{ id := "writing-desk-49"
             player := p'.id
             sourceCard := 49
             description := "書き机 (No.49): 食料2を払って2枚目の職業を出す（またはパス）"
             options := .pass :: p'.handOccupations.map (fun oid => .playOccupation oid) }]
        else []
      pure { mkRes p' sp st.startPlayer av' with addedSpaces := addedSpaces, prompts := occPrompts ++ wdPrompts }
    | _ =>
      throw (.invalidOption "occupationOrFamilyFromR5 requires playOccupation or familyGrowth option")
  | .roundFences =>
    match opt with
    | .buildFences edges =>
      let p' ← buildFencesAction p edges
      let prompts :=
        if p'.hasCard 207 && p'.stablesInStock > 0 then
          let coords := allCoords.filter fun c =>
            let cell := p'.farm.getCell c
            match cell.tile with
            | .room | .field _ => false
            | _ => !cell.hasStable
          if coords.isEmpty then []
          else [{ id := "stablehand-207"
                  player := p'.id
                  sourceCard := 207
                  description := "厩番 (No.207): 無料の厩1棟を配置（またはパス）"
                  options := .pass :: coords.map .buildFreeStableCoord }]
        else []
      pure { mkRes p' with prompts := prompts }
    | _ =>
      throw (.invalidOption "roundFences requires buildFences(edges) option")
  | .roundMajorOrMinor =>
    match opt with
    | .buyMajor mp =>
      let (p', av', bg) ← buyMajorAction st.round st.availableMajors p mp
      let mPr := (mkMerchantPrompt { st with availableMajors := av' } p').toList
      pure { mkRes p' sp st.startPlayer av' with bakedGrain := bg, prompts := mPr, builtBread := majorHasBreadIcon mp.id }
    | .playMinor mp =>
      let (p', passLeft, av', addedSpaces, prompts) ← playMinorAction st p mp
      let isBread := ((findCardSpec mp.cardId).map (·.hasBreadIcon)).getD false
      let mPr := (mkMerchantPrompt st p').toList
      pure { player := p', space := sp, startPlayer := st.startPlayer, availableMajors := av',
             passLeft := passLeft, addedSpaces := addedSpaces, prompts := prompts ++ mPr, builtBread := isBread }
    | _ =>
      throw (.invalidOption "roundMajorOrMinor requires buyMajor or playMinor option")
  | .roundSowAndBake =>
    match opt with
    | .sowAndBake sows bakes sowCards cardBakes =>
      if sows.isEmpty && bakes.isEmpty && sowCards.isEmpty && cardBakes.isEmpty then
        throw (.invalidOption "sowAndBake requires at least one sow, bake, or virtual sow")
      let p1 ← sowFields p sows
      let p2 ← sowVirtualFields p1 sowCards
      let (p3, totGrain) ← bakeMixed p2 bakes cardBakes
      pure { mkRes p3 with bakedGrain := totGrain }
    | _ =>
      throw (.invalidOption "roundSowAndBake requires sowAndBake option")
  | .roundPlowAndSow =>
    match opt with
    | .plowAndSow optPlow sows sowCards extraPlows =>
      if optPlow.isNone && sows.isEmpty && sowCards.isEmpty && extraPlows.isEmpty then
        throw (.invalidOption "plowAndSow requires a plow or at least one sow")
      let plowCoords := match optPlow with
        | some c => c :: extraPlows
        | none   => extraPlows
      let p1 ← plowMultipleFields p plowCoords
      let p2 ← sowFields p1 sows
      let p3 ← sowVirtualFields p2 sowCards
      pure (mkRes p3)
    | _ =>
      throw (.invalidOption "roundPlowAndSow requires plowAndSow option")
  | .roundRenovation1 =>
    match opt with
    | .none =>
      let p' ← renovateHouse st.round p
      pure (mkRes p')
    | .renovateAndMajor optMp clayForReed skipToStone =>
      let p1 ← renovateHouse st.round p clayForReed skipToStone
      match optMp with
      | none    => pure (mkRes p1)
      | some mp =>
        let (p2, av', bg) ← buyMajorAction st.round st.availableMajors p1 mp
        let mPr := (mkMerchantPrompt { st with availableMajors := av' } p2).toList
        pure { mkRes p2 sp st.startPlayer av' with bakedGrain := bg, prompts := mPr, builtBread := majorHasBreadIcon mp.id }
    | .renovateAndMinor mp clayForReed skipToStone =>
      let p1 ← renovateHouse st.round p clayForReed skipToStone
      let (p2, passLeft, av', addedSpaces, prompts) ← playMinorAction st p1 mp
      let isBread := ((findCardSpec mp.cardId).map (·.hasBreadIcon)).getD false
      let mPr := (mkMerchantPrompt st p2).toList
      pure { player := p2, space := sp, startPlayer := st.startPlayer, availableMajors := av',
             passLeft := passLeft, addedSpaces := addedSpaces, prompts := prompts ++ mPr, builtBread := isBread }
    | _ =>
      throw (.invalidOption "roundRenovation1 requires none, renovateAndMajor, or renovateAndMinor option")
  | .roundRenovation2 =>
    match opt with
    | .none =>
      let p' ← renovateHouse st.round p
      pure (mkRes p')
    | .renovateAndFences edges clayForReed skipToStone =>
      let p1 ← renovateHouse st.round p clayForReed skipToStone
      let p2 ← if edges.isEmpty then pure p1 else buildFencesAction p1 edges
      let prompts :=
        if !edges.isEmpty && p2.hasCard 207 && p2.stablesInStock > 0 then
          let coords := allCoords.filter fun c =>
            let cell := p2.farm.getCell c
            match cell.tile with
            | .room | .field _ => false
            | _ => !cell.hasStable
          if coords.isEmpty then []
          else [{ id := "stablehand-207"
                  player := p2.id
                  sourceCard := 207
                  description := "厩番 (No.207): 無料の厩1棟を配置（またはパス）"
                  options := .pass :: coords.map .buildFreeStableCoord }]
        else []
      pure { mkRes p2 with prompts := prompts }
    | _ =>
      throw (.invalidOption "roundRenovation2 requires none or renovateAndFences option")
  | .cardSpace 164 owner =>
    let gained := sp.accumulated
    let bonus := if p.hasCard 176 then 1 else 0
    let p1 ←
      if p.id == owner then
        pure { p with supply := p.supply.add .wood (gained + bonus) }
      else
        if p.supply.food < 2 then
          throw (.insufficientResources "need 2 food to pay owner of Master Forester (No.164)")
        pure { p with supply := { p.supply with food := p.supply.food - 2 } |>.add .wood (gained + bonus) }
    let p2 := if p1.hasCard 152 then { p1 with supply := p1.supply.add .food 1 } else p1
    let basketPr :=
      if p2.hasCard 34 && gained >= 2 then
        [{ id := "basket-34"
           player := p2.id
           sourceCard := 34
           description := "かご (No.34): 木材2を残して食料3を得る（またはパス）"
           options := [.pass, .leaveWoodOnSpace sp.id 2] }]
      else []
    let mushPr :=
      if p2.hasCard 196 && gained >= 1 then
        [{ id := "mushroom-collector-196"
           player := p2.id
           sourceCard := 196
           description := "キノコ探し (No.196): 木材1を残して食料2を得る（またはパス）"
           options := [.pass, .leaveWoodOnSpace sp.id 1] }]
      else []
    let gift := if p.id == owner then none else some (owner, 2)
    pure { mkRes p2 { sp with accumulated := 0 } with prompts := basketPr ++ mushPr, otherFoodGift := gift }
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
      let bonus := if p.hasCard 188 then 2 else 0
      let p' := { p with supply := { p.supply with food := p.supply.food - 1 } |>.add .clay (5 + bonus) }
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
      let (vfs', sup', harvestedLettuce) := cs.virtualFields.foldl
        (fun (accVf, s, gotLet) vf =>
          if vf.remaining > 0 then
            let gl := gotLet || (cs.cardId == 47 && vf.seed == .vegetable)
            (accVf ++ [{ vf with remaining := vf.remaining - 1 }], s.add vf.seed 1, gl)
          else
            (accVf ++ [vf], s, gotLet))
        ([], accSup, false)
      let counters' :=
        if cs.cardId == 47 then
          let filtered := cs.counters.filter (fun (k, _) => k != "lettuceReady")
          if harvestedLettuce then ("lettuceReady", 1) :: filtered else filtered
        else cs.counters
      (accCs ++ [{ cs with virtualFields := vfs', counters := counters' }], sup'))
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

/-- 家畜繁殖（各種類2頭以上かつカード補正込みで収容可能な空き枠がある場合に+1頭、羊飼い No.203 で羊4頭以上なら+2頭） -/
private def breedLivestock (p : PlayerState) : PlayerState :=
  let mods := p.capacityMods
  let cur := p.livestock
  let cur := if cur.cattle >= 2 then accommodateUpToWithMods mods p.farm cur .cattle 1 else cur
  let cur := if cur.boar   >= 2 then accommodateUpToWithMods mods p.farm cur .boar   1 else cur
  let sheepGain := if p.hasCard 203 && cur.sheep >= 4 then 2 else 1
  let cur := if cur.sheep  >= 2 then accommodateUpToWithMods mods p.farm cur .sheep sheepGain else cur
  { p with livestock := cur }

/-- 指定ラウンドの予約食料（井戸など）・予約資源・予約家畜をプレイヤーへ配布する -/
private def collectScheduled (targetRound : Nat) (p : PlayerState) : PlayerState :=
  let (dueFood, remFood) := p.scheduledFood.partition (fun (r, _) => r == targetRound)
  let foodGained := dueFood.foldl (fun acc (_, amt) => acc + amt) 0
  let (dueRes, remRes) := p.scheduledResources.partition (fun (r, _, _) => r == targetRound)
  let (dueAnim, remAnim) := p.scheduledAnimals.partition (fun (r, _, _) => r == targetRound)
  let sup1 := p.supply.add .food foodGained
  let sup2 := dueRes.foldl (fun s (_, res, amt) => s.add res amt) sup1
  let live2 := dueAnim.foldl (fun l (_, anim, amt) =>
    accommodateUpToWithMods p.capacityMods p.farm l anim amt) p.livestock
  { p with
    supply := sup2
    livestock := live2
    scheduledFood := remFood
    scheduledResources := remRes
    scheduledAnimals := remAnim }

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

/-- ラウンド開始時の割り込みプロンプトを収集（小屋大工 No.178 R11、鋤職人 No.194） -/
private def collectStartOfRoundPrompts (nextRound : Nat) (players : Array PlayerState) :
    List PendingPrompt :=
  let hutPrompts := players.toList.filterMap fun p =>
    if nextRound == 11 && p.hasCard 178 && p.getCardCounter 178 "triggerR11" > 0 && p.farm.houseType != .stone then
      let coords := allCoords.filter fun c =>
        let cell := p.farm.getCell c
        cell.tile == .empty && !cell.hasStable && p.farm.isAdjacentToTile c (· == .room)
      if coords.isEmpty then none
      else
        some {
          id := s!"hut-builder-178-p{p.id.val}"
          player := p.id
          sourceCard := 178
          description := "小屋大工 (No.178): R11 無料で1部屋増築（またはパス）"
          options := .pass :: coords.map .buildFreeRoomCoord
        }
    else none
  let ploughPrompts := players.toList.filterMap fun p =>
    if p.hasCard 194 && p.farm.houseType == .stone && p.supply.food ≥ 1 then
      let targets := validPlowCoords p.farm
      if targets.isEmpty then none
      else
        some {
          id := s!"plough-driver-194-r{nextRound}-p{p.id.val}"
          player := p.id
          sourceCard := 194
          description := "鋤職人 (No.194): 食料1を払って畑1を耕す（またはパス）"
          options := .pass :: targets.map .plowCoord
        }
    else none
  hutPrompts ++ ploughPrompts

/-- 次ラウンド準備または14ラウンド終了時のゲーム終了処理 -/
private def startNextRoundOrEnd (st : GameState) (players : Array PlayerState)
    (clearedSpaces : Array SpaceState) : GameState :=
  let cleaned := players.map (fun p =>
    { p with newborns := 0, usedWorkshops := [], usedHarvestCards := [], crockPendingItem := false })
  if st.round >= 14 then
    { st with
      phase := .gameOver
      players := cleaned
      spaces := clearedSpaces
      choiceQueue := []
      resumeTurnAfterPlayer := none
      resumePhase := none }
  else
    let nextRound := st.round + 1
    let spacesWithNewCard :=
      match st.roundDeck[nextRound - 1]? with
      | some cardId => clearedSpaces.push { id := cardId }
      | none        => clearedSpaces
    let replenished := replenishSpaces spacesWithNewCard
    let ratcatcherActive :=
      (nextRound == 10 || nextRound == 12) && cleaned.any (·.hasCard 198)
    let readyPlayers := cleaned.map (fun p =>
      let p1 := collectScheduled nextRound p
      let workers :=
        if ratcatcherActive && !p1.hasCard 198 && p1.familyMembers ≥ 3 then
          p1.familyMembers - 1
        else
          p1.familyMembers
      { p1 with availableWorkers := workers })
    let startPrompts := collectStartOfRoundPrompts nextRound readyPlayers
    let baseSt : GameState := { st with
      round := nextRound
      phase := .work st.startPlayer
      players := readyPlayers
      spaces := replenished
      choiceQueue := []
      resumeTurnAfterPlayer := none
      resumePhase := none }
    match startPrompts with
    | first :: rest =>
      { baseSt with phase := .awaitingChoice first, choiceQueue := rest }
    | [] => baseSt

/-- ラウンド終了・帰宅・収穫フェーズ開始（または即次ラウンド遷移） -/
private def finishWorkPhase (st : GameState) : GameState :=
  let clearedSpaces := st.spaces.map (fun sp => { sp with occupants := [] })
  if isHarvestRoundNat st.round then
    let playersAfterFields := st.players.map (fun p =>
      { harvestFields p with usedWorkshops := [], usedHarvestCards := [], crockPendingItem := false })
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

/-- 鍋アイコン設備での食料変換に対する スパイス (No.25) / 三つ足やかん (No.19) ボーナスを適用 -/
private def applyPanBonuses (p : PlayerState) (isVegetable : Bool) (count : Nat) : PlayerState :=
  let spiceBonus := if isVegetable && p.hasCard 25 then count else 0
  let (crockBonus, pending') :=
    if p.hasCard 19 then
      let total := count + (if p.crockPendingItem then 1 else 0)
      (total / 2, total % 2 == 1)
    else (0, false)
  { p with
    supply := p.supply.add .food (spiceBonus + crockBonus)
    crockPendingItem := pending' }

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
  | .windmillGrain =>
    if !p.hasCard 17 then
      throw (.insufficientResources "player does not have Windmill (No.17) in play")
    if p.supply.grain < count then
      throw (.insufficientResources s!"need {count} grain, have {p.supply.grain}")
    pure { p with supply := { p.supply with
      grain := p.supply.grain - count
      food  := p.supply.food + count * 2 } }
  | .cook imp item =>
    if !p.majors.contains imp then
      throw (.insufficientResources s!"player does not own {reprStr imp}")
    let some rate := imp.cookRate item
      | throw (.invalidOption s!"{reprStr imp} cannot cook {reprStr item}")
    match item with
    | .vegetable =>
      if p.supply.vegetable < count then
        throw (.insufficientResources s!"need {count} vegetable, have {p.supply.vegetable}")
      pure (applyPanBonuses { p with supply := { p.supply with
        vegetable := p.supply.vegetable - count
        food      := p.supply.food + count * rate } } true count)
    | .sheep =>
      if p.livestock.sheep < count then
        throw (.insufficientResources s!"need {count} sheep, have {p.livestock.sheep}")
      pure (applyPanBonuses { p with
        livestock := { p.livestock with sheep := p.livestock.sheep - count }
        supply := p.supply.add .food (count * rate) } false count)
    | .boar =>
      if p.livestock.boar < count then
        throw (.insufficientResources s!"need {count} boar, have {p.livestock.boar}")
      let p1 := { p with
        livestock := { p.livestock with boar := p.livestock.boar - count }
        supply := p.supply.add .food (count * rate) }
      let p2 := if p1.hasCard 156 then
        p1.setCardCounter 156 "boarCount" (p1.getCardCounter 156 "boarCount" + count)
      else p1
      pure (applyPanBonuses p2 false count)
    | .cattle =>
      if p.livestock.cattle < count then
        throw (.insufficientResources s!"need {count} cattle, have {p.livestock.cattle}")
      pure (applyPanBonuses { p with
        livestock := { p.livestock with cattle := p.livestock.cattle - count }
        supply := p.supply.add .food (count * rate) } false count)
  | .cookCard cid item =>
    if !p.hasCard cid then
      throw (.insufficientResources s!"player does not have card {cid} in play")
    let some spec := findCardSpec cid
      | throw (.invalidOption s!"unknown card {cid}")
    let some (_, rate) := spec.cookRates.find? (fun (it, _) => it == item)
      | throw (.invalidOption s!"card {cid} cannot cook {reprStr item}")
    let pCooked ← match item with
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
        let p1 := { p with
          livestock := { p.livestock with boar := p.livestock.boar - count }
          supply := p.supply.add .food (count * rate) }
        pure (if p1.hasCard 156 then
          p1.setCardCounter 156 "boarCount" (p1.getCardCounter 156 "boarCount" + count)
        else p1)
      | .cattle =>
        if p.livestock.cattle < count then
          throw (.insufficientResources s!"need {count} cattle, have {p.livestock.cattle}")
        pure { p with
          livestock := { p.livestock with cattle := p.livestock.cattle - count }
          supply := p.supply.add .food (count * rate) }
    pure (if spec.hasPanIcon then applyPanBonuses pCooked (item == .vegetable) count else pCooked)
  | .turnerWood =>
    if !p.hasCard 158 then
      throw (.insufficientResources "player does not have Turner (No.158) in play")
    if p.supply.wood < count then
      throw (.insufficientResources s!"need {count} wood for Turner (No.158)")
    pure { p with supply := { p.supply with wood := p.supply.wood - count, food := p.supply.food + count } }
  | .meatSeller item =>
    if !p.hasCard 162 then
      throw (.insufficientResources "player does not have Meat-seller (No.162) in play")
    if !p.ownsOven then
      throw (.insufficientResources "Meat-seller (No.162) requires an oven")
    match item with
    | .sheep =>
      if p.livestock.sheep < count then throw (.insufficientResources s!"need {count} sheep for Meat-seller")
      pure { p with
        livestock := { p.livestock with sheep := p.livestock.sheep - count }
        supply := p.supply.add .food (count * 2) }
    | .boar =>
      if p.livestock.boar < count then throw (.insufficientResources s!"need {count} boar for Meat-seller")
      let p1 := { p with
        livestock := { p.livestock with boar := p.livestock.boar - count }
        supply := p.supply.add .food (count * 3) }
      pure (if p1.hasCard 156 then
        p1.setCardCounter 156 "boarCount" (p1.getCardCounter 156 "boarCount" + count)
      else p1)
    | .cattle =>
      if p.livestock.cattle < count then throw (.insufficientResources s!"need {count} cattle for Meat-seller")
      pure { p with
        livestock := { p.livestock with cattle := p.livestock.cattle - count }
        supply := p.supply.add .food (count * 4) }
    | .vegetable =>
      throw (.invalidOption "Meat-seller (No.162) only converts livestock")
  | .quarrymanStone =>
    if !p.hasCard 209 then
      throw (.insufficientResources "player does not have Quarryman (No.209) in play")
    if p.supply.stone < count then
      throw (.insufficientResources s!"need {count} stone for Quarryman (No.209)")
    pure { p with supply := { p.supply with stone := p.supply.stone - count, food := p.supply.food + count * 2 } }

/-- いつでも発動できるカード能力の適用 -/
private def applyCardAbility (round : Nat) (p : PlayerState) (cardId : CardId) (arg : CardAbilityArg) :
    Except GameError PlayerState := do
  if !p.hasCard cardId then
    throw (.insufficientResources s!"player does not have card {cardId} in play")
  match cardId, arg with
  | 50, .trowelRenovate clayForReed =>
    if p.farm.houseType != .wood then
      throw (.invalidFarmTarget "Builder's Trowel (No.50) can only renovate a wood house to clay")
    renovateHouse round p clayForReed
  | 151, .freeBuildRoom c =>
    if p.isCardUsedOnce 151 then
      throw (.invalidOption "Master Builder (No.151) already used")
    if p.farm.roomCount < 5 then
      throw (.invalidOption "Master Builder (No.151) requires at least 5 rooms")
    let cell := p.farm.getCell c
    if cell.tile != .empty || cell.hasStable then
      throw (.invalidFarmTarget "room target must be an empty cell without a stable")
    if !p.farm.isAdjacentToTile c (· == .room) then
      throw (.invalidFarmTarget "new room must be orthogonally adjacent to an existing room")
    let p1 := { p with farm := p.farm.setCell c { tile := .room, hasStable := false } }
    pure (p1.markCardUsedOnce 151)
  | 171, .dockWorkerTrade fromRes toRes =>
    let isBuildMat (r : Resource) : Bool :=
      r == .wood || r == .clay || r == .reed || r == .stone
    if !isBuildMat fromRes || !isBuildMat toRes || fromRes == toRes then
      throw (.invalidOption "Dock Worker (No.171) trades between two distinct building materials")
    let req := if fromRes == .wood then 3 else 2
    let sup1 ← deductSingleResource p.supply fromRes req "Dock Worker (No.171)"
    pure { p with supply := sup1.add toRes 1 }
  | 184, .grocerBuy =>
    if p.supply.food < 1 then
      throw (.insufficientResources "need 1 food for Grocer (No.184)")
    let some idx := p.cardStates.findIdx? (fun cs => cs.cardId == 184)
      | throw (.invalidOption "Grocer (No.184) stock is empty")
    let cs := p.cardStates[idx]!
    match cs.resourceStack with
    | [] => throw (.invalidOption "Grocer (No.184) stock is empty")
    | top :: rest =>
      let cs' := { cs with resourceStack := rest }
      pure { p with
        supply := { p.supply with food := p.supply.food - 1 } |>.add top 1
        cardStates := p.cardStates.set idx cs' }
  | 185, .clayFirer bulk =>
    let (clayReq, stoneGain) := if bulk then (3, 2) else (2, 1)
    if p.supply.clay < clayReq then
      throw (.insufficientResources s!"need {clayReq} clay for Clay Firer (No.185)")
    pure { p with supply := { p.supply with clay := p.supply.clay - clayReq, stone := p.supply.stone + stoneGain } }
  | 186, .claySellerRes res =>
    match res with
    | .reed =>
      if p.supply.clay < 2 then throw (.insufficientResources "need 2 clay for reed (Clay Seller)")
      pure { p with supply := { p.supply with clay := p.supply.clay - 2, reed := p.supply.reed + 1 } }
    | .stone =>
      if p.supply.clay < 3 then throw (.insufficientResources "need 3 clay for stone (Clay Seller)")
      pure { p with supply := { p.supply with clay := p.supply.clay - 3, stone := p.supply.stone + 1 } }
    | _ => throw (.invalidOption "Clay Seller (No.186) only trades clay for reed or stone")
  | 186, .claySellerAnimal anim =>
    let clayReq := match anim with | .sheep => 2 | .boar => 3 | .cattle => 4
    if p.supply.clay < clayReq then
      throw (.insufficientResources s!"need {clayReq} clay for {reprStr anim} (Clay Seller)")
    let candidate := p.livestock.add anim 1
    if !canAccommodateWithMods p.capacityMods p.farm candidate then
      throw (.invalidFarmTarget "no capacity for animal bought via Clay Seller (No.186)")
    pure { p with supply := { p.supply with clay := p.supply.clay - clayReq }, livestock := candidate }
  | 191, .freeBuildRoom c =>
    if p.isCardUsedOnce 191 then
      throw (.invalidOption "Mason (No.191) already used")
    if p.farm.houseType != .stone || p.farm.roomCount < 4 then
      throw (.invalidOption "Mason (No.191) requires a stone house with at least 4 rooms")
    let cell := p.farm.getCell c
    if cell.tile != .empty || cell.hasStable then
      throw (.invalidFarmTarget "room target must be an empty cell without a stable")
    if !p.farm.isAdjacentToTile c (· == .room) then
      throw (.invalidFarmTarget "new room must be orthogonally adjacent to an existing room")
    let p1 := { p with farm := p.farm.setCell c { tile := .room, hasStable := false } }
    pure (p1.markCardUsedOnce 191)
  | _, _ =>
    throw (.invalidOption s!"unsupported card ability for card {cardId}")

/-- 収穫食料供給フェーズ各1回発動できるカード能力の適用 -/
private def applyHarvestCard (players : Array PlayerState) (p : PlayerState) (cardId : CardId)
    (arg : HarvestCardArg) : Except GameError (Array PlayerState × List PendingPrompt) := do
  if !p.hasCard cardId then
    throw (.insufficientResources s!"player does not have card {cardId} in play")
  if p.usedHarvestCards.contains cardId then
    throw (.invalidOption s!"card {cardId} already used in this harvest")
  match cardId, arg with
  | 47, .none =>
    if p.getCardCounter 47 "lettuceReady" == 0 then
      throw (.invalidOption "Lettuce Patch (No.47) did not harvest a vegetable this harvest")
    if p.supply.vegetable < 1 then
      throw (.insufficientResources "need 1 vegetable for Lettuce Patch (No.47)")
    let p1 := p.setCardCounter 47 "lettuceReady" 0
    let p2 := { p1 with
      supply := { p1.supply with vegetable := p1.supply.vegetable - 1, food := p1.supply.food + 4 }
      usedHarvestCards := 47 :: p1.usedHarvestCards }
    pure (players.set! p.id.val p2, [])
  | 150, .bakerBake bakes =>
    if !p.ownsBreadImprovement then
      throw (.invalidOption "Baker (No.150) requires a bread improvement")
    let (p1, totGrain) ← bakeEquipmentRaw p bakes
    let p2 := { p1 with usedHarvestCards := 150 :: p1.usedHarvestCards }
    let (players1, prompts) := applyBakeGlobalEffects (players.set! p.id.val p2) p.id totGrain
    pure (players1, prompts)
  | 154, .none =>
    if p.supply.grain < 1 then
      throw (.insufficientResources "need 1 grain for Master Brewer (No.154)")
    let p2 := { p with
      supply := { p.supply with grain := p.supply.grain - 1, food := p.supply.food + 3 }
      usedHarvestCards := 154 :: p.usedHarvestCards }
    pure (players.set! p.id.val p2, [])
  | 183, .none =>
    if p.supply.reed < 1 then
      throw (.insufficientResources "need 1 reed for Basketmaker (No.183)")
    let p2 := { p with
      supply := { p.supply with reed := p.supply.reed - 1, food := p.supply.food + 3 }
      usedHarvestCards := 183 :: p.usedHarvestCards }
    pure (players.set! p.id.val p2, [])
  | 214, .none =>
    if p.supply.clay < 1 then
      throw (.insufficientResources "need 1 clay for Potter (No.214)")
    let p2 := { p with
      supply := { p.supply with clay := p.supply.clay - 1, food := p.supply.food + 2 }
      usedHarvestCards := 214 :: p.usedHarvestCards }
    pure (players.set! p.id.val p2, [])
  | 338, .feedPellets anim =>
    if p.supply.vegetable < 1 then
      throw (.insufficientResources "need 1 vegetable for Feed Pellets (No.338)")
    let hasAnim := match anim with
      | .sheep  => p.livestock.sheep ≥ 1
      | .boar   => p.livestock.boar ≥ 1
      | .cattle => p.livestock.cattle ≥ 1
    if !hasAnim then
      throw (.invalidOption s!"must already own at least 1 {reprStr anim} for Feed Pellets (No.338)")
    let candidate := p.livestock.add anim 1
    if !canAccommodateWithMods p.capacityMods p.farm candidate then
      throw (.invalidFarmTarget "no room to house the extra animal from Feed Pellets (No.338)")
    let p2 := { p with
      supply := { p.supply with vegetable := p.supply.vegetable - 1 }
      livestock := candidate
      usedHarvestCards := 338 :: p.usedHarvestCards }
    pure (players.set! p.id.val p2, [])
  | _, _ =>
    throw (.invalidOption s!"unsupported harvest card {cardId}")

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

/-- 収穫フェーズ中の工房食料変換（各収穫・各工房につき1回まで、かんな No.26 対応） -/
private def applyWorkshopHarvest (p : PlayerState) (workshop : MajorImprovementId)
    (planeExtraWood : Bool := false) : Except GameError PlayerState := do
  if !p.majors.contains workshop then
    throw (.insufficientResources s!"player does not own {reprStr workshop}")
  if p.usedWorkshops.contains workshop then
    throw (.invalidOption s!"{reprStr workshop} already used in this harvest")
  let some (res, foodGain) := workshop.harvestWorkshopSpec
    | throw (.invalidOption s!"{reprStr workshop} is not a harvest workshop")
  let supAfter ← match res with
    | .wood =>
      if p.hasCard 26 && planeExtraWood then
        if p.supply.wood < 2 then throw (.insufficientResources "need 2 wood for joinery with Plane")
        pure { p.supply with wood := p.supply.wood - 2, food := p.supply.food + foodGain + 2 }
      else if p.hasCard 26 then
        if p.supply.wood < 1 then throw (.insufficientResources "need 1 wood for joinery")
        pure { p.supply with wood := p.supply.wood - 1, food := p.supply.food + foodGain + 1 }
      else
        if planeExtraWood then throw (.invalidOption "planeExtraWood requires Plane (No.26)")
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

/-- 選択肢がプロンプトで許可されているか判定（`playOccupation` は payment 差分、`bakeBread` は設備選択を許容） -/
private def choiceAllowed (opts : List ChoiceOption) (choice : ChoiceOption) : Bool :=
  match choice with
  | .playOccupation cid _ =>
    opts.any fun o => match o with | .playOccupation oc _ => oc == cid | _ => false
  | .bakeBread _ =>
    opts.any fun o => match o with | .bakeBread _ => true | _ => false
  | .playMinorChoice mp =>
    opts.any fun o => match o with | .playMinorChoice omp => omp.cardId == mp.cardId | _ => false
  | .buyMajorChoice mj =>
    opts.any fun o => match o with | .buyMajorChoice omj => omj.id == mj.id | _ => false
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
  let (p', av', spaces', extraPrompts, extraPlayers) ← match prompt.sourceCard, choice with
    | 11, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 11, .plowCoord c =>
      let p1 ← plowSingleField p c
      pure (p1, st.availableMajors, st.spaces, [], st.players)
    | 14, .pass | 27, .pass | 149, .pass | 150, .pass =>
      pure (p, st.availableMajors, st.spaces, [], st.players)
    | 14, .bakeBread bakes | 27, .bakeBread bakes | 149, .bakeBread bakes | 150, .bakeBread bakes =>
      let (p1, totGrain) ← bakeEquipmentRaw p bakes
      let pls0 := st.players.set! player.val p1
      let (pls1, bp) := applyBakeGlobalEffects pls0 player totGrain
      -- Prevent infinite self-trigger when resolving 149
      let bp' := if prompt.sourceCard == 149 then [] else bp
      pure (pls1[player.val]!, st.availableMajors, st.spaces, bp', pls1)
    | 16, .chooseResource r | 22, .chooseResource r | 42, .chooseResource r | 202, .chooseResource r =>
      pure ({ p with supply := p.supply.add r 1 }, st.availableMajors, st.spaces, [], st.players)
    | 34, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 34, .leaveWoodOnSpace spId amt =>
      if p.supply.wood < amt then
        throw (.insufficientResources s!"need {amt} wood to leave for Basket (No.34)")
      let spaces1 := st.spaces.map (fun sp =>
        if sp.id == spId then { sp with accumulated := sp.accumulated + amt } else sp)
      pure ({ p with supply := { p.supply with wood := p.supply.wood - amt, food := p.supply.food + 3 } },
            st.availableMajors, spaces1, [], st.players)
    | 40, .buildMiniPasture c =>
      let p1 ← buildMiniPastureAction p c
      pure (p1, st.availableMajors, st.spaces, [], st.players)
    | 49, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 49, .playOccupation cid payment =>
      let (p1, av1, addedSp, occPr) ← playOccupationAction st p cid 2 payment
      let sp1 := addedSp.foldl (fun acc ns => acc.push ns) st.spaces
      pure (p1, av1, sp1, occPr, st.players)
    | 52, .pass | 207, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 52, .buildFreeStableCoord c | 207, .buildFreeStableCoord c =>
      if p.stablesInStock == 0 then
        throw (.insufficientResources "no stables left in stock")
      let cell := p.farm.getCell c
      match cell.tile with
      | .room    => throw (.invalidFarmTarget "cannot build a stable on a room")
      | .field _ => throw (.invalidFarmTarget "cannot build a stable on a field")
      | _        =>
        if cell.hasStable then
          throw (.invalidFarmTarget "cell already has a stable")
        let builtBefore := 4 - p.stablesInStock
        let farm' := p.farm.setCell c { cell with hasStable := true }
        let p1 := { p with farm := farm', stablesInStock := p.stablesInStock - 1 }
        pure (applyStockmanReward p1 builtBefore (builtBefore + 1), st.availableMajors, st.spaces, [], st.players)
    | 55, .buildFreeRoomCoord c =>
      let cell := p.farm.getCell c
      if cell.tile != .empty || cell.hasStable then
        throw (.invalidFarmTarget "room target must be an empty cell without a stable")
      if !p.farm.isAdjacentToTile c (· == .room) then
        throw (.invalidFarmTarget "new room must be orthogonally adjacent to an existing room")
      let farm' := p.farm.setCell c { tile := .room, hasStable := false }
      pure ({ p with farm := farm' }, st.availableMajors, st.spaces, [], st.players)
    | 161, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 161, .fishermanDouble extraFood =>
      let p1 := { p with supply := p.supply.add .food extraFood }
      let (pPaid, plsPaid) ← st.players.foldlM (fun (accP, accPls) opp => do
        if opp.id == player then pure (accP, accPls)
        else
          let cnt := fishingToolIds.foldl (fun n cid => if opp.hasCard cid then n + 1 else n) 0
          if cnt == 0 then pure (accP, accPls)
          else
            if accP.supply.food < cnt then
              throw (.insufficientResources s!"need {cnt} food to pay fishing-tool owner for Fisherman (No.161)")
            let accP' := { accP with supply := { accP.supply with food := accP.supply.food - cnt } }
            let accPls' := accPls.modify opp.id.val (fun op => { op with supply := op.supply.add .food cnt })
            pure (accP', accPls')
      ) (p1, st.players)
      pure (pPaid, st.availableMajors, st.spaces, [], plsPaid)
    | 169, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 169, .leaveFoodOnSpace spId =>
      if p.supply.food < 1 then
        throw (.insufficientResources "need 1 food to leave for Storyteller (No.169)")
      let spaces1 := st.spaces.map (fun sp =>
        if sp.id == spId then { sp with accumulated := sp.accumulated + 1 } else sp)
      pure ({ p with supply := { p.supply with food := p.supply.food - 1, vegetable := p.supply.vegetable + 1 } },
            st.availableMajors, spaces1, [], st.players)
    | 173, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 173, .playOccupation cid payment =>
      let (p1, av1, addedSp, occPr) ← playOccupationAction st p cid 0 payment
      let sp1 := addedSp.foldl (fun acc ns => acc.push ns) st.spaces
      pure (p1, av1, sp1, occPr, st.players)
    | 178, .pass =>
      pure (p.setCardCounter 178 "triggerR11" 0, st.availableMajors, st.spaces, [], st.players)
    | 178, .buildFreeRoomCoord c =>
      let cell := p.farm.getCell c
      if cell.tile != .empty || cell.hasStable then
        throw (.invalidFarmTarget "room target must be an empty cell without a stable")
      if !p.farm.isAdjacentToTile c (· == .room) then
        throw (.invalidFarmTarget "new room must be orthogonally adjacent to an existing room")
      let p1 := { p with farm := p.farm.setCell c { tile := .room, hasStable := false } }
      pure (p1.setCardCounter 178 "triggerR11" 0, st.availableMajors, st.spaces, [], st.players)
    | 179, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 179, .playMinorChoice mp =>
      let sup1 ← paySupply p.supply { food := 1 } "Merchant (No.179)"
      let pFee := { p with supply := sup1 }
      let (p1, passLeft, av1, addedSp, minPr) ← playMinorAction st pFee mp
      let sp1 := addedSp.foldl (fun acc ns => acc.push ns) st.spaces
      let pls0 := applyPassLeft (st.players.set! player.val p1) passLeft
      let isBread := ((findCardSpec mp.cardId).map (·.hasBreadIcon)).getD false
      let pls1 := applyCharcoalBurner pls0 isBread
      pure (pls1[player.val]!, av1, sp1, minPr, pls1)
    | 179, .buyMajorChoice mj =>
      let sup1 ← paySupply p.supply { food := 1 } "Merchant (No.179)"
      let pFee := { p with supply := sup1 }
      let (p1, av1, bg) ← buyMajorAction st.round st.availableMajors pFee mj
      let pls0 := applyCharcoalBurner (st.players.set! player.val p1) (majorHasBreadIcon mj.id)
      let (pls1, bp) := applyBakeGlobalEffects pls0 player bg
      pure (pls1[player.val]!, av1, st.spaces, bp, pls1)
    | 180, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 180, .sowVegCoord c =>
      let p1 ← sowFields p [(c, .vegetable)]
      pure (p1, st.availableMajors, st.spaces, [], st.players)
    | 180, .sowVirtualCard cid =>
      let p1 ← sowVirtualFields p [cid]
      pure (p1, st.availableMajors, st.spaces, [], st.players)
    | 194, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 194, .plowCoord c =>
      let sup1 ← paySupply p.supply { food := 1 } "Plough Driver (No.194)"
      let p1 ← plowSingleField { p with supply := sup1 } c
      pure (p1, st.availableMajors, st.spaces, [], st.players)
    | 196, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 196, .leaveWoodOnSpace spId amt =>
      if p.supply.wood < amt then
        throw (.insufficientResources s!"need {amt} wood to leave for Mushroom Collector (No.196)")
      let spaces1 := st.spaces.map (fun sp =>
        if sp.id == spId then { sp with accumulated := sp.accumulated + amt } else sp)
      pure ({ p with supply := { p.supply with wood := p.supply.wood - amt, food := p.supply.food + 2 } },
            st.availableMajors, spaces1, [], st.players)
    | 210, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 210, .confirm =>
      let sup1 ← paySupply p.supply { food := 1 } "Stone Carrier (No.210)"
      pure ({ p with supply := sup1.add .stone 1 }, st.availableMajors, st.spaces, [], st.players)
    | 249, .pass => pure (p, st.availableMajors, st.spaces, [], st.players)
    | 249, .playOccupation cid payment =>
      let (p1, av1, addedSp, occPr) ← playOccupationAction st p cid 1 payment
      let sp1 := addedSp.foldl (fun acc ns => acc.push ns) st.spaces
      pure (p1, av1, sp1, occPr, st.players)
    | 337, .takeClayOrPoints false =>
      pure ({ p with supply := p.supply.add .clay 5 }, st.availableMajors, st.spaces, [], st.players)
    | 337, .takeClayOrPoints true =>
      pure ({ p with bonusPointsEarned := p.bonusPointsEarned + 2 }, st.availableMajors, st.spaces, [], st.players)
    | _, _ =>
      throw (.invalidOption s!"unhandled prompt resolution for card {prompt.sourceCard}")
  let st1 := { st with
    players := maybeTriggerPastor (extraPlayers.set! player.val p')
    availableMajors := av'
    spaces := spaces' }
  match extraPrompts ++ st.choiceQueue with
  | next :: rest =>
    pure { st1 with phase := .awaitingChoice next, choiceQueue := rest }
  | [] =>
    match st.resumePhase with
    | some ph =>
      pure { st1 with phase := ph, choiceQueue := [], resumePhase := none, resumeTurnAfterPlayer := none }
    | none =>
      match st.resumeTurnAfterPlayer with
      | some lastP => pure (resumeAfterTurn st1 lastP)
      | none       => pure { st1 with phase := .work st1.startPlayer, choiceQueue := [], resumePhase := none }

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
    | .useCardAbility player cid arg => do
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      let p' ← applyCardAbility st.round p cid arg
      let pls' := maybeTriggerPastor (st.players.set! player.val p')
      pure { st with players := pls' }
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
    | .useCardAbility player cid arg => do
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      let p' ← applyCardAbility st.round p cid arg
      let pls' := maybeTriggerPastor (st.players.set! player.val p')
      pure { st with players := pls' }
    | .useHarvestCard player cid arg => do
      if player != expected then
        throw (.notYourTurn expected player)
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      let (players', prompts) ← applyHarvestCard st.players p cid arg
      let st1 := { st with players := players' }
      match prompts with
      | first :: rest =>
        pure { st1 with
          phase := .awaitingChoice first
          choiceQueue := rest
          resumeTurnAfterPlayer := none
          resumePhase := some (.harvestFeeding expected) }
      | [] =>
        pure st1
    | .useWorkshopHarvest player workshop planeExtraWood => do
      if player != expected then
        throw (.notYourTurn expected player)
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      let p' ← applyWorkshopHarvest p workshop planeExtraWood
      pure { st with players := st.players.set! player.val p' }
    | .confirmFeeding player => do
      if player != expected then
        throw (.notYourTurn expected player)
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      let fed := { feedPlayer p with crockPendingItem := false }
      let players' := st.players.set! player.val fed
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
    | .useCardAbility player cid arg => do
      let some p := st.players[player.val]?
        | throw (.invalidOption s!"player {player.val} missing")
      let p' ← applyCardAbility st.round p cid arg
      let pls' := maybeTriggerPastor (st.players.set! player.val p')
      pure { st with players := pls' }
    | .useHarvestCard .. =>
      .error (.invalidOption "useHarvestCard is only allowed during harvestFeeding phase")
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
      let pDone := { res.player with availableWorkers := res.player.availableWorkers - 1, crockPendingItem := false }
      let spDone := { res.space with occupants := res.space.occupants ++ [player] }
      let players0 := st.players.set! player.val pDone
      let players1 := applyPassLeft players0 res.passLeft
      let players2 := match res.otherFoodGift with
        | some (target, amt) =>
          players1.modify target.val (fun tp => { tp with supply := tp.supply.add .food amt })
        | none => players1
      let players3 := maybeTriggerPastor (applyCharcoalBurner players2 res.builtBread)
      let (players', bakePrompts) := applyBakeGlobalEffects players3 player res.bakedGrain
      let spaces0 := st.spaces.set! spIdx spDone
      let spaces' := res.addedSpaces.foldl (fun acc ns => acc.push ns) spaces0
      let st' := { st with
        players := players'
        spaces := spaces'
        startPlayer := res.startPlayer
        availableMajors := res.availableMajors }
      match res.prompts ++ bakePrompts with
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
