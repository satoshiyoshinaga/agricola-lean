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
  /-- 指定ラウンド開始時に使えるゲストワーカー予約（ゲスト No.73 等） -/
  scheduledGuests    : List Nat := []
  /-- ラウンド14にアクションへ置いた家族数（ゲスト含む、共同体長 No.227 用） -/
  r14WorkersPlaced   : Nat := 0
  /-- 投げ縄（No.88）状態: 0=非活性, 1=1人目待ち, 2=2人目自由, 3=2人目は羊/猪/牛必須 -/
  lassoState               : Nat := 0
  /-- 柵運び（No.265）の柵到着予定ラウンド一覧 -/
  scheduledFenceDeliveries : List Nat := []
  /-- 温室（No.117）の野菜取得予定ラウンド一覧 -/
  scheduledGreenhouse      : List Nat := []
  /-- 焼き串（No.109）今収穫の使用済みフラグ -/
  spitRoastUsed            : Bool := false
  /-- 葦の家（No.138）に仮住まいしている家族コマがいるか -/
  reedHutMember            : Bool := false
  /-- 鋤手（No.293）の畑耕作予定ラウンド一覧 -/
  scheduledPlows           : List Nat := []
  /-- 家畜主（No.305）の家畜購入予定 `(targetRound, animal)` -/
  scheduledAnimalHandler   : List (Nat × Animal) := []
  /-- 彫刻家（No.301）の今ラウンド木材-1使用済みフラグ -/
  woodCarverUsed           : Bool := false
  /-- 柵見張り（No.312）の今ラウンド使用済みフラグ -/
  fenceOverseerUsed        : Bool := false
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

/-- 暖炉系設備（レンガ暖炉・石の暖炉・パン焼き暖炉・木の暖炉等）を所有しているか -/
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

/-- 収穫時の食料供給に必要な基本食料数（カード補正なし、葦の家 No.138 対応） -/
def PlayerState.requiredFood (p : PlayerState) : Nat :=
  let extra := if p.reedHutMember then 1 else 0
  2 * (p.familyMembers - p.newborns + extra) + p.newborns

/-- カード効果（コック No.181 等）を反映した実際の必要食料数（葦の家 No.138 対応） -/
def PlayerState.effectiveRequiredFood (p : PlayerState) : Nat :=
  let extra := if p.reedHutMember then 1 else 0
  let adults := p.familyMembers - p.newborns + extra
  if p.hasCard 181 then
    Nat.min adults 2 + (p.familyMembers + extra)
  else
    2 * adults + p.newborns

/-- カード効果（家畜庭 No.58・角笛 No.29・水飲み場 No.59・動物園 No.102・ヤギ No.120・森の牧場 No.145・厩作り No.208・家畜守 No.216・調教師 No.306 等）を反映した家畜収容補正 -/
def PlayerState.capacityMods (p : PlayerState) : CapacityModifiers :=
  { housePetSlots       := if p.hasCard 120 then 0 else if p.hasCard 306 then p.farm.roomCount else 1
    extraAnySlots       := if p.hasCard 58 then 2 else 0
    extraTypedSlots     := if p.hasCard 102 then { sheep := 1, boar := 1, cattle := 1 } else {}
    shepherdPipeActive  := p.hasCard 29
    smallholderActive   := p.hasCard 286
    drinkingTroughCount := if p.hasCard 59 then 1 else 0
    stablemasterActive  := p.hasCard 208
    animalKeeperActive  := p.hasCard 216
    unlimitedBoar       := p.hasCard 145 }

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

/-- 公開されているアクションスペース1マスの状態（相乗り占有・スペース上ボーナス食料対応） -/
structure SpaceState where
  id          : ActionSpaceId
  accumulated : Nat := 0
  occupants   : List PlayerId := []
  bonusFood   : Nat := 0
  bonusWood   : Nat := 0
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 大進歩購入オプション（かまど→調理場アップグレード、暖炉の即時パン焼き、任意資材割引対応） -/
structure MajorPurchase where
  id            : MajorImprovementId
  upgradeFrom   : Option MajorImprovementId := none
  immediateBake : List (MajorImprovementId × Nat) := []
  discountRes   : Option Resource := none
  discountRes2  : List Resource := []
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 小さい進歩プレイオプション -/
structure MinorPlay where
  cardId  : CardId
  payment : CostPayment := {}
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
  | sowAndBake (sows : List (Coord × CropKind)) (bakes : List (MajorImprovementId × Nat)) (sowCards : List CardId := []) (cardBakes : List (CardId × Nat) := []) (serfTradeToVeg : Bool := false)
  | plowAndSow (plow : Option Coord) (sows : List (Coord × CropKind)) (sowCards : List CardId := []) (extraPlows : List Coord := [])
  | renovateAndMajor (purchase : Option MajorPurchase := none) (clayForReed : Nat := 0) (skipToStone : Bool := false)
  | renovateAndMinor (play : MinorPlay) (clayForReed : Nat := 0) (skipToStone : Bool := false)
  | renovateAndFences (fences : List FenceEdge := []) (clayForReed : Nat := 0) (skipToStone : Bool := false)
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
  | jugglerDouble (extraFood : Nat)
  | bidCornProfiteer (seller : PlayerId)
  | leaveWoodForBoar (space : ActionSpaceId) (amount : Nat)
  | buyExtraAnimal (anim : Animal)
  | markSpace (space : ActionSpaceId)
  | buildFencesChoice (edges : List FenceEdge)
  | sowFieldsChoice (sows : List (Coord × CropKind)) (sowCards : List CardId := [])
  | playOccupation (cardId : CardId) (payment : CostPayment := {})
  | playMinorChoice (play : MinorPlay)
  | buyMajorChoice (purchase : MajorPurchase)
  | sowVegCoord (coord : Coord)
  | sowVirtualCard (cardId : CardId)
  | takeClayOrPoints (takePoints : Bool)
  | takeFoodOrPoints (takePoints : Bool)
  | buyResourceFrom (seller : PlayerId) (res : Resource) (amount : Nat) (foodCost : Nat)
  | pieceworkerBuy (res : Resource)
  | wetNurseGrow (count : Nat)
  | acrobatMove (space : ActionSpaceId) (opt : PlacementOption := .none)
  | distributeWood (eachAmt : Nat)
  | countrymanMove (space : ActionSpaceId) (opt : PlacementOption := .none)
  | buyAnimalPair (anim : Animal)
  | placeBonusFood (space : ActionSpaceId)
  | animalTrainerBuy (anim : Animal)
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
  feedingQueue          : List PlayerId := []
  feedingQueueActive    : Bool := false
  pendingRoundEnd       : Bool := false
  pendingWorkEnd        : Bool := false
  cornProfiteerPending  : Option PlayerId := none
  roundFirstReedTaken   : Bool := false
  roundFirstStoneTaken  : Bool := false
  tasterFirstPlayer     : Option PlayerId := none
  tasterReturnToStart   : Bool := false
  fenceBuilderMarks     : List (PlayerId × ActionSpaceId) := []
  minorDrawPile         : List CardId := []
  /-- 席順（seat 0..4 に座る元参加者インデックス 0..4；seat 0 がスタートプレイヤー） -/
  seatOrder             : Array Nat := #[0, 1, 2, 3, 4]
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
  let (seatList, _) := shuffleList ([0, 1, 2, 3, 4] : List Nat) (nextRand (seed + 53))
  let (occShuf, rng1) := shuffleList occPool (nextRand (seed + 101))
  let (minorShuf, _) := shuffleList minorPool rng1
  let perOcc := Nat.min 7 (occShuf.length / 5)
  let perMinor := Nat.min 7 (minorShuf.length / 5)
  let minorPile := minorShuf.drop (5 * perMinor)
  let players' := base.players.map fun p =>
    let occHand := (occShuf.drop (p.id.val * perOcc)).take perOcc
    let minHand := (minorShuf.drop (p.id.val * perMinor)).take perMinor
    if useDraft then
      { p with draftOccPack := occHand, draftMinorPack := minHand, draftPicked := false }
    else
      { p with handOccupations := occHand, handMinors := minHand }
  let startPhase := if useDraft && (perOcc > 0 || perMinor > 0) then .draft 1 else .work base.startPlayer
  { base with players := players', phase := startPhase, minorDrawPile := minorPile, seatOrder := seatList.toArray }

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
  | butcher (item : CookItem)
  | tinsmithClay (wellPair : Bool := false)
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
  | activateLasso
  | cornProfiteer
  | placePeltsFood (count : Nat)
  | placeBasinWood (count : Nat)
  | sheepFarmerTrade
  | stoneBreakerRenovate (clayForReed : Nat := 0)
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 収穫フェーズ各1回発動できるカード能力の引数 -/
inductive HarvestCardArg where
  | none
  | feedPellets (anim : Animal)
  | bakerBake (bakes : List (EquipmentRef × Nat))
  | handMill (grainCount : Nat)
  | cornStorehouse (coords : List Coord)
  | harvestHelper (target : PlayerId) (coord : Coord)
  | cabinetmaker (planeExtraWood : Bool := false)
  | sawmill (planeExtraWood : Bool := false)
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

end Agricola
