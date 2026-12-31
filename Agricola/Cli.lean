import Agricola.Game
import Lean.Data.Json

namespace Agricola

open Lean (Json ToJson FromJson toJson fromJson?)

/-- フロントエンド描画用の1プレイヤー派生情報付きビュー（全情報） -/
structure PlayerView where
  state        : PlayerState
  pastures     : List PastureInfo
  allocation   : Option AnimalAllocation
  requiredFood : Nat
  scoreSummary : ScoreSummary
  totalScore   : Int
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- フロントエンド描画用のゲーム全体ビュー（ルール計算を Web 側で二重実装しないため同梱） -/
structure GameView where
  state       : GameState
  playerViews : Array PlayerView
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- Firestore 公開ドキュメント用：非公開手札・ドラフトパックの中身をマスクしたビュー -/
structure PublicPlayerView where
  id                  : PlayerId
  supply              : Supply
  livestock           : Livestock
  farm                : Farm
  familyMembers       : Nat
  availableWorkers    : Nat
  newborns            : Nat
  stablesInStock      : Nat
  fencesInStock       : Nat
  beggingCards        : Nat
  occupationsCount    : Nat
  majors              : List MajorImprovementId
  scheduledFood       : List (Nat × Nat)
  scheduledResources  : List (Nat × Resource × Nat)
  scheduledAnimals    : List (Nat × Animal × Nat)
  usedWorkshops       : List MajorImprovementId
  usedHarvestCards    : List CardId
  playedOccupations   : List CardId
  playedMinors        : List CardId
  cardStates          : List CardRuntimeState
  bonusPointsEarned   : Int
  handOccupationCount : Nat
  handMinorCount      : Nat
  draftOccCount       : Nat
  draftMinorCount     : Nat
  draftPicked         : Bool
  pastures            : List PastureInfo
  allocation          : Option AnimalAllocation
  requiredFood        : Nat
  scoreSummary        : ScoreSummary
  totalScore          : Int
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- Firestore 公開ドキュメント用：全プレイヤーに配信して安全な公開ゲームビュー -/
structure PublicGameView where
  round           : Nat
  phase           : Phase
  startPlayer     : PlayerId
  spaces          : Array SpaceState
  roundDeck       : Array ActionSpaceId
  availableMajors : List MajorImprovementId
  seatOrder       : Array Nat := #[0, 1, 2, 3, 4]
  playerViews     : Array PublicPlayerView
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- Firestore 本人限定サブコレクション用：各プレイヤー本人にのみ配信する手札・ドラフト・割込プロンプトビュー -/
structure PrivateHandView where
  player          : PlayerId
  handOccupations : List CardId
  handMinors      : List CardId
  draftOccPack    : List CardId
  draftMinorPack  : List CardId
  draftPicked     : Bool
  activePrompt    : Option PendingPrompt := none
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- `PlayerState` から描画用 `PlayerView` を構築する -/
def mkPlayerView (p : PlayerState) (allPlayers : Array PlayerState := #[p]) : PlayerView :=
  let summary := p.scoreSummaryInGame allPlayers
  { state        := p
    pastures     := p.farm.pastures
    allocation   := findAllocationWithMods p.capacityMods p.farm p.livestock
    requiredFood := p.effectiveRequiredFood
    scoreSummary := summary
    totalScore   := totalScore summary }

/-- `GameState` から描画用 `GameView` を構築する -/
def mkGameView (st : GameState) : GameView :=
  { state := st, playerViews := st.players.map (fun p => mkPlayerView p st.players) }

/-- `PlayerState` から非公開情報をマスクした `PublicPlayerView` を構築する -/
def mkPublicPlayerView (p : PlayerState) (allPlayers : Array PlayerState := #[p]) : PublicPlayerView :=
  let summary := p.scoreSummaryInGame allPlayers
  { id                  := p.id
    supply              := p.supply
    livestock           := p.livestock
    farm                := p.farm
    familyMembers       := p.familyMembers
    availableWorkers    := p.availableWorkers
    newborns            := p.newborns
    stablesInStock      := p.stablesInStock
    fencesInStock       := p.fencesInStock
    beggingCards        := p.beggingCards
    occupationsCount    := p.occupationsCount
    majors              := p.majors
    scheduledFood       := p.scheduledFood
    scheduledResources  := p.scheduledResources
    scheduledAnimals    := p.scheduledAnimals
    usedWorkshops       := p.usedWorkshops
    usedHarvestCards    := p.usedHarvestCards
    playedOccupations   := p.playedOccupations
    playedMinors        := p.playedMinors
    cardStates          := p.cardStates
    bonusPointsEarned   := p.bonusPointsEarned
    handOccupationCount := p.handOccupations.length
    handMinorCount      := p.handMinors.length
    draftOccCount       := p.draftOccPack.length
    draftMinorCount     := p.draftMinorPack.length
    draftPicked         := p.draftPicked
    pastures            := p.farm.pastures
    allocation          := findAllocationWithMods p.capacityMods p.farm p.livestock
    requiredFood        := p.effectiveRequiredFood
    scoreSummary        := summary
    totalScore          := totalScore summary }

/-- `GameState` から公開ゲームビューを構築する（割込選択肢の非公開手札情報をマスク） -/
def mkPublicGameView (st : GameState) : PublicGameView :=
  let maskedPhase :=
    match st.phase with
    | .awaitingChoice pr => .awaitingChoice { pr with options := [] }
    | other              => other
  { round           := st.round
    phase           := maskedPhase
    startPlayer     := st.startPlayer
    spaces          := st.spaces
    roundDeck       := st.roundDeck
    availableMajors := st.availableMajors
    seatOrder       := st.seatOrder
    playerViews     := st.players.map (fun p => mkPublicPlayerView p st.players) }

/-- 5人それぞれの本人限定手札ビューを構築する -/
def mkPrivateHands (st : GameState) : Array PrivateHandView :=
  st.players.map fun p =>
    let promptOpt :=
      match st.phase with
      | .awaitingChoice pr => if pr.player == p.id then some pr else none
      | _                  => none
    { player          := p.id
      handOccupations := p.handOccupations
      handMinors      := p.handMinors
      draftOccPack    := p.draftOccPack
      draftMinorPack  := p.draftMinorPack
      draftPicked     := p.draftPicked
      activePrompt    := promptOpt }

private def costHasEither : CardCost → Bool
  | .either .. => true
  | .both a b  => costHasEither a || costHasEither b
  | _          => false

private def costReturnMajorKind : CardCost → Option String
  | .returnFireplace     => some "fireplace"
  | .returnCookingHearth => some "cookingHearth"
  | .returnOven          => some "oven"
  | .returnMajor _       => some "major"
  | .both a b            => costReturnMajorKind a <|> costReturnMajorKind b
  | .either a b          => costReturnMajorKind a <|> costReturnMajorKind b
  | _                    => none

private def costSacrificeCount : CardCost → Nat
  | .sacrificeImprovements n => n
  | .both a b                => costSacrificeCount a + costSacrificeCount b
  | .either a b              => Nat.max (costSacrificeCount a) (costSacrificeCount b)
  | _                        => 0

/-- カードカタログ公開エントリ（公式説明全文は含めない構造化メタデータ） -/
structure CardCatalogEntry where
  id              : CardId
  deck            : DeckId
  kind            : CardKind
  nameJa          : String
  nameEn          : String
  minPlayers      : Nat
  basePoints      : Int
  passLeft        : Bool
  hasBreadIcon    : Bool
  hasPanIcon      : Bool
  isOven          : Bool
  bakeSpec        : Option (Option Nat × Nat) := none
  cookRates       : List (CookItem × Nat) := []
  hasEitherCost   : Bool := false
  returnMajorKind : Option String := none
  sacrificeCount  : Nat := 0
  deriving Repr, BEq, Inhabited, ToJson, FromJson

/-- 登録済み全カードの公開カタログを構築する -/
def cardCatalog : List CardCatalogEntry :=
  registeredCards.map fun s =>
    { id              := s.id
      deck            := s.deck
      kind            := s.kind
      nameJa          := s.nameJa
      nameEn          := s.nameEn
      minPlayers      := s.minPlayers
      basePoints      := s.basePoints
      passLeft        := s.passLeft
      hasBreadIcon    := s.hasBreadIcon
      hasPanIcon      := s.hasPanIcon
      isOven          := s.isOven
      bakeSpec        := s.bakeSpec
      cookRates       := s.cookRates
      hasEitherCost   := costHasEither s.cost
      returnMajorKind := costReturnMajorKind s.cost
      sacrificeCount  := costSacrificeCount s.cost }

/-- JSON CLI / RPC リクエスト種別 -/
inductive CliRequest where
  | init (seed : Option Nat) (withSampleCards : Bool := false) (useDraft : Bool := false)
  | step (state : GameState) (action : Action)
  | view (state : GameState)
  | cards
  deriving Repr

/-- JSON 文字列を `CliRequest` にパースする -/
def parseCliRequest (raw : String) : Except String CliRequest := do
  let j ← Json.parse raw
  let cmd : String ← j.getObjValAs? String "cmd"
  match cmd with
  | "init" =>
    let seed ← match j.getObjVal? "seed" with
      | .error _  => pure none
      | .ok .null => pure none
      | .ok sv    =>
        let n : Nat ← fromJson? sv
        pure (some n)
    let withSampleCards ← match j.getObjVal? "withSampleCards" with
      | .error _  => pure false
      | .ok .null => pure false
      | .ok bv    => fromJson? bv
    let useDraft ← match j.getObjVal? "useDraft" with
      | .error _  => pure false
      | .ok .null => pure false
      | .ok bv    => fromJson? bv
    pure (.init seed withSampleCards useDraft)
  | "step" =>
    let st : GameState ← j.getObjValAs? GameState "state"
    let act : Action ← j.getObjValAs? Action "action"
    pure (.step st act)
  | "view" =>
    let st : GameState ← j.getObjValAs? GameState "state"
    pure (.view st)
  | "cards" =>
    pure .cards
  | other =>
    throw s!"unknown cmd: {other}"

/-- 成功時の JSON レスポンス（1行圧縮：全情報 `view` に加え公開/非公開分離ビューを同梱） -/
def okResponseJson (st : GameState) : String :=
  (Json.mkObj [
    ("ok", toJson true),
    ("state", toJson st),
    ("view", toJson (mkGameView st)),
    ("publicView", toJson (mkPublicGameView st)),
    ("privateHands", toJson (mkPrivateHands st))
  ]).compress

/-- パース・スキーマエラー時の JSON レスポンス（1行圧縮） -/
def parseErrorJson (msg : String) : String :=
  (Json.mkObj [
    ("ok", toJson false),
    ("kind", toJson "parseError"),
    ("message", toJson msg)
  ]).compress

/-- ルール違反エラー時の JSON レスポンス（1行圧縮） -/
def gameErrorJson (e : GameError) : String :=
  (Json.mkObj [
    ("ok", toJson false),
    ("kind", toJson "gameError"),
    ("error", toJson e),
    ("message", toJson (reprStr e))
  ]).compress

/-- 初期ゲーム状態（任意のシードでステージ内シャッフル）の JSON レスポンスを生成する -/
def initResponseJson (seed : Option Nat) (withSampleCards : Bool := false) (useDraft : Bool := false) : String :=
  let st :=
    if withSampleCards then
      GameState.init5pWithCards sampleOccupationIds sampleMinorIds (seed.getD 1) useDraft
    else
      let deck := match seed with
        | some s => shuffleRoundDeck s
        | none   => defaultRoundDeck
      GameState.init5p deck
  okResponseJson st

/-- JSON 文字列リクエストを実行し、1行圧縮の JSON レスポンス文字列を返す -/
def handleJsonRequest (raw : String) : String :=
  match parseCliRequest raw with
  | .error msg => parseErrorJson msg
  | .ok (.init seed withSampleCards useDraft) => initResponseJson seed withSampleCards useDraft
  | .ok (.view st) => okResponseJson st
  | .ok .cards =>
    (Json.mkObj [
      ("ok", toJson true),
      ("cards", toJson cardCatalog)
    ]).compress
  | .ok (.step st act) =>
    match step st act with
    | .ok st' => okResponseJson st'
    | .error e => gameErrorJson e

end Agricola
