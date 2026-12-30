import Agricola.Game
import Lean.Data.Json

namespace Agricola

open Lean (Json ToJson FromJson toJson fromJson?)

/-- フロントエンド描画用の1プレイヤー派生情報付きビュー -/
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

/-- `PlayerState` から描画用 `PlayerView` を構築する -/
def mkPlayerView (p : PlayerState) : PlayerView :=
  let summary := p.scoreSummary
  { state        := p
    pastures     := p.farm.pastures
    allocation   := findAllocation p.farm p.livestock
    requiredFood := p.requiredFood
    scoreSummary := summary
    totalScore   := totalScore summary }

/-- `GameState` から描画用 `GameView` を構築する -/
def mkGameView (st : GameState) : GameView :=
  { state := st, playerViews := st.players.map mkPlayerView }

/-- JSON CLI / RPC リクエスト種別 -/
inductive CliRequest where
  | init (seed : Option Nat)
  | step (state : GameState) (action : Action)
  | view (state : GameState)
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
    pure (.init seed)
  | "step" =>
    let st : GameState ← j.getObjValAs? GameState "state"
    let act : Action ← j.getObjValAs? Action "action"
    pure (.step st act)
  | "view" =>
    let st : GameState ← j.getObjValAs? GameState "state"
    pure (.view st)
  | other =>
    throw s!"unknown cmd: {other}"

/-- 成功時の JSON レスポンス（1行圧縮） -/
def okResponseJson (st : GameState) : String :=
  (Json.mkObj [
    ("ok", toJson true),
    ("state", toJson st),
    ("view", toJson (mkGameView st))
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
def initResponseJson (seed : Option Nat) : String :=
  let deck := match seed with
    | some s => shuffleRoundDeck s
    | none   => defaultRoundDeck
  okResponseJson (GameState.init5p deck)

/-- JSON 文字列リクエストを実行し、1行圧縮の JSON レスポンス文字列を返す -/
def handleJsonRequest (raw : String) : String :=
  match parseCliRequest raw with
  | .error msg => parseErrorJson msg
  | .ok (.init seed) => initResponseJson seed
  | .ok (.view st) => okResponseJson st
  | .ok (.step st act) =>
    match step st act with
    | .ok st' => okResponseJson st'
    | .error e => gameErrorJson e

end Agricola
