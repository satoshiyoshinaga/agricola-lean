import Agricola
import Lean.Data.Json

open Agricola
open Lean (toJson)

private def runActions (st : GameState) (actions : List Action) : Except GameError GameState :=
  actions.foldlM step st

private def spaceAccum (st : GameState) (id : ActionSpaceId) : Nat :=
  match st.spaces.find? (fun s => s.id == id) with
  | some sp => sp.accumulated
  | none    => 0

private def formatPlayer (p : PlayerState) : String :=
  let s := p.supply
  let l := p.livestock
  s!"P{p.id.val}: wood={s.wood} clay={s.clay} reed={s.reed} stone={s.stone} food={s.food} grain={s.grain} | sheep={l.sheep} fields={p.farm.fieldCount} workers={p.availableWorkers}"

def main : IO Unit := do
  let init := GameState.init5p
  let p0 : PlayerId := ⟨0, by decide⟩
  let p1 : PlayerId := ⟨1, by decide⟩
  let p2 : PlayerId := ⟨2, by decide⟩
  let p3 : PlayerId := ⟨3, by decide⟩
  let p4 : PlayerId := ⟨4, by decide⟩

  let round1Actions : List Action := [
    -- Worker 1 for P0..P4
    .placeWorker p0 .wood4,
    .placeWorker p1 .clay3,
    .placeWorker p2 .startingPlayerAndMinor,
    .placeWorker p3 .reedStoneWood,
    .placeWorker p4 .dayLaborer,
    -- Worker 2 for P0..P4
    .placeWorker p0 .wood3,
    .placeWorker p1 .plow1Field (.plowField ⟨⟨2, by decide⟩, ⟨0, by decide⟩⟩),
    .placeWorker p2 .build1RoomOrTravelingPlayers (.build1RoomOrFood none),
    .placeWorker p3 .animalMarket5p (.animalMarket .sheep),
    .placeWorker p4 .take1Grain
  ]

  match runActions init round1Actions with
  | .error e =>
    IO.println s!"Unexpected error: {reprStr e}"
  | .ok st2 =>
    IO.println "=== After Round 1 (10 actions) ==="
    IO.println s!"Round: {st2.round}, Phase: {reprStr st2.phase}, StartPlayer: P{st2.startPlayer.val}"
    IO.println s!"Open spaces: {st2.spaces.size}"
    IO.println s!"Accumulated in R2 -> wood4={spaceAccum st2 .wood4}, clay3={spaceAccum st2 .clay3}, reedStoneWood={spaceAccum st2 .reedStoneWood}, roundSheep={spaceAccum st2 .roundSheep}, travelingPlayers={spaceAccum st2 .build1RoomOrTravelingPlayers}"
    for p in st2.players do
      IO.println s!"  {formatPlayer p}"

    IO.println "=== Error check ==="
    match step init (.placeWorker p1 .wood4) with
    | .error e => IO.println s!"Out-of-turn action rejected: {reprStr e}"
    | .ok _    => IO.println "ERROR: out-of-turn action should have failed"

    match step init (.placeWorker p0 .wood4) with
    | .error e => IO.println s!"Unexpected error: {reprStr e}"
    | .ok s1 =>
      match step s1 (.placeWorker p1 .wood4) with
      | .error e => IO.println s!"Occupied space action rejected: {reprStr e}"
      | .ok _    => IO.println "ERROR: occupied space action should have failed"
