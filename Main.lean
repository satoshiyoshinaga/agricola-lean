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
  s!"P{p.id.val}: wood={s.wood} clay={s.clay} reed={s.reed} stone={s.stone} food={s.food} grain={s.grain} | sheep={l.sheep} fields={p.farm.fieldCount} pastures={p.farm.pastureCount} unused={p.farm.unusedCount} fencesStock={p.fencesInStock} score={p.score}"

def main : IO Unit := do
  let init := GameState.init5p
  let p0 : PlayerId := ⟨0, by decide⟩
  let p1 : PlayerId := ⟨1, by decide⟩
  let p2 : PlayerId := ⟨2, by decide⟩
  let p3 : PlayerId := ⟨3, by decide⟩
  let p4 : PlayerId := ⟨4, by decide⟩

  let round1Actions : List Action := [
    .placeWorker p0 .wood4,
    .placeWorker p1 .clay3,
    .placeWorker p2 .startingPlayerAndMinor,
    .placeWorker p3 .reedStoneWood,
    .placeWorker p4 .dayLaborer,
    .placeWorker p0 .wood3,
    .placeWorker p1 .plow1Field (.plowField ⟨⟨2, by decide⟩, ⟨0, by decide⟩⟩),
    .placeWorker p2 .build1RoomOrTravelingPlayers (.build1RoomOrFood none),
    .placeWorker p3 .animalMarket5p (.animalMarket .sheep),
    .placeWorker p4 .take1Grain
  ]

  match runActions init round1Actions with
  | .error e =>
    IO.println s!"Unexpected error in R1: {reprStr e}"
  | .ok st2 =>
    IO.println "=== After Round 1 (10 actions) ==="
    IO.println s!"Round: {st2.round}, Phase: {reprStr st2.phase}, StartPlayer: P{st2.startPlayer.val}"
    IO.println s!"Accumulated in R2 -> wood4={spaceAccum st2 .wood4}, clay3={spaceAccum st2 .clay3}, roundSheep={spaceAccum st2 .roundSheep}"

    -- Round 2: P2 takes 2 sheep without a pasture -> clamped to 1 pet slot!
    let r2Prefix : List Action := [
      .placeWorker p2 .roundSheep,
      .placeWorker p3 .dayLaborer,
      .placeWorker p4 .clay3
    ]
    match runActions st2 r2Prefix with
    | .error e =>
      IO.println s!"Unexpected error in R2 prefix: {reprStr e}"
    | .ok stP0Turn =>
      IO.println "\n=== Round 2: Pasture & Livestock Demo ==="
      if let some p2State := stP0Turn.players[2]? then
        IO.println s!"P2 took 2 accumulated sheep (no pasture) -> kept sheep={p2State.livestock.sheep}"

      -- Invalid fence check 1: unclosed single edge
      let unclosed : List FenceEdge := [.horiz ⟨2, by decide⟩ ⟨3, by decide⟩]
      match step stP0Turn (.placeWorker p0 .roundFences (.buildFences unclosed)) with
      | .error e => IO.println s!"Unclosed fence rejected: {reprStr e}"
      | .ok _    => IO.println "ERROR: unclosed fence should have failed"

      -- Invalid fence check 2: enclosing initial room (0,0)
      let aroundRoom : List FenceEdge := [
        .horiz ⟨0, by decide⟩ ⟨0, by decide⟩,
        .horiz ⟨1, by decide⟩ ⟨0, by decide⟩,
        .vert  ⟨0, by decide⟩ ⟨0, by decide⟩,
        .vert  ⟨0, by decide⟩ ⟨1, by decide⟩
      ]
      match step stP0Turn (.placeWorker p0 .roundFences (.buildFences aroundRoom)) with
      | .error e => IO.println s!"Fence around room rejected: {reprStr e}"
      | .ok _    => IO.println "ERROR: fence around room should have failed"

      -- Valid 2-cell pasture at (2,3) and (2,4): 6 outer fences
      let pasture2Cells : List FenceEdge := [
        .horiz ⟨2, by decide⟩ ⟨3, by decide⟩,
        .horiz ⟨2, by decide⟩ ⟨4, by decide⟩,
        .horiz ⟨3, by decide⟩ ⟨3, by decide⟩,
        .horiz ⟨3, by decide⟩ ⟨4, by decide⟩,
        .vert  ⟨2, by decide⟩ ⟨3, by decide⟩,
        .vert  ⟨2, by decide⟩ ⟨5, by decide⟩
      ]
      let p0Before := stP0Turn.players[0]!
      match step stP0Turn (.placeWorker p0 .roundFences (.buildFences pasture2Cells)) with
      | .error e =>
        IO.println s!"Unexpected error building valid pasture: {reprStr e}"
      | .ok stAfterFence =>
        let p0After := stAfterFence.players[0]!
        let caps := p0After.farm.pastures.map (·.capacity)
        IO.println s!"P0 built 2-cell pasture (6 fences): pastures={p0After.farm.pastureCount}, caps={caps}, unused={p0After.farm.unusedCount}, score: {p0Before.score} -> {p0After.score}"
        IO.println s!"  {formatPlayer p0After}"

        -- Invalid fence check 3: disconnected pasture at (0,4)
        let disconnected : List FenceEdge := [
          .horiz ⟨0, by decide⟩ ⟨4, by decide⟩,
          .horiz ⟨1, by decide⟩ ⟨4, by decide⟩,
          .vert  ⟨0, by decide⟩ ⟨4, by decide⟩,
          .vert  ⟨0, by decide⟩ ⟨5, by decide⟩
        ]
        match validateFenceLayout p0After.farm (p0After.farm.fences.toList ++ disconnected) with
        | .error msg => IO.println s!"Disconnected pasture rejected: {msg}"
        | .ok _      => IO.println "ERROR: disconnected pasture should have failed"

        -- Stable doubling preview on (2,3)
        let c23 : Coord := ⟨⟨2, by decide⟩, ⟨3, by decide⟩⟩
        let farmWithStable := p0After.farm.setCell c23 { p0After.farm.getCell c23 with hasStable := true }
        let capsWithStable := farmWithStable.pastures.map (·.capacity)
        IO.println s!"With 1 stable in pasture (2,3): caps={capsWithStable}, fencedStables={farmWithStable.fencedStableCount}"
