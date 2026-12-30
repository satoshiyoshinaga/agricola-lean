import Agricola
import Lean.Data.Json

open Agricola
open Lean (Json toJson fromJson?)

private def runActions (st : GameState) (actions : List Action) : Except GameError GameState :=
  actions.foldlM step st

private def formatPlayer (p : PlayerState) : String :=
  let s := p.supply
  let l := p.livestock
  s!"P{p.id.val} [{reprStr p.farm.houseType}]: wood={s.wood} clay={s.clay} reed={s.reed} stone={s.stone} food={s.food} grain={s.grain} veg={s.vegetable} | sheep={l.sheep} boar={l.boar} cattle={l.cattle} | fields={p.farm.fieldCount} pastures={p.farm.pastureCount} majors={p.majors.length} beg={p.beggingCards} score={p.score}"

private def firstEmptyField (f : Farm) : Option Coord :=
  allCoords.find? fun c => match (f.getCell c).tile with | .field none => true | _ => false

private def firstOwnedWorkshopWithResource (p : PlayerState) : Option MajorImprovementId :=
  p.majors.find? fun m =>
    if p.usedWorkshops.contains m then false
    else
      match m.harvestWorkshopSpec with
      | some (.wood, _) => p.supply.wood ≥ 1
      | some (.clay, _) => p.supply.clay ≥ 1
      | some (.reed, _) => p.supply.reed ≥ 1
      | _               => false

private def tryCandidates (st : GameState) (acts : List Action) : Option GameState :=
  acts.findSome? fun a =>
    match step st a with
    | .ok st'  => some st'
    | .error _ => none

private def autoStep (st : GameState) : Except GameError GameState :=
  match st.phase with
  | .gameOver => .error .gameAlreadyOver
  | .harvestFeeding expected =>
    let p := st.players[expected.val]!
    if p.supply.food < p.requiredFood then
      match firstOwnedWorkshopWithResource p with
      | some ws => step st (.useWorkshopHarvest expected ws)
      | none    => step st (.confirmFeeding expected)
    else
      step st (.confirmFeeding expected)
  | .work expected =>
    let p := st.players[expected.val]!
    let emptyF := firstEmptyField p.farm
    let sows : List (Coord × CropKind) :=
      match emptyF with
      | some c => if p.supply.grain ≥ 1 then [(c, .grain)] else if p.supply.vegetable ≥ 1 then [(c, .vegetable)] else []
      | none   => []
    let majorPriority : List MajorImprovementId := [
      .well, .stoneOven, .clayOven, .pottery, .joinery, .basketmakersWorkshop,
      .cookingHearth4, .cookingHearth5, .fireplace2, .fireplace3
    ]
    let buyActs : List Action := majorPriority.map fun mid =>
      let immBake :=
        if mid.grantsImmediateBake && p.supply.grain ≥ 1 then [(mid, 1)] else []
      let upg :=
        if mid.isCookingHearth then
          p.majors.find? (·.isFireplace)
        else none
      .placeWorker expected .roundMajorOrMinor (.buyMajor { id := mid, upgradeFrom := upg, immediateBake := immBake })
    let bakeActs : List Action :=
      match p.majors.find? (fun m => m.bakeSpec.isSome) with
      | some m =>
        if p.supply.grain ≥ 1 then [.placeWorker expected .roundSowAndBake (.sowAndBake sows [(m, 1)])]
        else if !sows.isEmpty then [.placeWorker expected .roundSowAndBake (.sowAndBake sows [])]
        else []
      | none =>
        if !sows.isEmpty then [.placeWorker expected .roundSowAndBake (.sowAndBake sows [])] else []
    let renoActs : List Action := [
      .placeWorker expected .roundRenovation1 (.renovateAndMajor none),
      .placeWorker expected .roundRenovation2 (.renovateAndFences [])
    ]
    let plowActs : List Action :=
      let targets := allCoords.filter fun c =>
        let cell := p.farm.getCell c
        cell.tile == .empty && !cell.hasStable
      targets.map (fun c => .placeWorker expected .plow1Field (.plowField c))
    let baseFallbacks : List Action := [
      .placeWorker expected .dayLaborer,
      .placeWorker expected .fishing,
      .placeWorker expected .build1RoomOrTravelingPlayers (.build1RoomOrFood none),
      .placeWorker expected .wood4,
      .placeWorker expected .clay3,
      .placeWorker expected .reedStoneWood,
      .placeWorker expected .roundStone1,
      .placeWorker expected .roundStone2,
      .placeWorker expected .wood3,
      .placeWorker expected .clay1,
      .placeWorker expected .reed1,
      .placeWorker expected .take1Grain,
      .placeWorker expected .roundVegetable,
      .placeWorker expected .roundSheep,
      .placeWorker expected .roundBoar,
      .placeWorker expected .roundCattle,
      .placeWorker expected .animalMarket5p (.animalMarket .sheep),
      .placeWorker expected .startingPlayerAndMinor
    ]
    let candidates := buyActs ++ bakeActs ++ renoActs ++ plowActs ++ baseFallbacks
    match tryCandidates st candidates with
    | some st' => .ok st'
    | none     => .error (.invalidOption s!"autoStep found no valid action at round {st.round} for P{expected.val}")

private def simulateToEnd (st : GameState) (maxSteps : Nat := 400) : Except GameError GameState :=
  match maxSteps with
  | 0     => .error (.invalidOption "simulation exceeded maxSteps")
  | n + 1 =>
    match st.phase with
    | .gameOver => .ok st
    | _ =>
      match autoStep st with
      | .error e  => .error e
      | .ok st'   => simulateToEnd st' n

private def runFeatureChecks : IO Unit := do
  IO.println "=== Feature Checks: Major Improvements, Sow/Bake, Renovation, Harvest ==="
  let p0 : PlayerId := ⟨0, by decide⟩
  let p1 : PlayerId := ⟨1, by decide⟩
  let p2 : PlayerId := ⟨2, by decide⟩
  let p3 : PlayerId := ⟨3, by decide⟩
  let p4 : PlayerId := ⟨4, by decide⟩
  let c20 : Coord := ⟨⟨2, by decide⟩, ⟨0, by decide⟩⟩

  let init := GameState.init5p
  let richP0 : PlayerState := {
    init.players[0]! with
    supply := { wood := 6, clay := 10, reed := 3, stone := 8, food := 3, grain := 3, vegetable := 1 }
    farm := Farm.initial.setCell c20 { tile := .field none, hasStable := false }
  }
  let testSt : GameState := {
    init with
    round := 4
    players := init.players.set! 0 richP0
    spaces := #[
      { id := .roundMajorOrMinor },
      { id := .roundSowAndBake },
      { id := .roundRenovation1 },
      { id := .dayLaborer },
      { id := .fishing, accumulated := 1 },
      { id := .wood3, accumulated := 3 },
      { id := .wood4, accumulated := 4 },
      { id := .clay1, accumulated := 1 },
      { id := .clay3, accumulated := 3 },
      { id := .reed1, accumulated := 1 },
      { id := .take1Grain }
    ]
  }
  let reopenForP0 (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupant := none })
      players := st.players.modify 0 (fun p => { p with availableWorkers := 2 }) }
  -- 1. Buy fireplace2
  let .ok s1 := step testSt (.placeWorker p0 .roundMajorOrMinor (.buyMajor { id := .fireplace2 }))
    | IO.println "ERROR: buy fireplace2 failed"; return
  IO.println s!"1. Bought fireplace2 -> P0 majors={reprStr s1.players[0]!.majors}, clay={s1.players[0]!.supply.clay}"

  -- 2. Upgrade fireplace2 -> cookingHearth4 for free (fireplace2 returned to supply)
  let .ok s2 := step (reopenForP0 s1) (.placeWorker p0 .roundMajorOrMinor
      (.buyMajor { id := .cookingHearth4, upgradeFrom := some .fireplace2 }))
    | IO.println "ERROR: upgrade fireplace2->cookingHearth4 failed"; return
  let fpReturned := s2.availableMajors.contains .fireplace2
  IO.println s!"2. Upgraded to cookingHearth4 -> majors={reprStr s2.players[0]!.majors}, fireplace2 returned={fpReturned}, clay unchanged={s2.players[0]!.supply.clay}"

  -- 3. Buy well (schedules 1 food for rounds 5..9)
  let .ok s3 := step (reopenForP0 s2) (.placeWorker p0 .roundMajorOrMinor (.buyMajor { id := .well }))
    | IO.println "ERROR: buy well failed"; return
  IO.println s!"3. Bought well -> scheduledFood={reprStr s3.players[0]!.scheduledFood}"

  -- 4. Sow grain on (2,0) & bake 1 grain with cookingHearth4 (+3 food)
  let .ok s4 := step (reopenForP0 s3) (.placeWorker p0 .roundSowAndBake (.sowAndBake [(c20, .grain)] [(.cookingHearth4, 1)]))
    | IO.println "ERROR: sowAndBake failed"; return
  IO.println s!"4. Sow+Bake -> cell(2,0)={reprStr (s4.players[0]!.farm.getCell c20).tile}, food={s4.players[0]!.supply.food}, grain={s4.players[0]!.supply.grain}"

  -- 5. Renovate wood -> clay AND buy pottery in one action
  let .ok s5 := step (reopenForP0 s4) (.placeWorker p0 .roundRenovation1
      (.renovateAndMajor (some { id := .pottery })))
    | IO.println "ERROR: renovateAndMajor pottery failed"; return
  IO.println s!"5. Renovate+Pottery -> house={reprStr s5.players[0]!.farm.houseType}, majors={reprStr s5.players[0]!.majors}, clay={s5.players[0]!.supply.clay}"

  -- 6. Buy clayOven with immediate bake (1 grain -> +5 food)
  let .ok s6 := step (reopenForP0 s5) (.placeWorker p0 .roundMajorOrMinor
      (.buyMajor { id := .clayOven, immediateBake := [(.clayOven, 1)] }))
    | IO.println "ERROR: buy clayOven + immediate bake failed"; return
  IO.println s!"6. ClayOven+ImmediateBake -> food={s6.players[0]!.supply.food}, grain={s6.players[0]!.supply.grain}"

  -- 7. Trigger Round 4 Harvest (all workers exhausted -> harvestFeeding -> confirm all -> Round 5 with well food +1)
  let s6Ready := { s6 with
    phase := .work p0
    players := s6.players.map (fun p => { p with availableWorkers := if p.id == p0 then 1 else 0 })
  }
  let .ok sHarv := step s6Ready (.placeWorker p0 .dayLaborer)
    | IO.println "ERROR: trigger harvest failed"; return
  IO.println s!"7a. Entered Harvest: phase={reprStr sHarv.phase}, P0 grain harvested={sHarv.players[0]!.supply.grain}, cell(2,0)={reprStr (sHarv.players[0]!.farm.getCell c20).tile}"
  let .ok sWs := step sHarv (.useWorkshopHarvest p0 .pottery)
    | IO.println "ERROR: pottery workshop harvest failed"; return
  IO.println s!"7b. Used Pottery in Harvest -> clay={sWs.players[0]!.supply.clay}, food={sWs.players[0]!.supply.food}"
  let confirmAll : List Action := [
    .confirmFeeding p0, .confirmFeeding p1, .confirmFeeding p2, .confirmFeeding p3, .confirmFeeding p4
  ]
  match runActions sWs confirmAll with
  | .error e => IO.println s!"ERROR: confirmFeeding failed: {reprStr e}"
  | .ok sR5 =>
    IO.println s!"7c. After Harvest -> Round={sR5.round}, phase={reprStr sR5.phase}, P0 food(after -4 feed +1 well)={sR5.players[0]!.supply.food}, remaining well={reprStr sR5.players[0]!.scheduledFood}"

private def runJsonRoundTripChecks : IO Unit := do
  IO.println "\n=== JSON RPC Round-Trip Checks ==="
  let initRaw := "{\"cmd\":\"init\",\"seed\":42}"
  let initRespStr := handleJsonRequest initRaw
  let .ok initJson := Json.parse initRespStr
    | IO.println "ERROR: init JSON parse failed"; return
  let .ok okInit := initJson.getObjValAs? Bool "ok"
    | IO.println "ERROR: init missing ok field"; return
  let .ok stInit := initJson.getObjValAs? GameState "state"
    | IO.println s!"ERROR: init state decode failed"; return
  IO.println s!"1. init(seed=42): ok={okInit}, round={stInit.round}, stage1Order={reprStr (stInit.roundDeck.toList.take 4)}"

  let p0 : PlayerId := ⟨0, by decide⟩
  let p1 : PlayerId := ⟨1, by decide⟩
  let stepReq := (Json.mkObj [
    ("cmd", toJson "step"),
    ("state", toJson stInit),
    ("action", toJson (Action.placeWorker p0 .wood4))
  ]).compress
  let stepRespStr := handleJsonRequest stepReq
  let .ok stepJson := Json.parse stepRespStr
    | IO.println "ERROR: step JSON parse failed"; return
  let .ok okStep := stepJson.getObjValAs? Bool "ok"
    | IO.println "ERROR: step missing ok field"; return
  let .ok stAfter := stepJson.getObjValAs? GameState "state"
    | IO.println "ERROR: step state decode failed"; return
  let .ok viewAfter := stepJson.getObjValAs? GameView "view"
    | IO.println "ERROR: step view decode failed"; return
  IO.println s!"2. step(P0 wood4): ok={okStep}, phase={reprStr stAfter.phase}, P0 wood={stAfter.players[0]!.supply.wood}, viewScore={viewAfter.playerViews[0]!.totalScore}"

  let badTurnReq := (Json.mkObj [
    ("cmd", toJson "step"),
    ("state", toJson stInit),
    ("action", toJson (Action.placeWorker p1 .wood4))
  ]).compress
  let badRespStr := handleJsonRequest badTurnReq
  let .ok badJson := Json.parse badRespStr
    | IO.println "ERROR: bad step JSON parse failed"; return
  let .ok badOk := badJson.getObjValAs? Bool "ok"
    | IO.println "ERROR: bad step missing ok"; return
  let .ok badKind := badJson.getObjValAs? String "kind"
    | IO.println "ERROR: bad step missing kind"; return
  IO.println s!"3. out-of-turn step: ok={badOk}, kind={badKind}"

  let parseErrStr := handleJsonRequest "{invalid json"
  IO.println s!"4. malformed JSON: {parseErrStr}"

private def runDemo : IO Unit := do
  runFeatureChecks
  runJsonRoundTripChecks

  IO.println "\n=== Full 14-Round 5-Player Simulation ==="
  let init := GameState.init5p
  match simulateToEnd init 500 with
  | .error e =>
    IO.println s!"Simulation failed: {reprStr e}"
  | .ok stFinal =>
    IO.println s!"Finished! Round={stFinal.round}, Phase={reprStr stFinal.phase}, Remaining Majors={stFinal.availableMajors.length}"
    for p in stFinal.players do
      IO.println s!"  {formatPlayer p}"

private partial def readAllStdin (stdin : IO.FS.Stream) (acc : String := "") : IO String := do
  let line ← stdin.getLine
  if line == "" then
    return acc
  else
    readAllStdin stdin (acc ++ line)

private partial def stdioLoop (stdin stdout : IO.FS.Stream) : IO Unit := do
  let line ← stdin.getLine
  if line == "" then
    return ()
  else if line.toList.all Char.isWhitespace then
    stdioLoop stdin stdout
  else
    stdout.putStrLn (handleJsonRequest line)
    stdout.flush
    stdioLoop stdin stdout

def main (args : List String) : IO UInt32 := do
  match args with
  | [] | ["demo"] =>
    runDemo
    return 0
  | ["init"] =>
    IO.println (initResponseJson none)
    return 0
  | ["init", seedStr] =>
    match seedStr.toNat? with
    | some seed =>
      IO.println (initResponseJson (some seed))
      return 0
    | none =>
      IO.eprintln s!"invalid seed: {seedStr} (expected natural number)"
      return 1
  | ["rpc"] =>
    let stdin ← IO.getStdin
    let raw ← readAllStdin stdin
    IO.println (handleJsonRequest raw)
    return 0
  | ["stdio"] =>
    let stdin ← IO.getStdin
    let stdout ← IO.getStdout
    stdioLoop stdin stdout
    return 0
  | _ =>
    IO.eprintln "Usage: agricola [demo | init [seed] | rpc | stdio]"
    return 1
