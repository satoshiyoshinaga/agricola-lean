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
    if p.supply.food < p.effectiveRequiredFood then
      match firstOwnedWorkshopWithResource p with
      | some ws => step st (.useWorkshopHarvest expected ws)
      | none    => step st (.confirmFeeding expected)
    else
      step st (.confirmFeeding expected)
  | .draft _ => .error (.invalidOption "autoStep does not handle draft")
  | .awaitingChoice _ => .error (.invalidOption "autoStep does not handle awaitingChoice")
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
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.modify 0 (fun p => { p with availableWorkers := 2 }) }
  let .ok s1 := step testSt (.placeWorker p0 .roundMajorOrMinor (.buyMajor { id := .fireplace2 }))
    | IO.println "ERROR: buy fireplace2 failed"; return
  IO.println s!"1. Bought fireplace2 -> P0 majors={reprStr s1.players[0]!.majors}, clay={s1.players[0]!.supply.clay}"

  let .ok s2 := step (reopenForP0 s1) (.placeWorker p0 .roundMajorOrMinor
      (.buyMajor { id := .cookingHearth4, upgradeFrom := some .fireplace2 }))
    | IO.println "ERROR: upgrade fireplace2->cookingHearth4 failed"; return
  let fpReturned := s2.availableMajors.contains .fireplace2
  IO.println s!"2. Upgraded to cookingHearth4 -> majors={reprStr s2.players[0]!.majors}, fireplace2 returned={fpReturned}, clay unchanged={s2.players[0]!.supply.clay}"

  let .ok s3 := step (reopenForP0 s2) (.placeWorker p0 .roundMajorOrMinor (.buyMajor { id := .well }))
    | IO.println "ERROR: buy well failed"; return
  IO.println s!"3. Bought well -> scheduledFood={reprStr s3.players[0]!.scheduledFood}"

  let .ok s4 := step (reopenForP0 s3) (.placeWorker p0 .roundSowAndBake (.sowAndBake [(c20, .grain)] [(.cookingHearth4, 1)]))
    | IO.println "ERROR: sowAndBake failed"; return
  IO.println s!"4. Sow+Bake -> cell(2,0)={reprStr (s4.players[0]!.farm.getCell c20).tile}, food={s4.players[0]!.supply.food}, grain={s4.players[0]!.supply.grain}"

  let .ok s5 := step (reopenForP0 s4) (.placeWorker p0 .roundRenovation1
      (.renovateAndMajor (some { id := .pottery })))
    | IO.println "ERROR: renovateAndMajor pottery failed"; return
  IO.println s!"5. Renovate+Pottery -> house={reprStr s5.players[0]!.farm.houseType}, majors={reprStr s5.players[0]!.majors}, clay={s5.players[0]!.supply.clay}"

  let .ok s6 := step (reopenForP0 s5) (.placeWorker p0 .roundMajorOrMinor
      (.buyMajor { id := .clayOven, immediateBake := [(.clayOven, 1)] }))
    | IO.println "ERROR: buy clayOven + immediate bake failed"; return
  IO.println s!"6. ClayOven+ImmediateBake -> food={s6.players[0]!.supply.food}, grain={s6.players[0]!.supply.grain}"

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

private def runCardDslChecks : IO Unit := do
  IO.println "\n=== Step 3-1 Card DSL & Hook Checks ==="
  let p0 : PlayerId := ⟨0, by decide⟩
  let p1 : PlayerId := ⟨1, by decide⟩
  let p2 : PlayerId := ⟨2, by decide⟩
  let p3 : PlayerId := ⟨3, by decide⟩
  let p4 : PlayerId := ⟨4, by decide⟩
  let c20 : Coord := ⟨⟨2, by decide⟩, ⟨0, by decide⟩⟩
  let c01 : Coord := ⟨⟨0, by decide⟩, ⟨1, by decide⟩⟩

  -- 1. Draft rotation + Public/Private View separation
  let occPool := [159, 181, 202, 249, 159, 181, 202, 249, 159, 181]
  let minorPool := [11, 18, 54, 58, 337, 11, 18, 54, 58, 337]
  let d0 := GameState.init5pWithCards occPool minorPool 123 true
  let pick1 : List Action := [p0, p1, p2, p3, p4].map fun pid =>
    let pl := d0.players[pid.val]!
    .draftPick pid pl.draftOccPack.head! pl.draftMinorPack.head!
  let .ok d1 := runActions d0 pick1
    | IO.println "ERROR: draft round 1 failed"; return
  let pick2 : List Action := [p0, p1, p2, p3, p4].map fun pid =>
    let pl := d1.players[pid.val]!
    .draftPick pid pl.draftOccPack.head! pl.draftMinorPack.head!
  let .ok dDone := runActions d1 pick2
    | IO.println "ERROR: draft round 2 failed"; return
  let pubV := mkPublicGameView dDone
  let privH := mkPrivateHands dDone
  IO.println s!"1. Draft(2 picks) done: phase={reprStr dDone.phase}, publicHandCount={pubV.playerViews[0]!.handOccupationCount}, privateOccs={reprStr privH[0]!.handOccupations}"

  -- 2. Play Occupation (Head of Family No.159) + Minor with passLeft & self PendingChoice (Field No.11)
  let base := GameState.init5p
  let sSetup : GameState := {
    base with
    players := base.players
      |>.modify 0 (fun p => { p with
        handOccupations := [159, 202]
        handMinors := [11, 337, 18, 54, 58]
        supply := { p.supply with wood := 10, reed := 4, food := 5, grain := 1, vegetable := 1 } })
      |>.modify 1 (fun p => { p with supply := { p.supply with wood := 5, reed := 2, food := 3 } })
      |>.modify 2 (fun p => { p with
        playedOccupations := [249] -- Puppeteer
        handOccupations := [181]   -- Cook
        familyMembers := 4
        availableWorkers := 2
        supply := { p.supply with food := 3 } })
  }
  let .ok sOcc := step sSetup (.placeWorker p0 .occupationBasic (.playOccupation 159))
    | IO.println "ERROR: play occupation 159 failed"; return
  IO.println s!"2a. P0 played occ No.159 (Head of Family): played={reprStr sOcc.players[0]!.playedOccupations}, fee-free food={sOcc.players[0]!.supply.food}"

  -- 3. Space sharing: P1 occupies buildRoomsOrStables, P2 (no 159) rejected, P0 (has 159) shares!
  let .ok sRoomP1 := step sOcc (.placeWorker p1 .buildRoomsOrStables (.buildRoomsAndStables [c01] []))
    | IO.println "ERROR: P1 build room failed"; return
  match step sRoomP1 (.placeWorker p2 .buildRoomsOrStables (.buildRoomsAndStables [⟨⟨2, by decide⟩, ⟨0, by decide⟩⟩] [])) with
  | .error e => IO.println s!"2b. P2 (no No.159) blocked from sharing: {reprStr e}"
  | .ok _    => IO.println "ERROR: P2 should not share buildRoomsOrStables"
  let sP0Again := { sRoomP1 with phase := .work p0 }
  let .ok sShared := step sP0Again (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [c01] []))
    | IO.println "ERROR: P0 (has No.159) failed to share buildRoomsOrStables"; return
  let bldOccs := (sShared.spaces.find? (·.id == .buildRoomsOrStables)).get!.occupants.map (·.val)
  IO.println s!"2c. P0 (No.159) shared buildRoomsOrStables -> occupants={bldOccs}"

  -- 4. Play Field (No.11): passLeft to P1 + awaitingChoice plowCoord for P0
  let sFieldReady := { sShared with
    phase := .work p0
    players := sShared.players.modify 0 (fun p => { p with availableWorkers := 2 }) }
  let .ok sFieldChoice := step sFieldReady (.placeWorker p0 .startingPlayerAndMinor (.startingPlayer (some { cardId := 11 })))
    | IO.println "ERROR: play Field No.11 failed"; return
  let p1GotField := sFieldChoice.players[1]!.handMinors.contains 11
  IO.println s!"3a. Played Field(11): phase={reprStr (match sFieldChoice.phase with | .awaitingChoice pr => s!"awaitingChoice(P{pr.player.val}, card={pr.sourceCard})" | _ => "other")}, passedToP1={p1GotField}"
  let .ok sAfterField := step sFieldChoice (.resolveChoice p0 (.plowCoord c20))
    | IO.println "ERROR: resolveChoice plowCoord failed"; return
  IO.println s!"3b. Resolved Field plow -> P0 fields={sAfterField.players[0]!.farm.fieldCount}, resumedPhase={reprStr sAfterField.phase}"

  -- 5. Passive Quarry (54) + Round 6 Seasonal Worker (202) choice on dayLaborer
  let sR6 : GameState := { sAfterField with
    round := 6
    phase := .work p0
    players := sAfterField.players.modify 0 (fun p => { p with
      playedOccupations := 202 :: p.playedOccupations
      playedMinors := 54 :: p.playedMinors
      availableWorkers := 2 }) }
  let .ok sDayLChoice := step sR6 (.placeWorker p0 .dayLaborer)
    | IO.println "ERROR: R6 dayLaborer with 54+202 failed"; return
  let .ok sDayLDone := step sDayLChoice (.resolveChoice p0 (.chooseResource .vegetable))
    | IO.println "ERROR: resolveChoice Seasonal Worker failed"; return
  IO.println s!"4. DayLaborer(R6, Quarry+Seasonal): stone={sDayLDone.players[0]!.supply.stone}, veg={sDayLDone.players[0]!.supply.vegetable}, food={sDayLDone.players[0]!.supply.food}"

  -- 6. Opponent turn interrupt: Puppeteer (No.249) when P0 visits Traveling Players
  let sTPReady := { sDayLDone with
    phase := .work p0
    spaces := sDayLDone.spaces.map (fun sp => { sp with occupants := [] })
    players := sDayLDone.players.modify 0 (fun p => { p with availableWorkers := 2 }) }
  let .ok sPupPrompt := step sTPReady (.placeWorker p0 .build1RoomOrTravelingPlayers (.build1RoomOrFood none))
    | IO.println "ERROR: Traveling Players failed"; return
  let promptPlayerStr := match sPupPrompt.phase with | .awaitingChoice pr => s!"P{pr.player.val}(card={pr.sourceCard})" | _ => "other"
  let .ok sPupDone := step sPupPrompt (.resolveChoice p2 (.playOccupation 181))
    | IO.println "ERROR: Puppeteer resolveChoice failed"; return
  let p2Req := sPupDone.players[2]!.effectiveRequiredFood
  let p2RawReq := sPupDone.players[2]!.requiredFood
  IO.println s!"5. Puppeteer interrupt: prompted={promptPlayerStr}, P2 played Cook(181) reqFood={p2Req} (was {p2RawReq}), resumedPhase={reprStr sPupDone.phase}"

  -- 7. Dynamic cardSpace (Clay Deposit 337) + Animal Yard (58) + Beanfield (18) virtual field
  let sCardSpaceReady := { sPupDone with
    phase := .work p0
    spaces := sPupDone.spaces.push { id := .roundMajorOrMinor } |>.push { id := .roundSowAndBake }
    players := sPupDone.players.modify 0 (fun p => { p with availableWorkers := 3 }) }
  let .ok sCD1 := step sCardSpaceReady (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 337 }))
    | IO.println "ERROR: play Clay Deposit 337 failed"; return
  let hasCS337 := sCD1.spaces.any (fun sp => sp.id == .cardSpace 337 p0)
  let p0FoodBefore := sCD1.players[0]!.supply.food
  let .ok sCD2 := step sCD1 (.placeWorker p1 (.cardSpace 337 p0))
    | IO.println "ERROR: P1 use Clay Deposit 337 failed"; return
  let .ok sCD3 := step { sCD2 with phase := .work p0, spaces := sCD2.spaces.map (fun sp => { sp with occupants := [] }) }
      (.placeWorker p0 (.cardSpace 337 p0))
    | IO.println "ERROR: P0 use own Clay Deposit 337 failed"; return
  let .ok sCD4 := step sCD3 (.resolveChoice p0 (.takeClayOrPoints true))
    | IO.println "ERROR: P0 resolve Clay Deposit bonus points failed"; return
  IO.println s!"6a. ClayDeposit(337): addedSpace={hasCS337}, P1 clay={sCD2.players[1]!.supply.clay}, P0 food({p0FoodBefore}->{sCD2.players[0]!.supply.food}), P0 bonusPts={sCD4.players[0]!.bonusPointsEarned}"

  -- Animal Yard (58): 3 sheep accommodated with 0 pastures (1 pet + 2 card slots)
  let p0WithYard := { sCD4.players[0]! with playedMinors := 58 :: sCD4.players[0]!.playedMinors }
  let acc3 := canAccommodateWithMods p0WithYard.capacityMods Farm.initial { sheep := 3 }
  let acc4 := canAccommodateWithMods p0WithYard.capacityMods Farm.initial { sheep := 4 }
  IO.println s!"6b. AnimalYard(58) capacity (0 pastures): 3 sheep={acc3}, 4 sheep={acc4}"

  -- Beanfield (18): play -> sow virtual field -> harvest round 4
  let sBFReady := { sCD4 with
    round := 4
    phase := .work p0
    spaces := sCD4.spaces.map (fun sp => { sp with occupants := [] })
    players := sCD4.players.modify 0 (fun p => { p with availableWorkers := 2, supply := { p.supply with wood := 3, vegetable := 1 } }) }
  let .ok sBF1 := step sBFReady (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 18 }))
    | IO.println "ERROR: play Beanfield 18 failed"; return
  let .ok sBF2 := step { sBF1 with phase := .work p0, spaces := sBF1.spaces.map (fun sp => { sp with occupants := [] }) }
      (.placeWorker p0 .roundSowAndBake (.sowAndBake [] [] [18]))
    | IO.println "ERROR: sow Beanfield 18 failed"; return
  let sBF3Ready := { sBF2 with
    phase := .work p0
    players := sBF2.players.map (fun p => { p with availableWorkers := if p.id == p0 then 1 else 0 }) }
  let .ok sBFHarv := step sBF3Ready (.placeWorker p0 .dayLaborer)
    | IO.println "ERROR: harvest Beanfield 18 failed"; return
  let vegAfter := sBFHarv.players[0]!.supply.vegetable
  let remAfter := (sBFHarv.players[0]!.cardStates.find? (·.cardId == 18)).get!.virtualFields.head!.remaining
  IO.println s!"6c. Beanfield(18): sowed veg=2 -> after R4 harvest veg={vegAfter}, remainingOnCard={remAfter}"

private def runJsonRoundTripChecks : IO Unit := do
  IO.println "\n=== JSON RPC Round-Trip Checks ==="
  let initRaw := "{\"cmd\":\"init\",\"seed\":42,\"withSampleCards\":true,\"useDraft\":false}"
  let initRespStr := handleJsonRequest initRaw
  let .ok initJson := Json.parse initRespStr
    | IO.println "ERROR: init JSON parse failed"; return
  let .ok okInit := initJson.getObjValAs? Bool "ok"
    | IO.println "ERROR: init missing ok field"; return
  let .ok stInit := initJson.getObjValAs? GameState "state"
    | IO.println "ERROR: init state decode failed"; return
  let .ok pubInit := initJson.getObjValAs? PublicGameView "publicView"
    | IO.println "ERROR: init publicView decode failed"; return
  let .ok privInit := initJson.getObjValAs? (Array PrivateHandView) "privateHands"
    | IO.println "ERROR: init privateHands decode failed"; return
  IO.println s!"1. init(seed=42, sampleCards): ok={okInit}, round={stInit.round}, pubViews={pubInit.playerViews.size}, privHands={privInit.size}"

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
  runCardDslChecks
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
