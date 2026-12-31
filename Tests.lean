import Agricola
import Lean.Data.Json

open Agricola
open Lean (Json toJson fromJson?)

structure TestCtx where
  passed : IO.Ref Nat
  failed : IO.Ref Nat

private def assertTrue (ctx : TestCtx) (label : String) (cond : Bool) : IO Unit := do
  if cond then
    ctx.passed.modify (· + 1)
  else
    ctx.failed.modify (· + 1)
    IO.eprintln s!"[FAIL] {label}"

private def assertEq {α : Type} [BEq α] [Repr α] (ctx : TestCtx) (label : String)
    (actual expected : α) : IO Unit := do
  if actual == expected then
    ctx.passed.modify (· + 1)
  else
    ctx.failed.modify (· + 1)
    IO.eprintln s!"[FAIL] {label}: expected {reprStr expected}, got {reprStr actual}"

private def assertOk {α ε : Type} [Repr ε] (ctx : TestCtx) (label : String)
    (r : Except ε α) : IO (Option α) := do
  match r with
  | .ok v    => ctx.passed.modify (· + 1); pure (some v)
  | .error e => ctx.failed.modify (· + 1); IO.eprintln s!"[FAIL] {label}: unexpected error {reprStr e}"; pure none

private def assertErr {α ε : Type} [Repr α] (ctx : TestCtx) (label : String)
    (r : Except ε α) (pred : ε → Bool := fun _ => true) : IO Unit := do
  match r with
  | .ok v    => ctx.failed.modify (· + 1); IO.eprintln s!"[FAIL] {label}: expected error, got ok {reprStr v}"
  | .error e =>
    if pred e then
      ctx.passed.modify (· + 1)
    else
      ctx.failed.modify (· + 1)
      IO.eprintln s!"[FAIL] {label}: unexpected error variant"

private def containsSubstr (s sub : String) : Bool :=
  (s.splitOn sub).length > 1

private def runActions (st : GameState) (actions : List Action) : Except GameError GameState :=
  actions.foldlM step st

private def p0 : PlayerId := ⟨0, by decide⟩
private def p1 : PlayerId := ⟨1, by decide⟩
private def p2 : PlayerId := ⟨2, by decide⟩
private def p3 : PlayerId := ⟨3, by decide⟩
private def p4 : PlayerId := ⟨4, by decide⟩
private def c01 : Coord := ⟨⟨0, by decide⟩, ⟨1, by decide⟩⟩
private def c02 : Coord := ⟨⟨0, by decide⟩, ⟨2, by decide⟩⟩
private def c20 : Coord := ⟨⟨2, by decide⟩, ⟨0, by decide⟩⟩
private def c21 : Coord := ⟨⟨2, by decide⟩, ⟨1, by decide⟩⟩
private def c22 : Coord := ⟨⟨2, by decide⟩, ⟨2, by decide⟩⟩
private def c23 : Coord := ⟨⟨2, by decide⟩, ⟨3, by decide⟩⟩
private def c24 : Coord := ⟨⟨2, by decide⟩, ⟨4, by decide⟩⟩

private def testInitAndShuffle (ctx : TestCtx) : IO Unit := do
  let init := GameState.init5p
  assertEq ctx "init round" init.round 1
  assertEq ctx "init startPlayer" init.startPlayer p0
  assertEq ctx "init P0 food" init.players[0]!.supply.food 2
  assertEq ctx "init P1 food" init.players[1]!.supply.food 3
  assertEq ctx "init P4 food" init.players[4]!.supply.food 3
  assertEq ctx "init P0 score" init.players[0]!.score (-14)
  assertEq ctx "init open spaces count" init.spaces.size 17
  assertEq ctx "init major count" init.availableMajors.length 10

  for seed in [0, 1, 7, 42, 999] do
    let deck := shuffleRoundDeck seed
    assertEq ctx s!"shuffle deck length (seed={seed})" deck.size 14
    let stage1Expected := stageCards ⟨0, by decide⟩
    let stage1Actual := deck.toList.take 4
    assertTrue ctx s!"shuffle stage1 members (seed={seed})"
      (stage1Expected.all stage1Actual.contains && stage1Actual.all stage1Expected.contains)
    assertEq ctx s!"shuffle stage6 card (seed={seed})" deck[13]! .roundRenovation2

private def testStateMachineAndErrors (ctx : TestCtx) : IO Unit := do
  let init := GameState.init5p
  -- Boundary errors on initial state
  assertErr ctx "out-of-turn error" (step init (.placeWorker p1 .wood4)) fun e =>
    match e with | .notYourTurn e1 e2 => e1 == p0 && e2 == p1 | _ => false
  assertErr ctx "unavailable space error" (step init (.placeWorker p0 .roundRenovation2)) fun e =>
    match e with | .spaceNotAvailable _ => true | _ => false
  assertErr ctx "R5 growth before R5 rejected"
    (step init (.placeWorker p0 .occupationOrFamilyFromR5 .familyGrowth)) fun e =>
    match e with | .roundRequirementNotMet _ 5 1 => true | _ => false

  -- Occupied space error
  let some s1 ← assertOk ctx "P0 wood4" (step init (.placeWorker p0 .wood4)) | return
  assertErr ctx "occupied space error" (step s1 (.placeWorker p1 .wood4)) fun e =>
    match e with | .spaceAlreadyOccupied .wood4 occ => occ == p0 | _ => false

  -- Full Round 1 (10 actions)
  let r1Acts : List Action := [
    .placeWorker p0 .wood4,
    .placeWorker p1 .clay3,
    .placeWorker p2 .startingPlayerAndMinor,
    .placeWorker p3 .reedStoneWood,
    .placeWorker p4 .dayLaborer,
    .placeWorker p0 .wood3,
    .placeWorker p1 .plow1Field (.plowField c20),
    .placeWorker p2 .build1RoomOrTravelingPlayers (.build1RoomOrFood none),
    .placeWorker p3 .animalMarket5p (.animalMarket .sheep),
    .placeWorker p4 .take1Grain
  ]
  let some st2 ← assertOk ctx "Round 1 completes" (runActions init r1Acts) | return
  assertEq ctx "R2 round number" st2.round 2
  assertEq ctx "R2 startPlayer is P2" st2.startPlayer p2
  assertEq ctx "R2 active phase is P2" st2.phase (.work p2)
  assertEq ctx "R2 open spaces" st2.spaces.size 18
  assertEq ctx "R2 P0 wood" st2.players[0]!.supply.wood 7
  assertEq ctx "R2 P1 fields" st2.players[1]!.farm.fieldCount 1
  assertEq ctx "R2 P2 food" st2.players[2]!.supply.food 4
  assertEq ctx "R2 P3 sheep" st2.players[3]!.livestock.sheep 1
  assertEq ctx "R2 P3 stone" st2.players[3]!.supply.stone 1
  assertEq ctx "R2 P4 grain" st2.players[4]!.supply.grain 1
  let sheepAccum := (st2.spaces.find? (·.id == .roundSheep)).get!.accumulated
  assertEq ctx "R2 roundSheep accumulated to 2" sheepAccum 2

  -- Family growth without empty room / at limit 5
  let fgState : GameState := { init with spaces := init.spaces.push { id := .roundFamilyGrowth } |>.push { id := .roundFamilyNoRoom } }
  assertErr ctx "family growth requires empty room"
    (step fgState (.placeWorker p0 .roundFamilyGrowth .familyGrowth)) fun e =>
    match e with | .noEmptyRoomForFamilyGrowth => true | _ => false
  let fullFamState : GameState := { fgState with
    players := fgState.players.modify 0 (fun p => { p with familyMembers := 5 }) }
  assertErr ctx "family limit 5 enforced"
    (step fullFamState (.placeWorker p0 .roundFamilyNoRoom .familyGrowth)) fun e =>
    match e with | .familyLimitReached => true | _ => false

private def testPastureAndGeometry (ctx : TestCtx) : IO Unit := do
  let init := GameState.init5p
  let r1Acts : List Action := [
    .placeWorker p0 .wood4,
    .placeWorker p1 .clay3,
    .placeWorker p2 .startingPlayerAndMinor,
    .placeWorker p3 .reedStoneWood,
    .placeWorker p4 .dayLaborer,
    .placeWorker p0 .wood3,
    .placeWorker p1 .plow1Field (.plowField c20),
    .placeWorker p2 .build1RoomOrTravelingPlayers (.build1RoomOrFood none),
    .placeWorker p3 .animalMarket5p (.animalMarket .sheep),
    .placeWorker p4 .take1Grain
  ]
  let some st2 ← assertOk ctx "pasture R1" (runActions init r1Acts) | return
  let some stP0 ← assertOk ctx "pasture R2 prefix"
    (runActions st2 [.placeWorker p2 .roundSheep, .placeWorker p3 .dayLaborer, .placeWorker p4 .clay3]) | return

  -- Livestock clamped to 1 pet slot without pasture
  assertEq ctx "P2 sheep clamped to pet slot" stP0.players[2]!.livestock.sheep 1

  -- 6 invalid fence patterns
  assertErr ctx "empty fence list rejected"
    (step stP0 (.placeWorker p0 .roundFences (.buildFences [])))
  let e23Top : FenceEdge := .horiz ⟨2, by decide⟩ ⟨3, by decide⟩
  assertErr ctx "duplicate fence edge rejected"
    (step stP0 (.placeWorker p0 .roundFences (.buildFences [e23Top, e23Top])))
  assertErr ctx "unclosed single edge rejected"
    (step stP0 (.placeWorker p0 .roundFences (.buildFences [e23Top])))
  let aroundRoom : List FenceEdge := [
    .horiz ⟨0, by decide⟩ ⟨0, by decide⟩,
    .horiz ⟨1, by decide⟩ ⟨0, by decide⟩,
    .vert  ⟨0, by decide⟩ ⟨0, by decide⟩,
    .vert  ⟨0, by decide⟩ ⟨1, by decide⟩
  ]
  assertErr ctx "fence enclosing room rejected"
    (step stP0 (.placeWorker p0 .roundFences (.buildFences aroundRoom)))
  -- 2x2 outer loop (8 edges) + 1 internal dead-end fence
  let deadEnd2x2 : List FenceEdge := [
    .horiz ⟨1, by decide⟩ ⟨3, by decide⟩,
    .horiz ⟨1, by decide⟩ ⟨4, by decide⟩,
    .horiz ⟨3, by decide⟩ ⟨3, by decide⟩,
    .horiz ⟨3, by decide⟩ ⟨4, by decide⟩,
    .vert  ⟨1, by decide⟩ ⟨3, by decide⟩,
    .vert  ⟨2, by decide⟩ ⟨3, by decide⟩,
    .vert  ⟨1, by decide⟩ ⟨5, by decide⟩,
    .vert  ⟨2, by decide⟩ ⟨5, by decide⟩,
    .horiz ⟨2, by decide⟩ ⟨3, by decide⟩ -- dead-end protrusion inside 2x2!
  ]
  assertErr ctx "internal dead-end fence rejected"
    (validateFenceLayout Farm.initial deadEnd2x2)

  -- Valid 2-cell pasture (2,3)-(2,4)
  let pasture2Cells : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨3, by decide⟩,
    .horiz ⟨2, by decide⟩ ⟨4, by decide⟩,
    .horiz ⟨3, by decide⟩ ⟨3, by decide⟩,
    .horiz ⟨3, by decide⟩ ⟨4, by decide⟩,
    .vert  ⟨2, by decide⟩ ⟨3, by decide⟩,
    .vert  ⟨2, by decide⟩ ⟨5, by decide⟩
  ]
  let some stFenced ← assertOk ctx "P0 builds valid 2-cell pasture"
    (step stP0 (.placeWorker p0 .roundFences (.buildFences pasture2Cells))) | return
  let p0After := stFenced.players[0]!
  assertEq ctx "P0 wood after 6 fences" p0After.supply.wood 1
  assertEq ctx "P0 fencesInStock" p0After.fencesInStock 9
  assertEq ctx "P0 pasture count" p0After.farm.pastureCount 1
  assertEq ctx "P0 pasture cap" (p0After.farm.pastures.map (·.capacity)) [4]
  assertEq ctx "P0 unused count" p0After.farm.unusedCount 11
  assertEq ctx "P0 score after pasture" p0After.score (-10)

  -- Disconnected second pasture at (0,4)
  let disconnected : List FenceEdge := [
    .horiz ⟨0, by decide⟩ ⟨4, by decide⟩,
    .horiz ⟨1, by decide⟩ ⟨4, by decide⟩,
    .vert  ⟨0, by decide⟩ ⟨4, by decide⟩,
    .vert  ⟨0, by decide⟩ ⟨5, by decide⟩
  ]
  assertErr ctx "disconnected pasture rejected"
    (validateFenceLayout p0After.farm (p0After.farm.fences.toList ++ disconnected))

  -- Stable doubles capacity 4 -> 8
  let farmStable := p0After.farm.setCell c23 { p0After.farm.getCell c23 with hasStable := true }
  assertEq ctx "stable doubles pasture cap" (farmStable.pastures.map (·.capacity)) [8]
  assertEq ctx "fencedStables count" farmStable.fencedStableCount 1

private def testMajorsSowBakeRenovateHarvest (ctx : TestCtx) : IO Unit := do
  let init := GameState.init5p
  let richP0 : PlayerState := {
    init.players[0]! with
    supply := { wood := 6, clay := 10, reed := 3, stone := 12, food := 3, grain := 3, vegetable := 1 }
    farm := Farm.initial.setCell c20 { tile := .field none, hasStable := false }
  }
  let baseSt : GameState := {
    init with
    round := 4
    players := init.players.set! 0 richP0
    spaces := #[
      { id := .roundMajorOrMinor },
      { id := .roundSowAndBake },
      { id := .roundRenovation1 },
      { id := .roundRenovation2 },
      { id := .dayLaborer }
    ]
  }
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.modify 0 (fun p => { p with availableWorkers := 2 }) }

  let some s1 ← assertOk ctx "buy fireplace2"
    (step baseSt (.placeWorker p0 .roundMajorOrMinor (.buyMajor { id := .fireplace2 }))) | return
  assertEq ctx "fireplace2 clay" s1.players[0]!.supply.clay 8

  let some s2 ← assertOk ctx "upgrade fireplace2 -> cookingHearth4"
    (step (reopen s1) (.placeWorker p0 .roundMajorOrMinor
      (.buyMajor { id := .cookingHearth4, upgradeFrom := some .fireplace2 }))) | return
  assertTrue ctx "fireplace2 returned on upgrade" (s2.availableMajors.contains .fireplace2)
  assertEq ctx "upgrade free clay unchanged" s2.players[0]!.supply.clay 8

  let some s3 ← assertOk ctx "buy well"
    (step (reopen s2) (.placeWorker p0 .roundMajorOrMinor (.buyMajor { id := .well }))) | return
  assertEq ctx "well scheduled 5 rounds" s3.players[0]!.scheduledFood [(5, 1), (6, 1), (7, 1), (8, 1), (9, 1)]

  -- Duplicate bake device rejected
  assertErr ctx "duplicate bake improvement rejected"
    (step (reopen s3) (.placeWorker p0 .roundSowAndBake (.sowAndBake [] [(.cookingHearth4, 1), (.cookingHearth4, 1)])))

  let some s4 ← assertOk ctx "sow + bake"
    (step (reopen s3) (.placeWorker p0 .roundSowAndBake (.sowAndBake [(c20, .grain)] [(.cookingHearth4, 1)]))) | return
  assertEq ctx "sow grain=3 on field" (s4.players[0]!.farm.getCell c20).tile (.field (some (.grain, 3)))
  assertEq ctx "bake cookingHearth4 food" s4.players[0]!.supply.food 6
  assertEq ctx "grain after sow+bake" s4.players[0]!.supply.grain 1

  let some s5 ← assertOk ctx "renovate wood->clay + pottery"
    (step (reopen s4) (.placeWorker p0 .roundRenovation1 (.renovateAndMajor (some { id := .pottery })))) | return
  assertEq ctx "house renovated to clay" s5.players[0]!.farm.houseType .clay
  assertEq ctx "clay after reno+pottery" s5.players[0]!.supply.clay 4

  let some s5b ← assertOk ctx "renovate clay->stone"
    (step (reopen s5) (.placeWorker p0 .roundRenovation2 .none)) | return
  assertEq ctx "house renovated to stone" s5b.players[0]!.farm.houseType .stone
  assertErr ctx "stone house cannot renovate again"
    (step (reopen s5b) (.placeWorker p0 .roundRenovation2 .none))

  -- ClayOven bake limit > 1 rejected
  assertErr ctx "clayOven bake > 1 rejected"
    (step (reopen s5b) (.placeWorker p0 .roundMajorOrMinor
      (.buyMajor { id := .clayOven, immediateBake := [(.clayOven, 2)] })))

  let some s6 ← assertOk ctx "buy clayOven + immediate bake 1"
    (step (reopen s5b) (.placeWorker p0 .roundMajorOrMinor
      (.buyMajor { id := .clayOven, immediateBake := [(.clayOven, 1)] }))) | return
  assertEq ctx "clayOven food" s6.players[0]!.supply.food 11
  assertEq ctx "clayOven grain" s6.players[0]!.supply.grain 0

  -- Trigger harvest
  let s6Ready := { s6 with
    phase := .work p0
    players := s6.players.map (fun p => { p with availableWorkers := if p.id == p0 then 1 else 0 }) }
  let some sHarv ← assertOk ctx "enter harvest" (step s6Ready (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "harvestFeeding phase" sHarv.phase (.harvestFeeding p0)
  assertEq ctx "harvested 1 grain" sHarv.players[0]!.supply.grain 1
  assertEq ctx "field remaining 2" (sHarv.players[0]!.farm.getCell c20).tile (.field (some (.grain, 2)))

  let some sWs ← assertOk ctx "pottery harvest convert" (step sHarv (.useWorkshopHarvest p0 .pottery)) | return
  assertEq ctx "pottery clay decremented" sWs.players[0]!.supply.clay 0
  assertEq ctx "pottery food gained" sWs.players[0]!.supply.food 15
  assertErr ctx "pottery double use in same harvest rejected" (step sWs (.useWorkshopHarvest p0 .pottery))

  let some sR5 ← assertOk ctx "confirm all feeding"
    (runActions sWs [.confirmFeeding p0, .confirmFeeding p1, .confirmFeeding p2, .confirmFeeding p3, .confirmFeeding p4]) | return
  assertEq ctx "round 5 after harvest" sR5.round 5
  assertEq ctx "P0 food after -4 feed +1 well" sR5.players[0]!.supply.food 12
  assertEq ctx "P1 begging cards (3 food - 4 req)" sR5.players[1]!.beggingCards 1
  assertEq ctx "remaining well rounds" sR5.players[0]!.scheduledFood [(6, 1), (7, 1), (8, 1), (9, 1)]

private def testCardDslHooksAndDraft (ctx : TestCtx) : IO Unit := do
  -- Draft rotation (2 picks)
  let occPool := [159, 181, 202, 249, 159, 181, 202, 249, 159, 181]
  let minorPool := [11, 18, 54, 58, 337, 11, 18, 54, 58, 337]
  let d0 := GameState.init5pWithCards occPool minorPool 123 true
  assertEq ctx "draft starts in phase draft 1" d0.phase (.draft 1)
  let pick1 := [p0, p1, p2, p3, p4].map fun pid =>
    let pl := d0.players[pid.val]!
    .draftPick pid pl.draftOccPack.head! pl.draftMinorPack.head!
  let some dDone ← assertOk ctx "draft round 1 auto-completes last card" (runActions d0 pick1) | return
  assertEq ctx "post-draft phase work 0" dDone.phase (.work p0)
  assertEq ctx "post-draft P0 occ count" dDone.players[0]!.handOccupations.length 2
  assertEq ctx "post-draft P0 minor count" dDone.players[0]!.handMinors.length 2
  assertEq ctx "post-draft draft packs empty" (dDone.players.all fun p => p.draftOccPack.isEmpty && p.draftMinorPack.isEmpty) true

  -- Card prereq failure: Quarry (54) requires 2 occupations
  let base := GameState.init5p
  let sSetup : GameState := {
    base with
    spaces := base.spaces.push { id := .roundMajorOrMinor } |>.push { id := .roundSowAndBake }
    players := base.players
      |>.modify 0 (fun p => { p with
        handOccupations := [159, 202]
        handMinors := [11, 337, 18, 54, 58]
        supply := { p.supply with wood := 10, reed := 4, food := 5, grain := 1, vegetable := 1 } })
      |>.modify 1 (fun p => { p with supply := { p.supply with wood := 5, reed := 2, food := 3 } })
      |>.modify 2 (fun p => { p with
        playedOccupations := [249]
        handOccupations := [181]
        familyMembers := 4
        availableWorkers := 2
        supply := { p.supply with food := 3 } })
  }
  assertErr ctx "Quarry prereq 2 occs enforced"
    (step sSetup (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 54 })))

  -- Head of Family (159) space sharing
  let some sOcc ← assertOk ctx "play occ 159" (step sSetup (.placeWorker p0 .occupationBasic (.playOccupation 159))) | return
  assertEq ctx "1st occupation fee-free" sOcc.players[0]!.supply.food 5
  let some sRoomP1 ← assertOk ctx "P1 build room" (step sOcc (.placeWorker p1 .buildRoomsOrStables (.buildRoomsAndStables [c01] []))) | return
  assertErr ctx "non-159 blocked from sharing"
    (step sRoomP1 (.placeWorker p2 .buildRoomsOrStables (.buildRoomsAndStables [c20] [])))
  let some sShared ← assertOk ctx "P0 shares with 159"
    (step { sRoomP1 with phase := .work p0 } (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [c01] []))) | return
  assertEq ctx "shared occupants list" ((sShared.spaces.find? (·.id == .buildRoomsOrStables)).get!.occupants) [p1, p0]

  -- Field (11) passLeft + self PendingChoice
  let sFieldReady := { sShared with
    phase := .work p0
    players := sShared.players.modify 0 (fun p => { p with availableWorkers := 2 }) }
  let some sFieldChoice ← assertOk ctx "play Field 11"
    (step sFieldReady (.placeWorker p0 .startingPlayerAndMinor (.startingPlayer (some { cardId := 11 })))) | return
  assertTrue ctx "Field 11 passed left to P1" (sFieldChoice.players[1]!.handMinors.contains 11)
  assertTrue ctx "Field 11 not in P0 playedMinors" (!sFieldChoice.players[0]!.playedMinors.contains 11)
  let some sAfterField ← assertOk ctx "resolve Field plow" (step sFieldChoice (.resolveChoice p0 (.plowCoord c20))) | return
  assertEq ctx "Field 11 plowed 1 field" sAfterField.players[0]!.farm.fieldCount 1

  -- Quarry (54) + Seasonal Worker (202) R6 choice
  let sR6 : GameState := { sAfterField with
    round := 6
    phase := .work p0
    players := sAfterField.players.modify 0 (fun p => { p with
      playedOccupations := 202 :: p.playedOccupations
      playedMinors := 54 :: p.playedMinors
      availableWorkers := 2 }) }
  let some sDayL ← assertOk ctx "R6 dayLaborer choice" (step sR6 (.placeWorker p0 .dayLaborer)) | return
  let some sDayLDone ← assertOk ctx "resolve Seasonal Worker veg" (step sDayL (.resolveChoice p0 (.chooseResource .vegetable))) | return
  assertEq ctx "Quarry +3 stone" sDayLDone.players[0]!.supply.stone 3
  assertEq ctx "Seasonal Worker +1 veg" sDayLDone.players[0]!.supply.vegetable 2

  -- Puppeteer (249) opponent-turn interrupt + Cook (181)
  let sTPReady := { sDayLDone with
    phase := .work p0
    spaces := sDayLDone.spaces.map (fun sp => { sp with occupants := [] })
    players := sDayLDone.players.modify 0 (fun p => { p with availableWorkers := 2 }) }
  let some sPupPrompt ← assertOk ctx "Traveling Players triggers Puppeteer"
    (step sTPReady (.placeWorker p0 .build1RoomOrTravelingPlayers (.build1RoomOrFood none))) | return
  let promptedIsP2 := match sPupPrompt.phase with | .awaitingChoice pr => pr.player == p2 && pr.sourceCard == 249 | _ => false
  assertTrue ctx "Puppeteer prompt targets P2" promptedIsP2
  let some sPupDone ← assertOk ctx "P2 plays Cook via Puppeteer"
    (step sPupPrompt (.resolveChoice p2 (.playOccupation 181))) | return
  assertEq ctx "Cook reduces 4-adult food 8->6" sPupDone.players[2]!.effectiveRequiredFood 6
  assertEq ctx "Puppeteer resumes P1 turn" sPupDone.phase (.work p1)

  -- Clay Deposit (337) dynamic cardSpace (prereq: 3 occupations)
  let sCDTooFew := { sPupDone with
    phase := .work p0
    players := sPupDone.players.modify 0 (fun p => { p with availableWorkers := 3 }) }
  assertErr ctx "Clay Deposit 337 requires 3 occupations"
    (step sCDTooFew (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 337 })))
  let sCDReady := { sCDTooFew with
    players := sCDTooFew.players.modify 0 (fun p => { p with
      playedOccupations := [159, 202, 218] }) }
  let some sCD1 ← assertOk ctx "play Clay Deposit 337"
    (step sCDReady (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 337 }))) | return
  assertTrue ctx "cardSpace 337 added" (sCD1.spaces.any (fun sp => sp.id == .cardSpace 337 p0))
  let p0Food0 := sCD1.players[0]!.supply.food
  let some sCD2 ← assertOk ctx "P1 uses Clay Deposit 337" (step sCD1 (.placeWorker p1 (.cardSpace 337 p0))) | return
  assertEq ctx "P1 gets 5 clay" sCD2.players[1]!.supply.clay 5
  assertEq ctx "P0 gets 1 food fee" sCD2.players[0]!.supply.food (p0Food0 + 1)
  let some sCD3 ← assertOk ctx "P0 uses own Clay Deposit 337"
    (step { sCD2 with phase := .work p0, spaces := sCD2.spaces.map (fun sp => { sp with occupants := [] }) }
      (.placeWorker p0 (.cardSpace 337 p0))) | return
  let some sCD4 ← assertOk ctx "P0 chooses +2 bonus pts" (step sCD3 (.resolveChoice p0 (.takeClayOrPoints true))) | return
  assertEq ctx "P0 bonusPointsEarned=2" sCD4.players[0]!.bonusPointsEarned 2

  -- Animal Yard (58) capacity
  let p0Yard := { sCD4.players[0]! with playedMinors := 58 :: sCD4.players[0]!.playedMinors }
  assertTrue ctx "AnimalYard allows 3 sheep" (canAccommodateWithMods p0Yard.capacityMods Farm.initial { sheep := 3 })
  assertTrue ctx "AnimalYard rejects 4 sheep" (!canAccommodateWithMods p0Yard.capacityMods Farm.initial { sheep := 4 })

  -- Beanfield (18) virtual field sow & harvest
  let sBFReady := { sCD4 with
    round := 4
    phase := .work p0
    spaces := sCD4.spaces.map (fun sp => { sp with occupants := [] })
    players := sCD4.players.modify 0 (fun p => { p with availableWorkers := 2, supply := { p.supply with wood := 3, vegetable := 1 } }) }
  let some sBF1 ← assertOk ctx "play Beanfield 18" (step sBFReady (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 18 }))) | return
  let fieldsBefore := sBF1.players[0]!.farm.fieldCount
  let some sBF2 ← assertOk ctx "sow Beanfield 18"
    (step { sBF1 with phase := .work p0, spaces := sBF1.spaces.map (fun sp => { sp with occupants := [] }) }
      (.placeWorker p0 .roundSowAndBake (.sowAndBake [] [] [18]))) | return
  let sBF3 := { sBF2 with
    phase := .work p0
    players := sBF2.players.map (fun p => { p with availableWorkers := if p.id == p0 then 1 else 0 }) }
  let some sBFHarv ← assertOk ctx "harvest Beanfield 18" (step sBF3 (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "Beanfield veg harvested=1" sBFHarv.players[0]!.supply.vegetable 1
  assertEq ctx "Beanfield remaining=1" (sBFHarv.players[0]!.cardStates.find? (·.cardId == 18)).get!.virtualFields.head!.remaining 1
  assertEq ctx "Beanfield does not add farm field" sBFHarv.players[0]!.farm.fieldCount fieldsBefore

private def testJsonRpcAndPrivacy (ctx : TestCtx) : IO Unit := do
  -- Round-trip init -> step -> view
  let initJsonStr := handleJsonRequest "{\"cmd\":\"init\",\"seed\":42}"
  let some initJ ← assertOk ctx "parse init json" (Json.parse initJsonStr) | return
  let some okInit ← assertOk ctx "init ok field" (initJ.getObjValAs? Bool "ok") | return
  assertTrue ctx "init ok == true" okInit
  let some stInit ← assertOk ctx "decode init state" (initJ.getObjValAs? GameState "state") | return

  let stepReq := (Json.mkObj [
    ("cmd", toJson "step"),
    ("state", toJson stInit),
    ("action", toJson (Action.placeWorker p0 .wood4))
  ]).compress
  let stepRespStr := handleJsonRequest stepReq
  let some stepJ ← assertOk ctx "parse step json" (Json.parse stepRespStr) | return
  let some stAfter ← assertOk ctx "decode step state" (stepJ.getObjValAs? GameState "state") | return
  let some viewAfter ← assertOk ctx "decode view" (stepJ.getObjValAs? GameView "view") | return
  assertEq ctx "JSON step P0 wood" stAfter.players[0]!.supply.wood 4
  assertEq ctx "JSON view totalScore" viewAfter.playerViews[0]!.totalScore (-14)

  let viewRespStr := handleJsonRequest ((Json.mkObj [("cmd", toJson "view"), ("state", toJson stAfter)]).compress)
  let some viewJ ← assertOk ctx "parse view cmd json" (Json.parse viewRespStr) | return
  let some viewOk ← assertOk ctx "view cmd ok field" (viewJ.getObjValAs? Bool "ok") | return
  assertEq ctx "view cmd ok" viewOk true

  -- Error envelopes
  let badRespStr := handleJsonRequest ((Json.mkObj [
    ("cmd", toJson "step"),
    ("state", toJson stInit),
    ("action", toJson (Action.placeWorker p1 .wood4))
  ]).compress)
  let some badJ ← assertOk ctx "parse bad turn json" (Json.parse badRespStr) | return
  let some badOk ← assertOk ctx "bad turn ok field" (badJ.getObjValAs? Bool "ok") | return
  let some badKind ← assertOk ctx "bad turn kind field" (badJ.getObjValAs? String "kind") | return
  assertEq ctx "bad turn ok=false" badOk false
  assertEq ctx "bad turn kind=gameError" badKind "gameError"

  let parseErrStr := handleJsonRequest "{invalid"
  let some peJ ← assertOk ctx "parse malformed error envelope" (Json.parse parseErrStr) | return
  let some peKind ← assertOk ctx "malformed kind field" (peJ.getObjValAs? String "kind") | return
  assertEq ctx "malformed kind=parseError" peKind "parseError"

  -- Privacy boundary test 1: secret IDs in hand & draft must NOT appear in publicView
  let secretSt : GameState := {
    stInit with
    players := stInit.players.modify 0 (fun p => { p with
      handOccupations := [98765]
      handMinors := [87654]
      draftOccPack := [76543]
      draftMinorPack := [65432] })
  }
  let pubStr := (toJson (mkPublicGameView secretSt)).compress
  let privStr := (toJson (mkPrivateHands secretSt)).compress
  assertTrue ctx "publicView hides handOccupations" (!containsSubstr pubStr "98765")
  assertTrue ctx "publicView hides handMinors" (!containsSubstr pubStr "87654")
  assertTrue ctx "publicView hides draftOccPack" (!containsSubstr pubStr "76543")
  assertTrue ctx "publicView hides draftMinorPack" (!containsSubstr pubStr "65432")
  assertTrue ctx "privateHands contains handOccupations" (containsSubstr privStr "98765")
  assertTrue ctx "privateHands contains draftMinorPack" (containsSubstr privStr "65432")

  -- Privacy boundary test 2: awaitingChoice prompt options masked in publicView, visible in target privateHand
  let promptSt : GameState := {
    stInit with
    phase := .awaitingChoice {
      id := "secret-puppeteer"
      player := p2
      sourceCard := 249
      description := "choose"
      options := [.pass, .playOccupation 55555]
    }
  }
  let pubPromptStr := (toJson (mkPublicGameView promptSt)).compress
  let privP0Str := (toJson (mkPrivateHands promptSt)[0]!).compress
  let privP2Str := (toJson (mkPrivateHands promptSt)[2]!).compress
  assertTrue ctx "publicView masks awaitingChoice options" (!containsSubstr pubPromptStr "55555")
  assertTrue ctx "non-target privateHand lacks prompt options" (!containsSubstr privP0Str "55555")
  assertTrue ctx "target privateHand contains prompt options" (containsSubstr privP2Str "55555")

  -- Card catalog command returns all 308 registered cards
  let cardsRespStr := handleJsonRequest "{\"cmd\":\"cards\"}"
  let some cardsJ ← assertOk ctx "parse cards cmd json" (Json.parse cardsRespStr) | return
  let some cardsOk ← assertOk ctx "cards cmd ok field" (cardsJ.getObjValAs? Bool "ok") | return
  assertEq ctx "cards cmd ok" cardsOk true
  let some cardsArr ← assertOk ctx "decode cards catalog" (cardsJ.getObjValAs? (Array CardCatalogEntry) "cards") | return
  assertEq ctx "cards catalog count is 308" cardsArr.size 308
  -- Verify structural metadata (e.g., No.14 Baker's Oven returns oven and has bakeSpec)
  let c14 := cardsArr.find? (·.id == 14)
  assertEq ctx "card 14 returnMajorKind=oven" (c14.bind (·.returnMajorKind)) (some "oven")
  assertTrue ctx "card 14 has bakeSpec" (c14.any (fun s => s.bakeSpec.isSome))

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
      let immBake := if mid.grantsImmediateBake && p.supply.grain ≥ 1 then [(mid, 1)] else []
      let upg := if mid.isCookingHearth then p.majors.find? (·.isFireplace) else none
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
      (allCoords.filter fun c => let cell := p.farm.getCell c; cell.tile == .empty && !cell.hasStable)
        |>.map (fun c => .placeWorker expected .plow1Field (.plowField c))
    let fallbacks : List Action := [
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
    let candidates := buyActs ++ bakeActs ++ renoActs ++ plowActs ++ fallbacks
    match candidates.findSome? (fun a => match step st a with | .ok st' => some st' | .error _ => none) with
    | some st' => .ok st'
    | none     => .error (.invalidOption s!"autoStep stuck at round {st.round}")

private def simulateToEnd (st : GameState) (maxSteps : Nat := 500) : Except GameError GameState :=
  match maxSteps with
  | 0     => .error (.invalidOption "simulation exceeded maxSteps")
  | n + 1 =>
    match st.phase with
    | .gameOver => .ok st
    | _ =>
      match autoStep st with
      | .error e => .error e
      | .ok st'  => simulateToEnd st' n

private def testEMinorsBatchA (ctx : TestCtx) : IO Unit := do
  assertEq ctx "eMinorCards total count" eMinorCards.length 53

  -- 1. Scheduled resource/food cards: Carp Pond (31), Private Forest (45), Sack Cart (46), Reed Pond (48), Dovecote (57), Animal Pen (24), Fruit Tree (43)
  let base := GameState.init5p
  let sSchedSetup : GameState := {
    base with
    round := 2
    spaces := #[
      { id := .roundMajorOrMinor },
      { id := .dayLaborer },
      { id := .fishing, accumulated := 2 },
      { id := .take1Grain },
      { id := .roundStone1, accumulated := 1 },
      { id := .roundSowAndBake }
    ]
    players := base.players.modify 0 fun p => { p with
      playedOccupations := [159, 181, 202, 249] -- 4 occupations
      majors := [.fireplace2, .well]             -- 2 improvements
      handMinors := [31, 45, 46, 48, 24, 43, 57, 38, 44, 16, 39, 42, 52, 55, 60, 21, 23, 28, 29, 59, 12, 22, 30, 32, 35, 51, 53, 56]
      livestock := { sheep := 1 }
      supply := { wood := 10, clay := 5, reed := 3, stone := 6, food := 10, grain := 2, vegetable := 1 }
      farm := (Farm.initial.setCell c20 { tile := .field none, hasStable := false }) }
  }
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.modify 0 (fun p => { p with availableWorkers := 2 }) }

  let some s31 ← assertOk ctx "play Carp Pond 31" (step sSchedSetup (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 31 }))) | return
  assertEq ctx "Carp Pond odd future rounds (R2)" s31.players[0]!.scheduledFood [(3, 1), (5, 1), (7, 1), (9, 1), (11, 1), (13, 1)]
  let some s45 ← assertOk ctx "play Private Forest 45" (step (reopen s31) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 45 }))) | return
  assertEq ctx "Private Forest even wood rounds (R2)" s45.players[0]!.scheduledResources [(4, .wood, 1), (6, .wood, 1), (8, .wood, 1), (10, .wood, 1), (12, .wood, 1), (14, .wood, 1)]
  let some s46 ← assertOk ctx "play Sack Cart 46" (step (reopen s45) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 46 }))) | return
  assertTrue ctx "Sack Cart includes R5 grain" (s46.players[0]!.scheduledResources.contains (5, .grain, 1))
  let some s48 ← assertOk ctx "play Reed Pond 48" (step (reopen s46) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 48 }))) | return
  assertTrue ctx "Reed Pond includes R3 reed" (s48.players[0]!.scheduledResources.contains (3, .reed, 1))
  let some s24 ← assertOk ctx "play Animal Pen 24" (step (reopen s48) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 24 }))) | return
  assertTrue ctx "Animal Pen includes R3 food=2" (s24.players[0]!.scheduledFood.contains (3, 2))
  let some s43 ← assertOk ctx "play Fruit Tree 43" (step (reopen s24) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 43 }))) | return
  assertTrue ctx "Fruit Tree includes R8 food=1" (s43.players[0]!.scheduledFood.contains (8, 1))
  let some s57 ← assertOk ctx "play Dovecote 57" (step (reopen s43) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 57 }))) | return
  assertTrue ctx "Dovecote includes R10 food=1" (s57.players[0]!.scheduledFood.contains (10, 1))

  -- 2. Pass-left minors: Building Material (16), Market Stall (39), Helpful Neighbors (42), Stable (52), Cattle Market (60), Stone House Extension (55)
  let some s16p ← assertOk ctx "play Building Material 16" (step (reopen s57) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 16 }))) | return
  assertTrue ctx "Building Material passed left to P1" (s16p.players[1]!.handMinors.contains 16)
  let some s16 ← assertOk ctx "resolve Building Material clay" (step s16p (.resolveChoice p0 (.chooseResource .clay))) | return
  assertEq ctx "Building Material +1 clay" s16.players[0]!.supply.clay (s57.players[0]!.supply.clay + 1)

  let some s39 ← assertOk ctx "play Market Stall 39" (step (reopen s16) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 39 }))) | return
  assertEq ctx "Market Stall grain-1" s39.players[0]!.supply.grain (s16.players[0]!.supply.grain - 1)
  assertEq ctx "Market Stall veg+1" s39.players[0]!.supply.vegetable (s16.players[0]!.supply.vegetable + 1)
  assertTrue ctx "Market Stall passed left to P1" (s39.players[1]!.handMinors.contains 39)

  let some s42p ← assertOk ctx "play Helpful Neighbors 42 (clay branch)"
    (step (reopen s39) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 42, payment := { branchChoices := [true] } }))) | return
  assertEq ctx "Helpful Neighbors paid clay" s42p.players[0]!.supply.clay (s39.players[0]!.supply.clay - 1)
  let some s42 ← assertOk ctx "resolve Helpful Neighbors stone" (step s42p (.resolveChoice p0 (.chooseResource .stone))) | return
  assertEq ctx "Helpful Neighbors +1 stone" s42.players[0]!.supply.stone (s39.players[0]!.supply.stone + 1)

  let some s52p ← assertOk ctx "play Stable 52" (step (reopen s42) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 52 }))) | return
  let woodBeforeStable := s52p.players[0]!.supply.wood
  let some s52 ← assertOk ctx "resolve free stable at (2,3)" (step s52p (.resolveChoice p0 (.buildFreeStableCoord c23))) | return
  assertTrue ctx "Stable 52 placed free stable" (s52.players[0]!.farm.getCell c23).hasStable
  assertEq ctx "Stable 52 wood unchanged on placement" s52.players[0]!.supply.wood woodBeforeStable

  let some s60 ← assertOk ctx "play Cattle Market 60" (step (reopen s52) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 60 }))) | return
  assertEq ctx "Cattle Market sheep=0" s60.players[0]!.livestock.sheep 0
  assertEq ctx "Cattle Market cattle=1" s60.players[0]!.livestock.cattle 1

  -- Stone House Extension (55) prereq check & execution
  assertErr ctx "Stone House Ext 55 requires stone house"
    (step (reopen s60) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 55 })))
  let sStoneReady := { reopen s60 with
    players := s60.players.modify 0 fun p => { p with farm := { p.farm with houseType := .stone } } }
  let some s55p ← assertOk ctx "play Stone House Ext 55" (step sStoneReady (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 55 }))) | return
  let some s55 ← assertOk ctx "resolve Stone House Ext room (0,1)" (step s55p (.resolveChoice p0 (.buildFreeRoomCoord c01))) | return
  assertEq ctx "Stone House Ext rooms=3" s55.players[0]!.farm.roomCount 3

  -- 3. Outhouse (44) & Madonna Statue (38)
  let some s44 ← assertOk ctx "play Outhouse 44" (step (reopen s55) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 44 }))) | return
  assertTrue ctx "Outhouse 44 played" (s44.players[0]!.hasCard 44)
  assertErr ctx "Madonna Statue wrong sacrifice count rejected"
    (step (reopen s44) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 38, payment := { sacrificed := [.major .fireplace2] } })))
  let some s38 ← assertOk ctx "play Madonna Statue 38 sacrificing 2 majors"
    (step (reopen s44) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 38, payment := { sacrificed := [.major .fireplace2, .major .well] } }))) | return
  assertTrue ctx "Madonna Statue played" (s38.players[0]!.hasCard 38)
  assertTrue ctx "Madonna returned fireplace2 to supply" (s38.availableMajors.contains .fireplace2)

  -- 4. Endgame bonus cards: Half-timbered House (21), Clogs (28), Manger (23)
  let pBonus := { s38.players[0]! with
    playedMinors := [21, 28, 23]
    farm := { s38.players[0]!.farm with houseType := .stone } }
  let pNoBonus := { pBonus with playedMinors := [] }
  assertEq ctx "Half-timbered(3)+Clogs(2) = +5 bonus" (pBonus.scoreSummary.bonusPoints - pNoBonus.scoreSummary.bonusPoints) (5 : Int)

  -- 5. Capacity cards: Shepherd's Pipe (29) & Drinking Trough (59)
  let farmWithStable := Farm.initial.setCell c23 { tile := .empty, hasStable := true }
  let pipeMods : CapacityModifiers := { shepherdPipeActive := true }
  assertTrue ctx "Shepherd's Pipe allows 2 sheep in unfenced stable (+1 pet = 3)" (canAccommodateWithMods pipeMods farmWithStable { sheep := 3 })
  assertTrue ctx "Shepherd's Pipe rejects 4 sheep in 1 unfenced stable (+1 pet)" (!canAccommodateWithMods pipeMods farmWithStable { sheep := 4 })
  let pasture2 := syncPastureTiles { Farm.initial with fences := #[
    .horiz ⟨2, by decide⟩ ⟨3, by decide⟩, .horiz ⟨2, by decide⟩ ⟨4, by decide⟩,
    .horiz ⟨3, by decide⟩ ⟨3, by decide⟩, .horiz ⟨3, by decide⟩ ⟨4, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨3, by decide⟩, .vert ⟨2, by decide⟩ ⟨5, by decide⟩
  ] } [[c23, ⟨⟨2, by decide⟩, ⟨4, by decide⟩⟩]]
  let troughMods : CapacityModifiers := { drinkingTroughCount := 1 }
  assertTrue ctx "Drinking Trough raises 2-cell pasture 4->6 (+1 pet = 7)" (canAccommodateWithMods troughMods pasture2 { boar := 7 })
  assertTrue ctx "Drinking Trough rejects 8 boar" (!canAccommodateWithMods troughMods pasture2 { boar := 8 })

  -- 6. Action triggers: Fishing Rod (12), Canoe (30), Raft (22), Corn Scoop (35), Stone Tongs (56), Potato Dibber (32), Spindle (51), Butter Churn (53)
  let sTrig : GameState := {
    base with
    round := 8
    spaces := #[
      { id := .fishing, accumulated := 1 },
      { id := .take1Grain },
      { id := .roundStone1, accumulated := 1 },
      { id := .roundSowAndBake },
      { id := .dayLaborer }
    ]
    players := base.players.modify 0 fun p => { p with
      playedMinors := [12, 30, 22, 35, 56, 32, 51, 53]
      livestock := { sheep := 5, cattle := 2 }
      supply := { food := 0, reed := 0, grain := 0, stone := 0, vegetable := 1 }
      farm := Farm.initial.setCell c20 { tile := .field none, hasStable := false } }
  }
  let some sFishP ← assertOk ctx "fishing with 12+30+22 (R8)" (step sTrig (.placeWorker p0 .fishing)) | return
  let some sFish ← assertOk ctx "resolve Raft 22 reed" (step sFishP (.resolveChoice p0 (.chooseResource .reed))) | return
  assertEq ctx "Fishing R8 (1+2+1=4 food)" sFish.players[0]!.supply.food 4
  assertEq ctx "Fishing Canoe+Raft (2 reed)" sFish.players[0]!.supply.reed 2

  let some sGrain ← assertOk ctx "take1Grain with Corn Scoop 35" (step (reopen sFish) (.placeWorker p0 .take1Grain)) | return
  assertEq ctx "Corn Scoop gives 2 grain" sGrain.players[0]!.supply.grain 2

  let some sStone ← assertOk ctx "roundStone1 with Stone Tongs 56" (step (reopen sGrain) (.placeWorker p0 .roundStone1)) | return
  assertEq ctx "Stone Tongs gives 2 stone" sStone.players[0]!.supply.stone 2

  let some sSow ← assertOk ctx "sow veg with Potato Dibber 32" (step (reopen sStone) (.placeWorker p0 .roundSowAndBake (.sowAndBake [(c20, .vegetable)] []))) | return
  assertEq ctx "Potato Dibber plants 3 veg" (sSow.players[0]!.farm.getCell c20).tile (.field (some (.vegetable, 3)))

  -- Spindle (51) + Butter Churn (53) in field harvest (round 9)
  let sHarvReady : GameState := { sSow with
    round := 9
    phase := .work p0
    spaces := sSow.spaces.map (fun sp => { sp with occupants := [] })
    players := sSow.players.map (fun p => { p with availableWorkers := if p.id == p0 then 1 else 0 }) }
  let foodBeforeHarv := sHarvReady.players[0]!.supply.food
  let some sHarv ← assertOk ctx "R9 harvest with Spindle+ButterChurn" (step sHarvReady (.placeWorker p0 .dayLaborer)) | return
  -- dayLaborer(+2) + Spindle(sheep=5 -> +2) + ButterChurn(sheep/3=1 + cattle/2=1 -> +2) = +6
  assertEq ctx "Spindle+ButterChurn field-phase food" sHarv.players[0]!.supply.food (foodBeforeHarv + 6)

private def testEMinorsBatchB (ctx : TestCtx) : IO Unit := do
  let base := GameState.init5p
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.modify 0 (fun p => { p with availableWorkers := 3 }) }
  let sBase : GameState := {
    base with
    round := 3
    spaces := #[
      { id := .roundMajorOrMinor },
      { id := .startingPlayerAndMinor },
      { id := .buildRoomsOrStables },
      { id := .roundRenovation1 },
      { id := .roundSowAndBake },
      { id := .plow1Field },
      { id := .roundPlowAndSow },
      { id := .wood3, accumulated := 3 },
      { id := .occupationBasic },
      { id := .dayLaborer }
    ]
    players := base.players.modify 0 fun p => { p with
      playedOccupations := [159, 181, 202]
      handOccupations := [249]
      handMinors := [13, 14, 15, 17, 19, 20, 25, 26, 27, 33, 34, 36, 37, 40, 41, 47, 49, 50, 61, 62, 338]
      majors := [.clayOven, .fireplace2, .joinery]
      livestock := { sheep := 1, boar := 1 }
      supply := { wood := 20, clay := 15, reed := 6, stone := 10, food := 15, grain := 10, vegetable := 5 } }
    availableMajors := [.fireplace3, .cookingHearth4, .cookingHearth5, .stoneOven, .pottery, .basketmakersWorkshop, .well]
  }

  -- No.13 Axe: wood room costs 2 wood + 2 reed
  let some s13 ← assertOk ctx "play Axe 13" (step sBase (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 13 }))) | return
  let w0 := s13.players[0]!.supply.wood
  let r0 := s13.players[0]!.supply.reed
  let some s13r ← assertOk ctx "build wood room with Axe" (step (reopen s13) (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [c01] []))) | return
  assertEq ctx "Axe wood cost=2" s13r.players[0]!.supply.wood (w0 - 2)
  assertEq ctx "Axe reed cost=2" s13r.players[0]!.supply.reed (r0 - 2)

  -- No.14 Baker's Oven: returns clayOven, immediate bake up to 2 grain -> 10 food
  let some s14p ← assertOk ctx "play Baker's Oven 14" (step (reopen s13r) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 14 }))) | return
  assertTrue ctx "clayOven returned by Baker's Oven" (s14p.availableMajors.contains .clayOven)
  let f14 := s14p.players[0]!.supply.food
  let some s14 ← assertOk ctx "resolve Baker's Oven immediate bake" (step s14p (.resolveChoice p0 (.bakeBread [(.card 14, 2)]))) | return
  assertEq ctx "Baker's Oven +10 food" s14.players[0]!.supply.food (f14 + 10)

  -- No.15 Baking Tray: stoneOven in minor slot with 1 stone discount; Wood-fired Oven (No.27) with 1 wood discount
  let some s15 ← assertOk ctx "play Baking Tray 15" (step (reopen s14) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 15 }))) | return
  let st15 := s15.players[0]!.supply.stone
  let some s15so ← assertOk ctx "build stoneOven in minor slot w/ discount"
    (step (reopen s15) (.placeWorker p0 .startingPlayerAndMinor (.startingPlayer none (some { id := .stoneOven, discountRes := some .stone })))) | return
  assertTrue ctx "owns stoneOven" (s15so.players[0]!.majors.contains .stoneOven)
  assertEq ctx "Baking Tray discounted stoneOven stone 3->2" s15so.players[0]!.supply.stone (st15 - 2)

  let w27 := s15so.players[0]!.supply.wood
  let some s27p ← assertOk ctx "play Wood-fired Oven 27 w/ wood discount"
    (step (reopen s15so) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 27, payment := { discountRes := some .wood } }))) | return
  assertEq ctx "Baking Tray discounted Wood-fired Oven wood 3->2" s27p.players[0]!.supply.wood (w27 - 2)
  let f27 := s27p.players[0]!.supply.food
  let some s27 ← assertOk ctx "resolve Wood-fired Oven immediate bake 1" (step s27p (.resolveChoice p0 (.bakeBread [(.card 27, 1)]))) | return
  assertEq ctx "Wood-fired Oven 1 grain -> 3 food" s27.players[0]!.supply.food (f27 + 3)

  -- No.17 Windmill: anytime grain 1 -> 2 food (not baking)
  let some s17 ← assertOk ctx "play Windmill 17" (step (reopen s27) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 17 }))) | return
  let f17 := s17.players[0]!.supply.food
  let some s17c ← assertOk ctx "Windmill convert 1 grain" (step s17 (.convertToFood p0 .windmillGrain 1)) | return
  assertEq ctx "Windmill grain->2 food" s17c.players[0]!.supply.food (f17 + 2)

  -- No.19 Gypsy's Crock + No.20 Simple Fireplace + No.25 Spices
  let some s19 ← assertOk ctx "play Gypsy's Crock 19" (step (reopen s17c) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 19 }))) | return
  let some s20 ← assertOk ctx "play Simple Fireplace 20" (step (reopen s19) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 20 }))) | return
  let some s25 ← assertOk ctx "play Spices 25" (step (reopen s20) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 25 }))) | return
  let fCook0 := s25.players[0]!.supply.food
  -- Simple Fireplace veg(2) + Spices(+1) = 3, crockPending=true
  let some sCook1 ← assertOk ctx "cook 1 veg on Simple Fireplace" (step s25 (.convertToFood p0 (.cookCard 20 .vegetable) 1)) | return
  assertEq ctx "Spices gives +1 on veg cook" sCook1.players[0]!.supply.food (fCook0 + 3)
  assertTrue ctx "Crock pending after 1 item" sCook1.players[0]!.crockPendingItem
  -- Simple Fireplace sheep(1) + Crock(+1 for pair) = 2
  let some sCook2 ← assertOk ctx "cook 1 sheep on Simple Fireplace" (step sCook1 (.convertToFood p0 (.cookCard 20 .sheep) 1)) | return
  assertEq ctx "Crock gives +1 on 2nd pan item" sCook2.players[0]!.supply.food (fCook0 + 5)
  assertTrue ctx "Crock reset after pair" (!sCook2.players[0]!.crockPendingItem)

  -- No.33 Ceramics: prereq ownsOven, +2 food, free pottery in minor slot
  let f33 := sCook2.players[0]!.supply.food
  let some s33 ← assertOk ctx "play Ceramics 33" (step (reopen sCook2) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 33 }))) | return
  assertEq ctx "Ceramics immediate +2 food" s33.players[0]!.supply.food (f33 + 2)
  let c33 := s33.players[0]!.supply.clay
  let st33 := s33.players[0]!.supply.stone
  let some sPot ← assertOk ctx "build free pottery in minor slot"
    (step (reopen s33) (.placeWorker p0 .startingPlayerAndMinor (.startingPlayer none (some { id := .pottery })))) | return
  assertTrue ctx "owns pottery" (sPot.players[0]!.majors.contains .pottery)
  assertEq ctx "Ceramics pottery clay cost=0" sPot.players[0]!.supply.clay c33
  assertEq ctx "Ceramics pottery stone cost=0" sPot.players[0]!.supply.stone st33

  -- No.34 Basket: leave 2 wood on wood3 for +3 food
  let some s34 ← assertOk ctx "play Basket 34" (step (reopen sPot) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 34 }))) | return
  let w34 := s34.players[0]!.supply.wood
  let f34 := s34.players[0]!.supply.food
  let some s34p ← assertOk ctx "take wood3 with Basket" (step (reopen s34) (.placeWorker p0 .wood3)) | return
  let some s34d ← assertOk ctx "leave 2 wood on wood3" (step s34p (.resolveChoice p0 (.leaveWoodOnSpace .wood3 2))) | return
  assertEq ctx "Basket kept 1 net wood" s34d.players[0]!.supply.wood (w34 + 1)
  assertEq ctx "Basket gained 3 food" s34d.players[0]!.supply.food (f34 + 3)
  assertEq ctx "Basket left 2 wood on space" ((s34d.spaces.find? (·.id == .wood3)).get!.accumulated) 2

  -- No.36 Clay Roof + No.50 Builder's Trowel + No.37 Clay Supports
  let some s36 ← assertOk ctx "play Clay Roof 36" (step (reopen s34d) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 36 }))) | return
  let some s50 ← assertOk ctx "play Builder's Trowel 50" (step (reopen s36) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 50 }))) | return
  let some s37 ← assertOk ctx "play Clay Supports 37" (step (reopen s50) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 37 }))) | return
  let r50 := s37.players[0]!.supply.reed
  let c50 := s37.players[0]!.supply.clay
  -- Renovate wood(3 rooms) -> clay via Trowel using clayForReed=1
  let some sReno50 ← assertOk ctx "Trowel renovate wood->clay w/ Clay Roof" (step s37 (.useCardAbility p0 50 (.trowelRenovate 1))) | return
  assertEq ctx "Trowel houseType is clay" sReno50.players[0]!.farm.houseType .clay
  assertEq ctx "Clay Roof saved 1 reed" sReno50.players[0]!.supply.reed r50
  assertEq ctx "Clay Roof paid +1 clay (3+1=4)" sReno50.players[0]!.supply.clay (c50 - 4)
  -- Build clay room with Clay Supports (clay 2, wood 2, reed 1)
  let c37 := sReno50.players[0]!.supply.clay
  let w37 := sReno50.players[0]!.supply.wood
  let r37 := sReno50.players[0]!.supply.reed
  let some sRoom37 ← assertOk ctx "build clay room w/ Clay Supports"
    (step (reopen sReno50) (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [c02] [] 0 true))) | return
  assertEq ctx "Clay Supports clay=2" sRoom37.players[0]!.supply.clay (c37 - 2)
  assertEq ctx "Clay Supports wood=2" sRoom37.players[0]!.supply.wood (w37 - 2)
  assertEq ctx "Clay Supports reed=1" sRoom37.players[0]!.supply.reed (r37 - 1)

  -- No.40 Mini Pasture: free 1-cell fenced pasture, passLeft
  let w40 := sRoom37.players[0]!.supply.wood
  let fe40 := sRoom37.players[0]!.fencesInStock
  let some s40p ← assertOk ctx "play Mini Pasture 40" (step (reopen sRoom37) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 40 }))) | return
  assertTrue ctx "Mini Pasture passed left to P1" (s40p.players[1]!.handMinors.contains 40)
  let some s40 ← assertOk ctx "resolve Mini Pasture at (2,4)" (step s40p (.resolveChoice p0 (.buildMiniPasture ⟨⟨2, by decide⟩, ⟨4, by decide⟩⟩))) | return
  assertEq ctx "Mini Pasture cost 0 wood" s40.players[0]!.supply.wood w40
  assertEq ctx "Mini Pasture used 4 fences" s40.players[0]!.fencesInStock (fe40 - 4)
  assertEq ctx "Mini Pasture created 1 pasture" s40.players[0]!.farm.pastureCount 1

  -- No.41 Millstone: +2 food per bake action
  let some s41 ← assertOk ctx "play Millstone 41" (step (reopen s40) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 41 }))) | return
  let f41 := s41.players[0]!.supply.food
  let some s41b ← assertOk ctx "bake with Millstone (card 27 x1)" (step (reopen s41) (.placeWorker p0 .roundSowAndBake (.sowAndBake [] [] [] [(27, 1)]))) | return
  assertEq ctx "Millstone +2 on bake (3+2=5)" s41b.players[0]!.supply.food (f41 + 5)

  -- No.49 Writing Desk: 2nd occupation for +2 food
  let some s49 ← assertOk ctx "play Writing Desk 49" (step (reopen s41b) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 49 }))) | return
  let s49ready := { reopen s49 with
    players := s49.players.modify 0 fun p => { p with handOccupations := [159, 181], playedOccupations := [202], supply := { p.supply with wood := 10 } } }
  let f49 := s49ready.players[0]!.supply.food
  let some s49p ← assertOk ctx "1st occ triggers Writing Desk" (step s49ready (.placeWorker p0 .occupationBasic (.playOccupation 159))) | return
  let some s49d ← assertOk ctx "2nd occ via Writing Desk" (step s49p (.resolveChoice p0 (.playOccupation 181))) | return
  assertTrue ctx "Writing Desk played 2nd occ 181" (s49d.players[0]!.playedOccupations.contains 181)
  assertEq ctx "Writing Desk paid 0+2=2 food" s49d.players[0]!.supply.food (f49 - 2)

  -- No.61 Riding Plough + No.62 Turnwrest Plow
  let some s61 ← assertOk ctx "play Riding Plough 61" (step (reopen s49d) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 61 }))) | return
  let some s62 ← assertOk ctx "play Turnwrest Plow 62" (step (reopen s61) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 62 }))) | return
  let some sPlow3 ← assertOk ctx "plow 3 fields with Turnwrest Plow"
    (step (reopen s62) (.placeWorker p0 .plow1Field (.plowField c20 [c21, c22]))) | return
  assertEq ctx "Turnwrest Plow plowed 3 fields" sPlow3.players[0]!.farm.fieldCount 3
  assertEq ctx "Turnwrest Plow usesLeft=0" (sPlow3.players[0]!.getCardCounter 62 "usesLeft") 0
  let some sPlowMore ← assertOk ctx "plow 2 fields with Riding Plough"
    (step (reopen sPlow3) (.placeWorker p0 .plow1Field (.plowField c23 [⟨⟨1, by decide⟩, ⟨3, by decide⟩⟩]))) | return
  assertEq ctx "Riding Plough plowed to 5 fields" sPlowMore.players[0]!.farm.fieldCount 5
  assertEq ctx "Riding Plough usesLeft=1" (sPlowMore.players[0]!.getCardCounter 61 "usesLeft") 1

  -- No.26 Plane + No.47 Lettuce Patch + No.338 Feed Pellets in harvest
  let some s26 ← assertOk ctx "play Plane 26" (step (reopen sPlowMore) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 26 }))) | return
  let some s47 ← assertOk ctx "play Lettuce Patch 47" (step (reopen s26) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 47 }))) | return
  let some s338 ← assertOk ctx "play Feed Pellets 338" (step (reopen s47) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 338 }))) | return
  let some sSow47 ← assertOk ctx "sow Lettuce Patch 47"
    (step (reopen s338) (.placeWorker p0 .roundSowAndBake (.sowAndBake [] [] [47]))) | return
  let sHarvReady := { sSow47 with
    round := 4
    phase := .work p0
    spaces := sSow47.spaces.map (fun sp => { sp with occupants := [] })
    players := sSow47.players.map (fun p =>
      if p.id == p0 then { p with availableWorkers := 1, livestock := { boar := 1 } }
      else { p with availableWorkers := 0 }) }
  let some sHarv ← assertOk ctx "enter R4 harvest" (step sHarvReady (.placeWorker p0 .dayLaborer)) | return
  let fH0 := sHarv.players[0]!.supply.food
  let wH0 := sHarv.players[0]!.supply.wood
  let some sPlane ← assertOk ctx "Plane + Joinery (2 wood -> 4 food)" (step sHarv (.useWorkshopHarvest p0 .joinery true)) | return
  assertEq ctx "Plane extra wood -2" sPlane.players[0]!.supply.wood (wH0 - 2)
  assertEq ctx "Plane joinery +4 food" sPlane.players[0]!.supply.food (fH0 + 4)
  let some sLet ← assertOk ctx "Lettuce Patch veg->4 food" (step sPlane (.useHarvestCard p0 47)) | return
  assertEq ctx "Lettuce Patch +4 food" sLet.players[0]!.supply.food (fH0 + 8)
  let some sFP ← assertOk ctx "Feed Pellets veg->+1 boar" (step sLet (.useHarvestCard p0 338 (.feedPellets .boar))) | return
  assertEq ctx "Feed Pellets boar=2" sFP.players[0]!.livestock.boar 2
  assertErr ctx "Feed Pellets double use rejected" (step sFP (.useHarvestCard p0 338 (.feedPellets .boar)))

private def testEOccupationsBatch1 (ctx : TestCtx) : IO Unit := do
  assertTrue ctx "eOccupationCards Batch 1 loaded (>= 19)" (eOccupationCards.length ≥ 19)
  let base := GameState.init5p
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.modify 0 (fun p => { p with availableWorkers := 3 }) }
  let sBase : GameState := {
    base with
    round := 5
    spaces := #[
      { id := .occupationBasic },
      { id := .roundVegetable },
      { id := .wood3, accumulated := 3 },
      { id := .reedStoneWood, accumulated := 1 },
      { id := .fishing, accumulated := 2 },
      { id := .roundFences },
      { id := .roundSowAndBake },
      { id := .buildRoomsOrStables },
      { id := .roundRenovation1 },
      { id := .roundMajorOrMinor },
      { id := .plow1Field },
      { id := .dayLaborer }
    ]
    players := base.players
      |>.modify 0 (fun p => { p with
        handOccupations := [147, 148, 149, 150, 151, 152, 153, 154, 155, 156, 157, 158, 160, 161, 162, 163, 164, 165]
        handMinors := [21]
        majors := [.fireplace2, .clayOven]
        livestock := { sheep := 1, boar := 2, cattle := 1 }
        supply := { wood := 15, clay := 10, reed := 5, stone := 5, food := 10, grain := 5, vegetable := 1 } })
      |>.modify 1 (fun p => { p with
        playedOccupations := [149, 155]
        playedMinors := [12, 22]
        majors := [.fireplace3]
        supply := { food := 5, grain := 3 } })
  }

  -- 147 Land Agent: +1 veg on play, +1 grain on roundVegetable
  let some s147 ← assertOk ctx "play Land Agent 147" (step sBase (.placeWorker p0 .occupationBasic (.playOccupation 147))) | return
  assertEq ctx "Land Agent +1 veg on play" s147.players[0]!.supply.vegetable 2
  let g147 := s147.players[0]!.supply.grain
  let some s147v ← assertOk ctx "roundVegetable with Land Agent" (step (reopen s147) (.placeWorker p0 .roundVegetable)) | return
  assertEq ctx "Land Agent +1 grain on roundVeg" s147v.players[0]!.supply.grain (g147 + 1)

  -- 148 Academic: counts as 2 occupations for prereq
  let s148 := { reopen s147v with
    players := s147v.players.modify 0 fun p => { p with playedOccupations := [148] } }
  assertEq ctx "Academic effectiveOccupationCount=2" s148.players[0]!.effectiveOccupationCount 2

  -- 150 Baker: immediate bake on play + triggers P1's 149 Master Baker & 155 Bread Seller
  let s150ready := { reopen s147v with
    players := s147v.players.modify 0 fun p => { p with
      playedOccupations := [147, 148, 149, 152, 153, 154, 155, 156, 157, 158, 160, 161, 162, 163, 165]
      handOccupations := [150, 151, 164]
      occupationsCount := 15 } }
  let fP1_0 := s150ready.players[1]!.supply.food
  let some s150p ← assertOk ctx "play Baker 150" (step s150ready (.placeWorker p0 .occupationBasic (.playOccupation 150))) | return
  let some s150b ← assertOk ctx "Baker immediate bake 1 grain" (step s150p (.resolveChoice p0 (.bakeBread [(.major .clayOven, 1)]))) | return
  -- P1 has 149 Master Baker (prompts) + 155 Bread Seller (+1 food from P0 baking 1 grain)
  assertEq ctx "Bread Seller P1 +1 food from P0 bake" s150b.players[1]!.supply.food (fP1_0 + 1)
  let some s149d ← assertOk ctx "P1 resolves Master Baker 149" (step s150b (.resolveChoice p1 (.bakeBread [(.major .fireplace3, 1)]))) | return
  -- P1 gained fireplace3(2) + MasterBaker(1) + BreadSeller(1) = +4 more
  assertEq ctx "Master Baker P1 total food" s149d.players[1]!.supply.food (fP1_0 + 5)

  -- 152 Berry Picker + 164 Master Forester
  let f152 := s149d.players[0]!.supply.food
  let some s152 ← assertOk ctx "wood3 with Berry Picker 152" (step (reopen s149d) (.placeWorker p0 .wood3)) | return
  assertEq ctx "Berry Picker +1 food on wood3" s152.players[0]!.supply.food (f152 + 1)
  let some s164 ← assertOk ctx "play Master Forester 164" (step (reopen s152) (.placeWorker p0 .occupationBasic (.playOccupation 164))) | return
  assertTrue ctx "Master Forester space 164 added" (s164.spaces.any (fun sp => sp.id == .cardSpace 164 p0))
  let s164r := { reopen s164 with
    phase := .work p1
    spaces := s164.spaces.map (fun sp => if sp.id == .cardSpace 164 p0 then { sp with accumulated := 2 } else sp) }
  let wP1_0 := s164r.players[1]!.supply.wood
  let fP0_164 := s164r.players[0]!.supply.food
  let some s164use ← assertOk ctx "P1 uses Master Forester 164" (step s164r (.placeWorker p1 (.cardSpace 164 p0))) | return
  assertEq ctx "P1 got 2 wood from 164" s164use.players[1]!.supply.wood (wP1_0 + 2)
  assertEq ctx "P0 got 2 food fee from 164" s164use.players[0]!.supply.food (fP0_164 + 2)

  -- 153 Mendicant + 165 Yeoman Farmer
  let p153 := { s164use.players[0]! with beggingCards := 3, playedOccupations := [153, 165], farm := Farm.initial, supply := {}, livestock := {} }
  assertEq ctx "Mendicant waives 2 begging cards (3->1)" p153.scoreSummary.beggingCards 1
  assertEq ctx "Yeoman Farmer offsets all 7 negative categories" p153.scoreSummary.bonusPoints (7 : Int)

  -- 156 Brush Maker + 158 Turner + 162 Meat-seller
  let f158 := s164use.players[0]!.supply.food
  let some s158 ← assertOk ctx "Turner wood->food" (step (reopen s164use) (.convertToFood p0 .turnerWood 1)) | return
  assertEq ctx "Turner +1 food" s158.players[0]!.supply.food (f158 + 1)
  let some s162 ← assertOk ctx "Meat-seller cooks 2 boar (counts for Brush Maker)" (step s158 (.convertToFood p0 (.meatSeller .boar) 2)) | return
  assertEq ctx "Meat-seller +6 food for 2 boar" s162.players[0]!.supply.food (f158 + 7)
  assertEq ctx "Brush Maker boarCount=2" (s162.players[0]!.getCardCounter 156 "boarCount") 2
  let pBrushOnly := { s162.players[0]! with playedOccupations := [156], playedMinors := [] }
  assertEq ctx "Brush Maker 2 boar = +1 bonus" pBrushOnly.scoreSummary.bonusPoints (1 : Int)
  assertEq ctx "Head of the Family 159 minPlayers=4" ((findCardSpec 159).map (·.minPlayers)) (some 4)

  -- 157 Thatcher: -1 reed on Half-timbered House (21) and room build
  let r157 := s162.players[0]!.supply.reed
  let some s21 ← assertOk ctx "play Half-timbered House 21 with Thatcher" (step (reopen s162) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 21 }))) | return
  assertEq ctx "Thatcher made card 21 cost 0 reed" s21.players[0]!.supply.reed r157

  -- 160 Farmer: 1st fence gives boar, 2nd fence gives cattle
  let e1 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨4, by decide⟩, .horiz ⟨3, by decide⟩ ⟨4, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨4, by decide⟩, .vert ⟨2, by decide⟩ ⟨5, by decide⟩
  ]
  let s21r := { reopen s21 with
    players := s21.players.modify 0 fun p => { p with livestock := { sheep := 0, boar := 0, cattle := 1 } } }
  let some sF1 ← assertOk ctx "1st fence with Farmer 160" (step s21r (.placeWorker p0 .roundFences (.buildFences e1))) | return
  assertEq ctx "Farmer 1st fence +1 boar" sF1.players[0]!.livestock.boar 1
  let e2 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨3, by decide⟩, .horiz ⟨3, by decide⟩ ⟨3, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨3, by decide⟩
  ]
  let some sF2 ← assertOk ctx "2nd fence with Farmer 160" (step (reopen sF1) (.placeWorker p0 .roundFences (.buildFences e2))) | return
  assertEq ctx "Farmer 2nd fence +1 cattle" sF2.players[0]!.livestock.cattle 2

  -- 161 Fisherman: double fishing food, pay P1 (who has 12 and 22) 2 food
  let fP0_161 := sF2.players[0]!.supply.food
  let fP1_161 := sF2.players[1]!.supply.food
  let some s161p ← assertOk ctx "fishing triggers Fisherman 161" (step (reopen sF2) (.placeWorker p0 .fishing)) | return
  let some s161d ← assertOk ctx "Fisherman chooses double" (step s161p (.resolveChoice p0 (.fishermanDouble 2))) | return
  -- P0 got 2 + 2 - 2(to P1) = +2 net
  assertEq ctx "Fisherman net food +2" s161d.players[0]!.supply.food (fP0_161 + 2)
  assertEq ctx "Fisherman paid P1 2 food for 2 tools" s161d.players[1]!.supply.food (fP1_161 + 2)

  -- 163 Field Warden: share plow1Field occupied by P1
  let s163r := { reopen s161d with
    spaces := s161d.spaces.map (fun sp => if sp.id == .plow1Field then { sp with occupants := [p1] } else sp) }
  let some s163 ← assertOk ctx "Field Warden 163 shares plow1Field" (step s163r (.placeWorker p0 .plow1Field (.plowField c20))) | return
  assertEq ctx "Field Warden plowed field" s163.players[0]!.farm.fieldCount 1

  -- 151 Master Builder: free room when rooms >= 5 (once)
  let s151r := { reopen s163 with
    players := s163.players.modify 0 fun p => { p with
      playedOccupations := 151 :: p.playedOccupations
      farm := p.farm
        |>.setCell c01 { tile := .room, hasStable := false }
        |>.setCell c02 { tile := .room, hasStable := false }
        |>.setCell ⟨⟨1, by decide⟩, ⟨1, by decide⟩⟩ { tile := .room, hasStable := false } } }
  let some s151d ← assertOk ctx "Master Builder free 6th room" (step s151r (.useCardAbility p0 151 (.freeBuildRoom ⟨⟨1, by decide⟩, ⟨2, by decide⟩⟩))) | return
  assertEq ctx "Master Builder rooms=6" s151d.players[0]!.farm.roomCount 6
  assertErr ctx "Master Builder double use rejected" (step s151d (.useCardAbility p0 151 (.freeBuildRoom ⟨⟨0, by decide⟩, ⟨3, by decide⟩⟩)))

  -- 154 Master Brewer: harvest grain 1 -> 3 food
  let s154r := { s151d with
    phase := .harvestFeeding p0
    players := s151d.players.modify 0 fun p => { p with usedHarvestCards := [] } }
  let f154 := s154r.players[0]!.supply.food
  let some s154d ← assertOk ctx "Master Brewer grain->3 food" (step s154r (.useHarvestCard p0 154)) | return
  assertEq ctx "Master Brewer +3 food" s154d.players[0]!.supply.food (f154 + 3)
  -- 150 Baker in harvest + 149 Master Baker interrupt resumes harvestFeeding p0
  let s150hr := { s154d with
    players := s154d.players
      |>.modify 0 (fun p => { p with supply := { p.supply with grain := 2 } })
      |>.modify 1 (fun p => { p with supply := { p.supply with grain := 1 } }) }
  let some s150hp ← assertOk ctx "Baker 150 harvest bake" (step s150hr (.useHarvestCard p0 150 (.bakerBake [(.major .clayOven, 1)]))) | return
  let some s150hd ← assertOk ctx "P1 resolves 149 inside harvest" (step s150hp (.resolveChoice p1 (.bakeBread [(.major .fireplace3, 1)]))) | return
  assertEq ctx "resumes harvestFeeding p0 after Baker/MasterBaker" s150hd.phase (.harvestFeeding p0)

private def testEOccupationsBatch2 (ctx : TestCtx) : IO Unit := do
  assertTrue ctx "eOccupationCards Batch 2 loaded (>= 37)" (eOccupationCards.length ≥ 37)
  let base := GameState.init5p
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.modify 0 (fun p => { p with availableWorkers := 3 }) }
  let sBase : GameState := {
    base with
    round := 3
    spaces := #[
      { id := .occupationBasic },
      { id := .dayLaborer },
      { id := .take1Grain },
      { id := .build1RoomOrTravelingPlayers, accumulated := 3 },
      { id := .wood3, accumulated := 3 },
      { id := .reedStoneWood, accumulated := 1 },
      { id := .roundFences },
      { id := .roundMajorOrMinor },
      { id := .startingPlayerAndMinor }
    ]
    players := base.players
      |>.modify 0 (fun p => { p with
        playedOccupations := [166, 167, 168, 169, 170, 171, 175, 176, 179, 181, 182, 183]
        handOccupations := [172, 174, 177, 178, 180]
        handMinors := [16, 20]
        livestock := { sheep := 2, boar := 2, cattle := 1 }
        supply := { wood := 10, clay := 5, reed := 3, stone := 5, food := 10, grain := 2, vegetable := 0 }
        farm := Farm.initial.setCell c20 { tile := .field none, hasStable := false } })
      |>.modify 1 (fun p => { p with
        handOccupations := [173]
        playedOccupations := [182]
        livestock := { sheep := 1, boar := 1, cattle := 0 }
        supply := { food := 3, wood := 0 } })
  }

  -- 166 Undergardener: +1 veg on dayLaborer
  let some s166 ← assertOk ctx "dayLaborer w/ Undergardener 166" (step sBase (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "Undergardener +1 veg" s166.players[0]!.supply.vegetable 1

  -- 168 Greengrocer: +1 veg on take1Grain
  let some s168 ← assertOk ctx "take1Grain w/ Greengrocer 168" (step (reopen s166) (.placeWorker p0 .take1Grain)) | return
  assertEq ctx "Greengrocer +1 veg" s168.players[0]!.supply.vegetable 2

  -- 167 Conjurer + 169 Storyteller on Traveling Players
  let g167 := s168.players[0]!.supply.grain
  let v169 := s168.players[0]!.supply.vegetable
  let f169 := s168.players[0]!.supply.food
  let some s169p ← assertOk ctx "TP w/ Conjurer 167 + Storyteller 169" (step (reopen s168) (.placeWorker p0 .build1RoomOrTravelingPlayers (.build1RoomOrFood none))) | return
  assertEq ctx "Conjurer +1 grain" s169p.players[0]!.supply.grain (g167 + 1)
  let some s169d ← assertOk ctx "Storyteller leaves 1 food for veg" (step s169p (.resolveChoice p0 (.leaveFoodOnSpace .build1RoomOrTravelingPlayers))) | return
  assertEq ctx "Storyteller net food +2 (3-1)" s169d.players[0]!.supply.food (f169 + 2)
  assertEq ctx "Storyteller +1 veg" s169d.players[0]!.supply.vegetable (v169 + 1)
  assertEq ctx "Storyteller left 1 food on space" ((s169d.spaces.find? (·.id == .build1RoomOrTravelingPlayers)).get!.accumulated) 1

  -- 170 Estate Manager: +4 bonus in 5p game when tied/leading all 3 animals
  let diff170 := (s169d.players[0]!.scoreSummaryInGame s169d.players).bonusPoints - s169d.players[0]!.scoreSummary.bonusPoints
  assertEq ctx "Estate Manager 170 gives +4 in 5p" diff170 (4 : Int)

  -- 171 Dock Worker: wood 3 -> stone 1
  let w171 := s169d.players[0]!.supply.wood
  let st171 := s169d.players[0]!.supply.stone
  let some s171 ← assertOk ctx "Dock Worker wood3->stone1" (step (reopen s169d) (.useCardAbility p0 171 (.dockWorkerTrade .wood .stone))) | return
  assertEq ctx "Dock Worker -3 wood" s171.players[0]!.supply.wood (w171 - 3)
  assertEq ctx "Dock Worker +1 stone" s171.players[0]!.supply.stone (st171 + 1)

  -- 172 Chief triggers P1's 173 Chief's Daughter free play
  let fP1_173 := s171.players[1]!.supply.food
  let some s172p ← assertOk ctx "play Chief 172" (step (reopen s171) (.placeWorker p0 .occupationBasic (.playOccupation 172))) | return
  let some s173d ← assertOk ctx "P1 plays Chief's Daughter 173 free" (step s172p (.resolveChoice p1 (.playOccupation 173))) | return
  assertTrue ctx "P1 has Chief's Daughter 173" (s173d.players[1]!.hasCard 173)
  assertEq ctx "Chief's Daughter free (food unchanged)" s173d.players[1]!.supply.food fP1_173

  -- 174 Tutor + 177 Wooden Hut Builder + 178 Hut Builder (R1-4 -> R11 trigger)
  let some s174 ← assertOk ctx "play Tutor 174" (step (reopen s173d) (.placeWorker p0 .occupationBasic (.playOccupation 174))) | return
  let some s177 ← assertOk ctx "play Wooden Hut Builder 177" (step (reopen s174) (.placeWorker p0 .occupationBasic (.playOccupation 177))) | return
  let some s178 ← assertOk ctx "play Hut Builder 178 in R3" (step (reopen s177) (.placeWorker p0 .occupationBasic (.playOccupation 178))) | return
  assertEq ctx "Hut Builder triggerR11=1" (s178.players[0]!.getCardCounter 178 "triggerR11") 1
  -- Verify Tutor counts 2 occupations played after 174 (177, 178) + Wooden Hut Builder (2 wood rooms)
  let pScore174 := { s178.players[0]! with playedOccupations := [178, 177, 174] }
  assertEq ctx "Tutor(2) + WoodenHutBuilder(2) = 4" pScore174.scoreSummary.bonusPoints (4 : Int)
  -- Verify Chief (172) + Chief's Daughter (173) on 2 stone rooms
  let pStone172 := { s178.players[0]! with playedOccupations := [172, 173], farm := { Farm.initial with houseType := .stone } }
  assertEq ctx "Chief(2) + Daughter(3) = 5" pStone172.scoreSummary.bonusPoints (5 : Int)
  -- Verify R11 start-of-round prompt for 178 Hut Builder
  let sR10End := { s178 with
    round := 10
    phase := .work p0
    players := s178.players.map (fun p => { p with availableWorkers := if p.id == p0 then 1 else 0 }) }
  let some sR11p ← assertOk ctx "advance R10->R11 triggers Hut Builder 178" (step sR10End (.placeWorker p0 .dayLaborer)) | return
  let some sR11d ← assertOk ctx "resolve Hut Builder free room (0,1)" (step sR11p (.resolveChoice p0 (.buildFreeRoomCoord c01))) | return
  assertEq ctx "Hut Builder built 3rd room" sR11d.players[0]!.farm.roomCount 3
  assertEq ctx "Hut Builder returns to work p0" sR11d.phase (.work p0)

  -- 175 Hedge Keeper: -3 wood on fences
  let e1 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨4, by decide⟩, .horiz ⟨3, by decide⟩ ⟨4, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨4, by decide⟩, .vert ⟨2, by decide⟩ ⟨5, by decide⟩
  ]
  let s175r := { reopen sR11d with
    players := sR11d.players.modify 0 fun p => { p with livestock := { sheep := 1 } } }
  let w175 := s175r.players[0]!.supply.wood
  let some s175 ← assertOk ctx "fence 4 edges w/ Hedge Keeper 175" (step s175r (.placeWorker p0 .roundFences (.buildFences e1))) | return
  assertEq ctx "Hedge Keeper paid 1 wood for 4 fences" s175.players[0]!.supply.wood (w175 - 1)

  -- 176 Woodcutter: +1 wood on wood3 (wood3 was replenished +3 during R10->R11, so 3+3+1=7)
  let w176 := s175.players[0]!.supply.wood
  let some s176 ← assertOk ctx "wood3 w/ Woodcutter 176" (step (reopen s175) (.placeWorker p0 .wood3)) | return
  assertEq ctx "Woodcutter +1 bonus on wood3 (6+1=7)" s176.players[0]!.supply.wood (w176 + 7)

  -- 179 Merchant + 182 Charcoal Burner (play Simple Fireplace 20 via Merchant)
  let fP1_182 := s176.players[1]!.supply.food
  let wP1_182 := s176.players[1]!.supply.wood
  let some s179p ← assertOk ctx "play minor 16 triggers Merchant 179" (step (reopen s176) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 16 }))) | return
  let some s179c ← assertOk ctx "resolve BM 16 wood" (step s179p (.resolveChoice p0 (.chooseResource .wood))) | return
  let some s179d ← assertOk ctx "Merchant plays Simple Fireplace 20" (step s179c (.resolveChoice p0 (.playMinorChoice { cardId := 20 }))) | return
  assertTrue ctx "Merchant played Simple Fireplace 20" (s179d.players[0]!.hasCard 20)
  assertEq ctx "Charcoal Burner P1 +1 food" s179d.players[1]!.supply.food (fP1_182 + 1)
  assertEq ctx "Charcoal Burner P1 +1 wood" s179d.players[1]!.supply.wood (wP1_182 + 1)

  -- 180 Hobby Farmer: +1 veg and immediate sow prompt
  let some s180p ← assertOk ctx "play Hobby Farmer 180" (step (reopen s179d) (.placeWorker p0 .occupationBasic (.playOccupation 180))) | return
  let some s180d ← assertOk ctx "Hobby Farmer sows veg on c20" (step s180p (.resolveChoice p0 (.sowVegCoord c20))) | return
  assertEq ctx "Hobby Farmer planted veg at c20" (s180d.players[0]!.farm.getCell c20).tile (.field (some (.vegetable, 2)))

  -- 181 Cook minPlayers=4 in EOccupations
  assertEq ctx "Cook 181 minPlayers=4" ((findCardSpec 181).map (·.minPlayers)) (some 4)

  -- 183 Basketmaker: harvest reed 1 -> 3 food
  let s183r := { s180d with
    phase := .harvestFeeding p0
    players := s180d.players.modify 0 fun p => { p with usedHarvestCards := [] } }
  let f183 := s183r.players[0]!.supply.food
  let some s183d ← assertOk ctx "Basketmaker reed->3 food" (step s183r (.useHarvestCard p0 183)) | return
  assertEq ctx "Basketmaker +3 food" s183d.players[0]!.supply.food (f183 + 3)

private def testEOccupationsBatch3 (ctx : TestCtx) : IO Unit := do
  assertTrue ctx "eOccupationCards Batch 3 loaded (>= 55)" (eOccupationCards.length ≥ 55)
  let base := GameState.init5p
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.modify 0 (fun p => { p with availableWorkers := 3 }) }
  let sBase : GameState := {
    base with
    round := 5
    spaces := #[
      { id := .occupationBasic },
      { id := .clay3, accumulated := 3 },
      { id := .wood3, accumulated := 3 },
      { id := .roundRenovation1 },
      { id := .plow1Field },
      { id := .dayLaborer }
    ]
    players := base.players
      |>.modify 0 (fun p => { p with
        handOccupations := [184, 187, 190, 193, 198, 201]
        playedOccupations := [185, 186, 188, 189, 191, 192, 194, 195, 196, 197, 199, 200]
        supply := { wood := 10, clay := 12, reed := 5, stone := 5, food := 10, grain := 2, vegetable := 1 }
        livestock := { sheep := 0, boar := 0, cattle := 0 } })
      |>.modify 1 (fun p => { p with
        familyMembers := 4
        availableWorkers := 4
        farm := Farm.initial.setCell c01 { tile := .room, hasStable := false } })
      |>.modify 2 (fun p => { p with farm := Farm.initial.setCell c01 { tile := .room, hasStable := false } })
      |>.modify 3 (fun p => { p with farm := Farm.initial.setCell c01 { tile := .room, hasStable := false } })
      |>.modify 4 (fun p => { p with farm := Farm.initial.setCell c01 { tile := .room, hasStable := false } })
  }

  -- 184 Grocer: play and buy top item (reed) for 1 food; 192 Patron grants +2 food
  let f184 := sBase.players[0]!.supply.food
  let r184 := sBase.players[0]!.supply.reed
  let some s184 ← assertOk ctx "play Grocer 184 (w/ Patron 192)" (step sBase (.placeWorker p0 .occupationBasic (.playOccupation 184))) | return
  assertEq ctx "Patron +2 food on occ play" s184.players[0]!.supply.food (f184 + 2)
  let some s184b ← assertOk ctx "Grocer buy reed" (step s184 (.useCardAbility p0 184 .grocerBuy)) | return
  assertEq ctx "Grocer +1 reed" s184b.players[0]!.supply.reed (r184 + 1)

  -- 185 Clay Firer: bulk clay 3 -> stone 2
  let c185 := s184b.players[0]!.supply.clay
  let st185 := s184b.players[0]!.supply.stone
  let some s185 ← assertOk ctx "Clay Firer bulk 3->2" (step s184b (.useCardAbility p0 185 (.clayFirer true))) | return
  assertEq ctx "Clay Firer -3 clay" s185.players[0]!.supply.clay (c185 - 3)
  assertEq ctx "Clay Firer +2 stone" s185.players[0]!.supply.stone (st185 + 2)

  -- 186 Clay Seller: clay 2 -> sheep 1
  let c186 := s185.players[0]!.supply.clay
  let some s186 ← assertOk ctx "Clay Seller clay 2 -> sheep 1" (step s185 (.useCardAbility p0 186 (.claySellerAnimal .sheep))) | return
  assertEq ctx "Clay Seller -2 clay" s186.players[0]!.supply.clay (c186 - 2)
  assertEq ctx "Clay Seller +1 sheep" s186.players[0]!.livestock.sheep 1

  -- 187 Clay Deliveryman: schedules clay for R6..R14
  let some s187 ← assertOk ctx "play Clay Deliveryman 187" (step (reopen s186) (.placeWorker p0 .occupationBasic (.playOccupation 187))) | return
  assertEq ctx "Clay Deliveryman scheduled 9 rounds" s187.players[0]!.scheduledResources.length 9

  -- 188 Clay Mixer: +2 clay on clay3
  let c188 := s187.players[0]!.supply.clay
  let some s188 ← assertOk ctx "clay3 w/ Clay Mixer 188" (step (reopen s187) (.placeWorker p0 .clay3)) | return
  assertEq ctx "Clay Mixer +5 clay on clay3" s188.players[0]!.supply.clay (c188 + 5)

  -- 193 Pastor: only player with 2 rooms -> +3 wood, +2 clay, +1 reed, +1 stone
  let w193 := s188.players[0]!.supply.wood
  let some s193 ← assertOk ctx "play Pastor 193 (only 2 rooms)" (step (reopen s188) (.placeWorker p0 .occupationBasic (.playOccupation 193))) | return
  assertEq ctx "Pastor +3 wood" s193.players[0]!.supply.wood (w193 + 3)
  assertTrue ctx "Pastor marked usedOnce" (s193.players[0]!.isCardUsedOnce 193)

  -- 190 Maid + 199 Renovator + 200 Conservator: wood -> stone directly, stone cost 2-2=0, triggers Maid
  let st200 := s193.players[0]!.supply.stone
  let some s190 ← assertOk ctx "play Maid 190" (step (reopen s193) (.placeWorker p0 .occupationBasic (.playOccupation 190))) | return
  let some s200 ← assertOk ctx "renovate wood->stone w/ 199+200+190"
    (step (reopen s190) (.placeWorker p0 .roundRenovation1 (.renovateAndMajor none 0 true))) | return
  assertEq ctx "Conservator houseType is stone" s200.players[0]!.farm.houseType .stone
  assertEq ctx "Renovator saved 2 stone (cost 0)" s200.players[0]!.supply.stone st200
  assertTrue ctx "Maid scheduled food for future rounds" (s200.players[0]!.scheduledFood.contains (6, 1))

  -- 191 Mason: stone house >= 4 rooms -> free room once
  let s191r := { reopen s200 with
    players := s200.players.modify 0 fun p => { p with
      farm := p.farm
        |>.setCell c01 { tile := .room, hasStable := false }
        |>.setCell c02 { tile := .room, hasStable := false } } }
  let some s191 ← assertOk ctx "Mason free 5th room" (step s191r (.useCardAbility p0 191 (.freeBuildRoom ⟨⟨1, by decide⟩, ⟨1, by decide⟩⟩))) | return
  assertEq ctx "Mason rooms=5" s191.players[0]!.farm.roomCount 5

  -- 195 Plough Maker: plow 2 fields for 1 food
  let f195 := s191.players[0]!.supply.food
  let some s195 ← assertOk ctx "Plough Maker 195 plows 2 fields" (step (reopen s191) (.placeWorker p0 .plow1Field (.plowField c20 [c21]))) | return
  assertEq ctx "Plough Maker plowed 2 fields" s195.players[0]!.farm.fieldCount 2
  assertEq ctx "Plough Maker paid 1 food" s195.players[0]!.supply.food (f195 - 1)

  -- 196 Mushroom Collector: leave 1 wood on wood3 for +2 food
  let w196 := s195.players[0]!.supply.wood
  let f196 := s195.players[0]!.supply.food
  let some s196p ← assertOk ctx "wood3 triggers Mushroom Collector 196" (step (reopen s195) (.placeWorker p0 .wood3)) | return
  let some s196d ← assertOk ctx "leave 1 wood for Mushroom Collector" (step s196p (.resolveChoice p0 (.leaveWoodOnSpace .wood3 1))) | return
  assertEq ctx "Mushroom Collector net wood +2" s196d.players[0]!.supply.wood (w196 + 2)
  assertEq ctx "Mushroom Collector +2 food" s196d.players[0]!.supply.food (f196 + 2)

  -- 189 Lord of the Manor + 197 Braggart scoring
  let p189 := { s196d.players[0]! with
    playedOccupations := [189, 197]
    playedMinors := [11, 12, 13, 14, 15]
    majors := []
    supply := { grain := 8, vegetable := 4 }
    livestock := { sheep := 8 } }
  assertEq ctx "LordOfManor(3) + Braggart(1 for 5 imps) = 4" p189.scoreSummary.bonusPoints (4 : Int)

  -- 198 Ratcatcher (valid in R5) + 201 Cattle Whisperer (schedules R10 & R14 cattle)
  let some s198 ← assertOk ctx "play Ratcatcher 198 in R5" (step (reopen s196d) (.placeWorker p0 .occupationBasic (.playOccupation 198))) | return
  let some s201 ← assertOk ctx "play Cattle Whisperer 201 in R5" (step (reopen s198) (.placeWorker p0 .occupationBasic (.playOccupation 201))) | return
  assertEq ctx "Cattle Whisperer schedules R10 & R14" s201.players[0]!.scheduledAnimals [(10, .cattle, 1), (14, .cattle, 1)]
  -- Verify R9->R10 triggers Ratcatcher (P1 4->3 workers), Cattle Whisperer (cattle), and Plough Driver 194 prompt
  let sR9End := { s201 with
    round := 9
    phase := .harvestFeeding p4
    players := s201.players.modify 0 (fun p => { p with livestock := {}, supply := { p.supply with food := 10 } }) }
  let some sR10p ← assertOk ctx "R9->R10 triggers 194+198+201" (step sR9End (.confirmFeeding p4)) | return
  assertEq ctx "Ratcatcher reduced P1 workers 4->3" sR10p.players[1]!.availableWorkers 3
  assertEq ctx "Cattle Whisperer delivered R10 cattle" sR10p.players[0]!.livestock.cattle 1
  let some s194d ← assertOk ctx "Plough Driver 194 plows c22" (step sR10p (.resolveChoice p0 (.plowCoord c22))) | return
  assertEq ctx "Plough Driver plowed 3rd field" s194d.players[0]!.farm.fieldCount 3

  -- Ratcatcher prereq maxRound 9 enforced in R10
  let sR10Bad := { reopen s194d with
    round := 10
    players := s194d.players.modify 0 fun p => { p with playedOccupations := [], handOccupations := [198] } }
  assertErr ctx "Ratcatcher 198 rejected in R10" (step sR10Bad (.placeWorker p0 .occupationBasic (.playOccupation 198)))

private def testEOccupationsBatch4 (ctx : TestCtx) : IO Unit := do
  assertEq ctx "eOccupationCards total count" eOccupationCards.length 73
  let base := GameState.init5p
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.modify 0 (fun p => { p with availableWorkers := 3 }) }
  let sBase : GameState := {
    base with
    round := 5
    spaces := #[
      { id := .occupationBasic },
      { id := .roundStone1, accumulated := 1 },
      { id := .reedStoneWood, accumulated := 1 },
      { id := .roundBoar, accumulated := 1 },
      { id := .roundFences },
      { id := .buildRoomsOrStables },
      { id := .build1RoomOrTravelingPlayers, accumulated := 2 },
      { id := .roundMajorOrMinor },
      { id := .roundRenovation1 },
      { id := .dayLaborer }
    ]
    players := base.players
      |>.modify 0 (fun p => { p with
        handOccupations := [204, 205, 215, 217, 341]
        playedOccupations := [202, 203, 206, 207, 208, 209, 210, 211, 212, 213, 214, 216, 218]
        majors := [.joinery, .pottery]
        supply := { wood := 15, clay := 10, reed := 5, stone := 10, food := 15, grain := 2, vegetable := 1 }
        livestock := { sheep := 0, boar := 0, cattle := 0 } })
      |>.modify 1 (fun p => { p with
        playedOccupations := [202]
        majors := [] })
  }

  -- 202 Seasonal Worker moved to EOccupations
  assertEq ctx "Seasonal Worker 202 minPlayers=1" ((findCardSpec 202).map (·.minPlayers)) (some 1)

  -- 204 Master Shepherd + 205 Reed Collector
  let some s204 ← assertOk ctx "play Master Shepherd 204 in R5" (step sBase (.placeWorker p0 .occupationBasic (.playOccupation 204))) | return
  assertEq ctx "Master Shepherd schedules R6,7,8 sheep" s204.players[0]!.scheduledAnimals [(6, .sheep, 1), (7, .sheep, 1), (8, .sheep, 1)]
  let some s205 ← assertOk ctx "play Reed Collector 205 in R5" (step (reopen s204) (.placeWorker p0 .occupationBasic (.playOccupation 205))) | return
  assertEq ctx "Reed Collector schedules R6..9 reed" s205.players[0]!.scheduledResources.length 4

  -- 217 Reeve: rem = 14 - 5 = 9 -> +4 wood + endgame +3 for most occupations
  let w217 := s205.players[0]!.supply.wood
  let some s217 ← assertOk ctx "play Reeve 217 in R5 (rem=9)" (step (reopen s205) (.placeWorker p0 .occupationBasic (.playOccupation 217))) | return
  assertEq ctx "Reeve rem=9 gives +4 wood" s217.players[0]!.supply.wood (w217 + 4)
  let reeveDiff := (s217.players[0]!.scoreSummaryInGame s217.players).bonusPoints - s217.players[0]!.scoreSummary.bonusPoints
  assertEq ctx "Reeve +3 bonus for most occupations" reeveDiff (3 : Int)

  -- 341 Guildmaster: already has joinery & pottery -> +2 wood, +2 clay; building basketmakersWorkshop -> +3 reed
  let w341 := s217.players[0]!.supply.wood
  let c341 := s217.players[0]!.supply.clay
  let some s341 ← assertOk ctx "play Guildmaster 341" (step (reopen s217) (.placeWorker p0 .occupationBasic (.playOccupation 341))) | return
  assertEq ctx "Guildmaster retro +2 wood" s341.players[0]!.supply.wood (w341 + 2)
  assertEq ctx "Guildmaster retro +4 clay (pottery+Potter 214)" s341.players[0]!.supply.clay (c341 + 4)
  let r341 := s341.players[0]!.supply.reed
  let st341 := s341.players[0]!.supply.stone
  let some sBW ← assertOk ctx "build basketmakersWorkshop w/ 211+341" (step (reopen s341) (.placeWorker p0 .roundMajorOrMinor (.buyMajor { id := .basketmakersWorkshop }))) | return
  -- cost reed 2, stone 2-1(211)=1; Guildmaster gives +3 reed -> net reed +1
  assertEq ctx "Stonecutter 211 discounted major stone" sBW.players[0]!.supply.stone (st341 - 1)
  assertEq ctx "Guildmaster +3 reed on basketmakersWorkshop" sBW.players[0]!.supply.reed (r341 + 1)

  -- 207 Stablehand + 213 Stockman (fence triggers free stable 1, then build 2 more -> cattle+boar)
  let e1 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨4, by decide⟩, .horiz ⟨3, by decide⟩ ⟨4, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨4, by decide⟩, .vert ⟨2, by decide⟩ ⟨5, by decide⟩
  ]
  let some s207p ← assertOk ctx "fence triggers Stablehand 207" (step (reopen sBW) (.placeWorker p0 .roundFences (.buildFences e1))) | return
  let some s207d ← assertOk ctx "Stablehand places free stable 1" (step s207p (.resolveChoice p0 (.buildFreeStableCoord c24))) | return
  assertEq ctx "Stablehand placed 1 stable" s207d.players[0]!.stablesInStock 3
  let some s213 ← assertOk ctx "build stables 2 & 3 w/ Stockman 213"
    (step (reopen s207d) (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [] [c20, c21]))) | return
  -- With Animal Keeper (216) + fenced stable (cap 4) + 2 unfenced stables (1 SM=3 + 1=1) + 1 pet = 9 slots
  assertEq ctx "Stockman 2nd stable +1 cattle" s213.players[0]!.livestock.cattle 1
  assertEq ctx "Stockman 3rd stable +1 boar" s213.players[0]!.livestock.boar 1

  -- 208 Stablemaster + 216 Animal Keeper capacity checks
  let smMods : CapacityModifiers := { stablemasterActive := true }
  let farmUnf := Farm.initial.setCell c20 { tile := .empty, hasStable := true }
  assertTrue ctx "Stablemaster 208 holds 3 boar in 1 unfenced stable (+1 pet = 4)" (canAccommodateWithMods smMods farmUnf { boar := 4 })
  assertTrue ctx "Stablemaster 208 rejects 5 boar" (!canAccommodateWithMods smMods farmUnf { boar := 5 })
  let akMods : CapacityModifiers := { animalKeeperActive := true }
  let farm1p := syncPastureTiles { Farm.initial with fences := e1.toArray } [[c24]]
  assertTrue ctx "Animal Keeper 216 mixes sheep+boar+cattle in 1 pasture (+1 pet)" (canAccommodateWithMods akMods farm1p { sheep := 1, boar := 1, cattle := 1 })

  -- 209 Quarryman: stone 1 -> food 2
  let f209 := s213.players[0]!.supply.food
  let st209 := s213.players[0]!.supply.stone
  let some s209 ← assertOk ctx "Quarryman 209 stone->2 food" (step (reopen s213) (.convertToFood p0 .quarrymanStone 1)) | return
  assertEq ctx "Quarryman -1 stone" s209.players[0]!.supply.stone (st209 - 1)
  assertEq ctx "Quarryman +2 food" s209.players[0]!.supply.food (f209 + 2)

  -- 210 Stone Carrier: auto +1 on roundStone1, optional food->stone on reedStoneWood
  let st210 := s209.players[0]!.supply.stone
  let some s210a ← assertOk ctx "roundStone1 w/ Stone Carrier 210" (step (reopen s209) (.placeWorker p0 .roundStone1)) | return
  assertEq ctx "Stone Carrier auto +1 stone (1+1=2)" s210a.players[0]!.supply.stone (st210 + 2)
  let st210b := s210a.players[0]!.supply.stone
  let some s210p ← assertOk ctx "reedStoneWood prompts Stone Carrier 210" (step (reopen s210a) (.placeWorker p0 .reedStoneWood)) | return
  let some s210d ← assertOk ctx "Stone Carrier confirms extra stone" (step s210p (.resolveChoice p0 .confirm)) | return
  assertEq ctx "Stone Carrier +2 stone on reedStoneWood" s210d.players[0]!.supply.stone (st210b + 2)

  -- 212 Dancer: TP with 2 food -> gains 4 food
  let f212 := s210d.players[0]!.supply.food
  let some s212 ← assertOk ctx "TP w/ Dancer 212 (2->4 food)" (step (reopen s210d) (.placeWorker p0 .build1RoomOrTravelingPlayers (.build1RoomOrFood none))) | return
  assertEq ctx "Dancer gained 4 food" s212.players[0]!.supply.food (f212 + 4)

  -- 206 Swineherd: +1 boar on roundBoar
  let b206 := s212.players[0]!.livestock.boar
  let some s206 ← assertOk ctx "roundBoar w/ Swineherd 206" (step (reopen s212) (.placeWorker p0 .roundBoar)) | return
  assertEq ctx "Swineherd +2 boar total" s206.players[0]!.livestock.boar (b206 + 2)

  -- 218 Carpenter: wood room costs 3 wood instead of 5
  let w218 := s206.players[0]!.supply.wood
  let some s218 ← assertOk ctx "build wood room w/ Carpenter 218" (step (reopen s206) (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [c01] []))) | return
  assertEq ctx "Carpenter wood room cost=3" s218.players[0]!.supply.wood (w218 - 3)

  -- 215 Tenant Farmer: play borrows sheep+boar+cattle
  let s215r := { reopen s218 with
    players := s218.players.modify 0 fun p => { p with livestock := {} } }
  let some s215 ← assertOk ctx "play Tenant Farmer 215" (step s215r (.placeWorker p0 .occupationBasic (.playOccupation 215))) | return
  assertEq ctx "Tenant Farmer borrowed 1 of each" s215.players[0]!.livestock { sheep := 1, boar := 1, cattle := 1 }
  let pTF0 := { s215.players[0]! with playedOccupations := [215], majors := [], livestock := {}, supply := {} }
  assertEq ctx "Tenant Farmer 0 animals -> -3 penalty" pTF0.scoreSummary.bonusPoints (-3 : Int)

  -- 203 Shepherd (4 sheep -> breed +2) + 214 Potter (harvest clay 1 -> food 2)
  let s203r := { s215 with
    round := 4
    phase := .harvestFeeding p4
    players := s215.players
      |>.modify 0 (fun p => { p with
        livestock := { sheep := 4 }
        usedHarvestCards := []
        supply := { p.supply with clay := 2, food := 10 } })
      |>.modify 4 (fun p => { p with supply := { p.supply with food := 10 } }) }
  let f214 := s203r.players[0]!.supply.food
  let some s214 ← assertOk ctx "Potter 214 harvest clay->2 food" (step { s203r with phase := .harvestFeeding p0 } (.useHarvestCard p0 214)) | return
  assertEq ctx "Potter +2 food" s214.players[0]!.supply.food (f214 + 2)
  let some s203d ← assertOk ctx "confirm feeding triggers Shepherd 203" (step { s214 with phase := .harvestFeeding p4 } (.confirmFeeding p4)) | return
  assertEq ctx "Shepherd bred +2 sheep (4->6)" s203d.players[0]!.livestock.sheep 6

private def testIMinorsBatch1 (ctx : TestCtx) : IO Unit := do
  let c11 : Coord := ⟨⟨1, by decide⟩, ⟨1, by decide⟩⟩
  let c12 : Coord := ⟨⟨1, by decide⟩, ⟨2, by decide⟩⟩
  let c13 : Coord := ⟨⟨1, by decide⟩, ⟨3, by decide⟩⟩
  let c14 : Coord := ⟨⟨1, by decide⟩, ⟨4, by decide⟩⟩
  let base := GameState.init5p
  let s0 : GameState := {
    base with
    round := 5
    spaces := base.spaces
      |>.push { id := .roundMajorOrMinor }
      |>.push { id := .roundSowAndBake }
      |>.push { id := .roundPlowAndSow }
      |>.push { id := .roundFences }
      |>.push { id := .roundStone1, accumulated := 1 }
    players := base.players
      |>.modify 0 (fun p => { p with
        availableWorkers := 2
        majors := [.clayOven, .well]
        playedOccupations := [157, 159, 160]
        playedMinors := [63, 67, 68, 74, 77, 78, 79, 82]
        cardStates := [
          { cardId := 63, counters := [("usesLeft", 2)] },
          { cardId := 68, counters := [("usesLeft", 1)] },
          { cardId := 78, virtualFields := [
            { seed := .wood, yieldAmount := 3, remaining := 0 },
            { seed := .wood, yieldAmount := 3, remaining := 0 }
          ] }
        ]
        handMinors := [65, 66, 69, 71, 72, 73, 75, 76, 81, 83]
        supply := { wood := 20, clay := 10, reed := 10, stone := 10, food := 15, grain := 5, vegetable := 4 } })
      |>.modify 1 (fun p => { p with
        availableWorkers := 2
        playedMinors := [70, 80]
        supply := { wood := 5, clay := 5, reed := 2, stone := 2, food := 10, grain := 2, vegetable := 1 } })
  }
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.map (fun p => { p with availableWorkers := 2 }) }

  -- 63 Moldboard Plow: works on plow1Field (not plowAndSow), 67 Threshing Board prompts bake
  let sNoHarrow := { s0 with
    players := s0.players.modify 0 fun p => p.setCardCounter 68 "usesLeft" 0 }
  assertErr ctx "Moldboard Plow 63 rejects roundPlowAndSow"
    (step sNoHarrow (.placeWorker p0 .roundPlowAndSow (.plowAndSow (some c20) [] [] [c21])))
  let some s63p ← assertOk ctx "Moldboard Plow 63 plows 2 on plow1Field"
    (step s0 (.placeWorker p0 .plow1Field (.plowField c20 [c21]))) | return
  -- 67 Threshing Board bake prompt first, then 70 Punner prompt for P1
  let some s67d ← assertOk ctx "Threshing Board 67 bakes 1 grain"
    (step s63p (.resolveChoice p0 (.bakeBread [(.major .clayOven, 1)]))) | return
  assertEq ctx "Threshing Board 67 +5 food" s67d.players[0]!.supply.food 20
  let some s70d ← assertOk ctx "Punner 70 lets P1 plow 1 field"
    (step s67d (.resolveChoice p1 (.plowCoord c20))) | return
  assertEq ctx "Punner 70 P1 fieldCount=1" s70d.players[1]!.farm.fieldCount 1
  assertEq ctx "Moldboard Plow 63 decremented" (s70d.players[0]!.getCardCounter 63 "usesLeft") 1

  -- 68 Harrow: P1 pays 2 food to P0 to plow 2 on roundPlowAndSow
  let fP0H := s70d.players[0]!.supply.food
  let fP1H := s70d.players[1]!.supply.food
  let some s68p ← assertOk ctx "P1 uses P0 Harrow 68 on plowAndSow"
    (step { (reopen s70d) with phase := .work p1 } (.placeWorker p1 .roundPlowAndSow (.plowAndSow (some c21) [] [] [c22]))) | return
  let s68d := s68p
  assertEq ctx "Harrow 68 P1 fieldCount=3" s68d.players[1]!.farm.fieldCount 3
  assertEq ctx "Harrow 68 P1 paid 2 food" s68d.players[1]!.supply.food (fP1H - 2)
  assertEq ctx "Harrow 68 P0 gained 2 food" s68d.players[0]!.supply.food (fP0H + 2)
  assertErr ctx "Harrow 68 other player once only"
    (step { (reopen s68d) with phase := .work p1 } (.placeWorker p1 .plow1Field (.plowField c23 [c24])))

  -- 64 Alms: no occupations, passLeft, gains round-1 food (4)
  let s64Ready := { (reopen s68d) with
    players := s68d.players.modify 2 (fun p => { p with handMinors := [64], supply := { food := 3 } })
    phase := .work p2 }
  let some s64 ← assertOk ctx "play Alms 64 in R5"
    (step s64Ready (.placeWorker p2 .roundMajorOrMinor (.playMinor { cardId := 64 }))) | return
  assertEq ctx "Alms 64 gained 4 food" s64.players[2]!.supply.food 7
  assertTrue ctx "Alms 64 passed left to P3" (s64.players[3]!.handMinors.contains 64)

  -- 65 Baker's Kitchen: return clayOven + 2 stone, immediate bake (2 grain -> 10 food)
  let st65 := s64.players[0]!.supply.stone
  let f65 := s64.players[0]!.supply.food
  let some s65p ← assertOk ctx "play Baker's Kitchen 65"
    (step (reopen s64) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 65 }))) | return
  assertEq ctx "Baker's Kitchen cost 2 stone" s65p.players[0]!.supply.stone (st65 - 2)
  assertTrue ctx "clayOven returned" (s65p.availableMajors.contains .clayOven)
  let some s65d ← assertOk ctx "Baker's Kitchen immediate bake 2 grain"
    (step s65p (.resolveChoice p0 (.bakeBread [(.card 65, 2)]))) | return
  assertEq ctx "Baker's Kitchen 2->10 food" s65d.players[0]!.supply.food (f65 + 10)

  -- 66 Village Well: return well, schedules next 3 rounds (R6, R7, R8)
  let some s66 ← assertOk ctx "play Village Well 66 in R5"
    (step (reopen s65d) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 66 }))) | return
  assertTrue ctx "Village Well returned .well" (s66.availableMajors.contains .well)
  assertEq ctx "Village Well schedules R6,7,8" s66.players[0]!.scheduledFood [(6, 1), (7, 1), (8, 1)]

  -- 69 Strawberry Patch (needs 2 veg fields) & 72 Goose Pond (needs 3 occs)
  let s69Ready := { (reopen s66) with
    players := s66.players.modify 0 fun p => { p with
      farm := p.farm
        |>.setCell c20 { tile := .field (some (.vegetable, 2)) }
        |>.setCell c21 { tile := .field (some (.vegetable, 2)) } } }
  let some s69 ← assertOk ctx "play Strawberry Patch 69"
    (step s69Ready (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 69 }))) | return
  assertEq ctx "Strawberry Patch +3 scheduled" s69.players[0]!.scheduledFood.length 6
  let some s72 ← assertOk ctx "play Goose Pond 72"
    (step (reopen s69) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 72 }))) | return
  assertEq ctx "Goose Pond +4 scheduled" s72.players[0]!.scheduledFood.length 10

  -- 71 Holiday House + Thatcher (157): reed cost 2 -> 1! Also blocks R14 workers
  let r71 := s72.players[0]!.supply.reed
  let w71 := s72.players[0]!.supply.wood
  let some s71 ← assertOk ctx "play Holiday House 71 w/ Thatcher 157"
    (step (reopen s72) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 71 }))) | return
  assertEq ctx "Thatcher 157 discounted Holiday House reed 2->1" s71.players[0]!.supply.reed (r71 - 1)
  assertEq ctx "Holiday House paid 3 wood" s71.players[0]!.supply.wood (w71 - 3)
  let s71R13 := { s71 with
    round := 13
    phase := .work p0
    players := s71.players.map fun p => { p with availableWorkers := if p.id == p0 then 1 else 0, supply := { p.supply with food := 20 } } }
  let some s71H ← assertOk ctx "place last worker R13" (step s71R13 (.placeWorker p0 .dayLaborer)) | return
  let some s71F0 ← assertOk ctx "confirm P0" (step s71H (.confirmFeeding p0)) | return
  let some s71F1 ← assertOk ctx "confirm P1" (step s71F0 (.confirmFeeding p1)) | return
  let some s71F2 ← assertOk ctx "confirm P2" (step s71F1 (.confirmFeeding p2)) | return
  let some s71F3 ← assertOk ctx "confirm P3" (step s71F2 (.confirmFeeding p3)) | return
  let some s71R14 ← assertOk ctx "confirm P4 -> R14" (step s71F3 (.confirmFeeding p4)) | return
  assertEq ctx "Holiday House 71 sets R14 workers=0" s71R14.players[0]!.availableWorkers 0
  assertEq ctx "R14 skips P0 to P1" s71R14.phase (.work p1)

  -- 73 Guest: passLeft, schedules +1 worker for next round
  let some s73 ← assertOk ctx "play Guest 73 in R5"
    (step (reopen s72) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 73 }))) | return
  assertTrue ctx "Guest 73 passed left to P1" (s73.players[1]!.handMinors.contains 73)
  assertEq ctx "Guest 73 scheduled for R6" s73.players[0]!.scheduledGuests [6]

  -- 74 Grain Cart: +2 grain on take1Grain
  let g74 := s73.players[0]!.supply.grain
  let some s74 ← assertOk ctx "take1Grain w/ Grain Cart 74" (step (reopen s73) (.placeWorker p0 .take1Grain)) | return
  assertEq ctx "Grain Cart 74 +3 grain total" s74.players[0]!.supply.grain (g74 + 3)

  -- 75 Hand Mill: harvest 2 grain -> 4 food
  let s75r := { s74 with
    phase := .harvestFeeding p0
    players := s74.players.modify 0 fun p => { p with playedMinors := 75 :: p.playedMinors, usedHarvestCards := [] } }
  let f75 := s75r.players[0]!.supply.food
  let g75 := s75r.players[0]!.supply.grain
  let some s75 ← assertOk ctx "Hand Mill 75 harvest 2 grain" (step s75r (.useHarvestCard p0 75 (.handMill 2))) | return
  assertEq ctx "Hand Mill -2 grain" s75.players[0]!.supply.grain (g75 - 2)
  assertEq ctx "Hand Mill +4 food" s75.players[0]!.supply.food (f75 + 4)

  -- 76 Rake: 5 fields ok without plow, needs 6 with plow
  let mkFieldFarm (n : Nat) : Farm :=
    let coords := [c20, c21, c22, c23, c24, c11].take n
    coords.foldl (fun f c => f.setCell c { tile := .field none }) Farm.initial
  let pRake5 : PlayerState := { id := p0, playedMinors := [76], farm := mkFieldFarm 5 }
  assertEq ctx "Rake 76 +2 pts with 5 fields (no plow)" pRake5.scoreSummary.bonusPoints (2 : Int)
  let pRake5Plow : PlayerState := { id := p0, playedMinors := [76, 63], farm := mkFieldFarm 5 }
  assertEq ctx "Rake 76 0 pts with 5 fields (has plow)" pRake5Plow.scoreSummary.bonusPoints (0 : Int)
  let pRake6Plow : PlayerState := { id := p0, playedMinors := [76, 63], farm := mkFieldFarm 6 }
  assertEq ctx "Rake 76 +2 pts with 6 fields (has plow)" pRake6Plow.scoreSummary.bonusPoints (2 : Int)

  -- 77 Shepherd's Crook: enclosing 4-cell pasture gives +2 sheep
  let bigEdges : List FenceEdge := [
    .horiz ⟨1, by decide⟩ ⟨3, by decide⟩, .horiz ⟨1, by decide⟩ ⟨4, by decide⟩,
    .horiz ⟨3, by decide⟩ ⟨3, by decide⟩, .horiz ⟨3, by decide⟩ ⟨4, by decide⟩,
    .vert ⟨1, by decide⟩ ⟨3, by decide⟩, .vert ⟨2, by decide⟩ ⟨3, by decide⟩,
    .vert ⟨1, by decide⟩ ⟨5, by decide⟩, .vert ⟨2, by decide⟩ ⟨5, by decide⟩
  ]
  let some s77 ← assertOk ctx "Shepherd's Crook 77 4-cell pasture"
    (step (reopen s74) (.placeWorker p0 .roundFences (.buildFences bigEdges))) | return
  assertEq ctx "Shepherd's Crook 77 +2 sheep" s77.players[0]!.livestock.sheep 2

  -- 78 Copse: sow wood (3 remaining), not counted as farm field, harvests 1 wood
  let w78 := s77.players[0]!.supply.wood
  let f78Before := s77.players[0]!.farm.fieldCount
  let some s78 ← assertOk ctx "sow Copse 78" (step (reopen s77) (.placeWorker p0 .roundSowAndBake (.sowAndBake [] [] [78]))) | return
  assertEq ctx "Copse -1 wood to sow" s78.players[0]!.supply.wood (w78 - 1)
  assertEq ctx "Copse not counted as field" s78.players[0]!.farm.fieldCount f78Before
  assertEq ctx "Copse remaining=3" (s78.players[0]!.cardStates.find? (·.cardId == 78)).get!.virtualFields.head!.remaining 3

  -- 79 Wood Cart (+2 wood on wood3) & 80 Spinney (P1 takes 1 wood from P0 on wood3 only)
  let s79r := { (reopen s78) with
    spaces := (reopen s78).spaces.map (fun sp => if sp.id == .wood3 then { sp with accumulated := 3 } else if sp.id == .wood4 then { sp with accumulated := 4 } else sp) }
  let w79p0 := s79r.players[0]!.supply.wood
  let w79p1 := s79r.players[1]!.supply.wood
  let some s79 ← assertOk ctx "P0 takes wood3 w/ Wood Cart 79 & P1 Spinney 80" (step s79r (.placeWorker p0 .wood3)) | return
  assertEq ctx "Wood Cart +2 & Spinney -1 (3-1+2=4)" s79.players[0]!.supply.wood (w79p0 + 4)
  assertEq ctx "Spinney P1 got +1 wood" s79.players[1]!.supply.wood (w79p1 + 1)
  let w80p0 := s79.players[0]!.supply.wood
  let w80p1 := s79.players[1]!.supply.wood
  let some s80 ← assertOk ctx "P0 takes wood4 (no Spinney)" (step (reopen s79) (.placeWorker p0 .wood4)) | return
  assertEq ctx "Wood Cart on wood4 (4+2=6)" s80.players[0]!.supply.wood (w80p0 + 6)
  assertEq ctx "Spinney does not trigger on wood4" s80.players[1]!.supply.wood w80p1

  -- 81 Wooden Hut Extension: passLeft + free room prompt
  let some s81p ← assertOk ctx "play Wooden Hut Extension 81"
    (step (reopen s80) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 81 }))) | return
  assertTrue ctx "Wooden Hut Ext 81 passed left to P1" (s81p.players[1]!.handMinors.contains 81)
  let some s81d ← assertOk ctx "build free room 81" (step s81p (.resolveChoice p0 (.buildFreeRoomCoord c01))) | return
  assertEq ctx "Wooden Hut Ext 81 roomCount=3" s81d.players[0]!.farm.roomCount 3

  -- 82 Wooden Crane: auto +1 stone, optional food->+1 stone on roundStone1
  let st82 := s81d.players[0]!.supply.stone
  let f82 := s81d.players[0]!.supply.food
  let some s82p ← assertOk ctx "roundStone1 w/ Wooden Crane 82" (step (reopen s81d) (.placeWorker p0 .roundStone1)) | return
  let some s82d ← assertOk ctx "Wooden Crane 82 confirm food->stone" (step s82p (.resolveChoice p0 .confirm)) | return
  assertEq ctx "Wooden Crane 1+1+1=3 stone" s82d.players[0]!.supply.stone (st82 + 3)
  assertEq ctx "Wooden Crane -1 food" s82d.players[0]!.supply.food (f82 - 1)

  -- 83 Wooden Path: most valuable road gets +2 bonus pts
  let pRoad1 : PlayerState := { id := p0, playedMinors := [83] }
  let pRoad2 : PlayerState := { id := p1, playedMinors := [89] }
  assertEq ctx "Wooden Path 83 alone +2 pts" (pRoad1.scoreSummaryInGame #[pRoad1]).bonusPoints (2 : Int)
  assertEq ctx "Wooden Path 83 loses to Clay Path 89" (pRoad1.scoreSummaryInGame #[pRoad1, pRoad2]).bonusPoints (0 : Int)
  assertEq ctx "Clay Path 89 beats Wooden Path 83" (pRoad2.scoreSummaryInGame #[pRoad1, pRoad2]).bonusPoints (2 : Int)
  -- silence unused locals warning
  let _ := (c12, c13, c14)

private def testIMinorsBatch2 (ctx : TestCtx) : IO Unit := do
  let c11 : Coord := ⟨⟨1, by decide⟩, ⟨1, by decide⟩⟩
  let base := GameState.init5p
  let s0 : GameState := {
    base with
    round := 5
    spaces := base.spaces
      |>.push { id := .roundMajorOrMinor }
      |>.push { id := .roundSowAndBake }
      |>.push { id := .roundSheep, accumulated := 1 }
    players := base.players
      |>.modify 0 (fun p => { p with
        availableWorkers := 2
        majors := [.cookingHearth4, .fireplace2]
        playedOccupations := [157, 159, 160]
        playedMinors := [90, 91, 95, 97, 99, 102]
        handMinors := [84, 85, 86, 87, 88, 92, 93, 96, 98, 100, 101, 103, 104]
        supply := { wood := 20, clay := 20, reed := 10, stone := 20, food := 20, grain := 10, vegetable := 5 } })
      |>.modify 1 (fun p => { p with
        availableWorkers := 2
        playedOccupations := [161]
        majors := [.fireplace2]
        livestock := { sheep := 3 }
        supply := { wood := 5, clay := 5, reed := 5, stone := 5, food := 10, grain := 3, vegetable := 1 } })
  }
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.map (fun p => { p with availableWorkers := 2 }) }

  -- 84 Chicken Coop + Thatcher (157) + Ladder (91): reed 1 -> 0, schedules 8 rounds
  let r84 := s0.players[0]!.supply.reed
  let some s84 ← assertOk ctx "play Chicken Coop 84 w/ Thatcher 157 & Ladder 91"
    (step s0 (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 84 }))) | return
  assertEq ctx "Chicken Coop 84 reed discounted to 0" s84.players[0]!.supply.reed r84
  assertEq ctx "Chicken Coop 84 schedules 8 rounds (R6..13)" s84.players[0]!.scheduledFood.length 8

  -- 85 Cooking Corner: return cookingHearth4, bake 1->3, cook veg 1->4
  let some s85 ← assertOk ctx "play Cooking Corner 85"
    (step (reopen s84) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 85 }))) | return
  assertTrue ctx "cookingHearth4 returned" (s85.availableMajors.contains .cookingHearth4)
  let f85 := s85.players[0]!.supply.food
  let some s85c ← assertOk ctx "Cooking Corner 85 cooks 1 veg -> 4 food"
    (step s85 (.convertToFood p0 (.cookCard 85 .vegetable) 1)) | return
  assertEq ctx "Cooking Corner +4 food" s85c.players[0]!.supply.food (f85 + 4)

  -- 86 Corn Storehouse + Thatcher (157) + Ladder (91): reed 2 -> 0; harvest sow puts 2 (+2 Planter Box 90 = 4)
  let r86 := s85c.players[0]!.supply.reed
  let some s86 ← assertOk ctx "play Corn Storehouse 86 w/ 157+91"
    (step (reopen s85c) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 86 }))) | return
  assertEq ctx "Corn Storehouse 86 reed discounted 2->0" s86.players[0]!.supply.reed r86

  -- 103 Water Mill + Thatcher (157) + Ladder (91): reed 1 -> 0
  let r103 := s86.players[0]!.supply.reed
  let some s103 ← assertOk ctx "play Water Mill 103 w/ 157+91"
    (step (reopen s86) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 103 }))) | return
  assertEq ctx "Water Mill 103 reed discounted 1->0" s103.players[0]!.supply.reed r103

  -- 87 Flagon + buying .well: P0 gets +4 food, P1 gets +1 food
  let some s87 ← assertOk ctx "play Flagon 87"
    (step (reopen s103) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 87 }))) | return
  let f87p0 := s87.players[0]!.supply.food
  let f87p1 := s87.players[1]!.supply.food
  let some sWell ← assertOk ctx "P1 builds well triggering Flagon 87"
    (step { (reopen s87) with phase := .work p1 } (.placeWorker p1 .roundMajorOrMinor (.buyMajor { id := .well }))) | return
  assertEq ctx "Flagon 87 owner P0 +4 food" sWell.players[0]!.supply.food (f87p0 + 4)
  assertEq ctx "Flagon 87 other P1 +1 food" sWell.players[1]!.supply.food (f87p1 + 1)

  -- 88 Lasso: activate, place 1st on dayLaborer, blocked from non-animal 2nd, allowed on roundSheep
  let some s88p ← assertOk ctx "play Lasso 88"
    (step (reopen sWell) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 88 }))) | return
  let some s88a ← assertOk ctx "activate Lasso 88"
    (step (reopen s88p) (.useCardAbility p0 88 .activateLasso)) | return
  let some s88b ← assertOk ctx "Lasso 1st placement on dayLaborer"
    (step s88a (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "Lasso keeps turn on P0" s88b.phase (.work p0)
  assertErr ctx "Lasso forces 2nd placement on animal space"
    (step s88b (.placeWorker p0 .clay1))
  let some s88c ← assertOk ctx "Lasso 2nd placement on roundSheep"
    (step s88b (.placeWorker p0 .roundSheep)) | return
  assertEq ctx "Lasso clears after 2nd placement" s88c.players[0]!.lassoState 0

  -- 90 Planter Box: sowing adjacent to room adds +2 grain
  let s90base := reopen s88c
  let s90r := { s90base with
    players := s90base.players.modify 0 fun p => { p with
      farm := p.farm.setCell c01 { tile := .field none } |>.setCell c20 { tile := .field none } } }
  let some s90 ← assertOk ctx "sow w/ Planter Box 90"
    (step s90r (.placeWorker p0 .roundSowAndBake (.sowAndBake [(c01, .grain)] []))) | return
  assertEq ctx "Planter Box 90 gives 3+2=5 grain on adj field" (s90.players[0]!.farm.getCell c01).tile (.field (some (.grain, 5)))

  -- 95 Fish Trap (+1 food on fishing & reed1) + cross-ref Fisherman (161) pays 1 food to P0
  let s95r := { (reopen s90) with
    spaces := (reopen s90).spaces.map fun sp =>
      if sp.id == .fishing then { sp with accumulated := 2 }
      else if sp.id == .reed1 then { sp with accumulated := 1 }
      else sp }
  let f95 := s95r.players[0]!.supply.food
  let some s95a ← assertOk ctx "reed1 w/ Fish Trap 95" (step s95r (.placeWorker p0 .reed1)) | return
  assertEq ctx "Fish Trap 95 +1 food on reed1" s95a.players[0]!.supply.food (f95 + 1)
  let f95b := s95a.players[0]!.supply.food
  let some s95p ← assertOk ctx "P1 Fisherman 161 triggers prompt on fishing"
    (step { (reopen s95a) with phase := .work p1 } (.placeWorker p1 .fishing)) | return
  let some s95d ← assertOk ctx "P1 Fisherman 161 doubles, pays Fish Trap 95 owner P0"
    (step s95p (.resolveChoice p1 (.fishermanDouble 2))) | return
  assertEq ctx "Fisherman 161 paid 1 food to Fish Trap 95 owner P0" s95d.players[0]!.supply.food (f95b + 1)

  -- 96 Reed Exchange (passLeft + 2 reed) & 104 Weekly Market (passLeft + 2 veg)
  let r96 := s95d.players[0]!.supply.reed
  let some s96 ← assertOk ctx "play Reed Exchange 96"
    (step (reopen s95d) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 96 }))) | return
  assertEq ctx "Reed Exchange +2 reed" s96.players[0]!.supply.reed (r96 + 2)
  assertTrue ctx "Reed Exchange passed left" (s96.players[1]!.handMinors.contains 96)
  let v104 := s96.players[0]!.supply.vegetable
  let some s104 ← assertOk ctx "play Weekly Market 104"
    (step (reopen s96) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 104 }))) | return
  assertEq ctx "Weekly Market +2 veg" s104.players[0]!.supply.vegetable (v104 + 2)
  assertTrue ctx "Weekly Market passed left" (s104.players[1]!.handMinors.contains 104)

  -- 97 Slaughterhouse: P1 cooks sheep -> P0 gets +1 food
  let f97 := s104.players[0]!.supply.food
  let some s97 ← assertOk ctx "P1 cooks sheep triggering Slaughterhouse 97"
    (step (reopen s104) (.convertToFood p1 (.cook .fireplace2 .sheep) 1)) | return
  assertEq ctx "Slaughterhouse 97 +1 food" s97.players[0]!.supply.food (f97 + 1)

  -- 98 Schnaps Distillery (harvest veg->4 food, endgame +1/+2) & 103 Water Mill (P1 uses -> P1 +2, P0 +1) & 86 Corn Storehouse (sow 2+Planter 2=4)
  let s98r := { (reopen s97) with
    phase := .harvestFeeding p0
    players := s97.players.modify 0 fun p => { p with playedMinors := 86 :: 98 :: 103 :: p.playedMinors, usedHarvestCards := [] } }
  let f98 := s98r.players[0]!.supply.food
  let some s98 ← assertOk ctx "Schnaps Distillery 98 harvest" (step s98r (.useHarvestCard p0 98)) | return
  assertEq ctx "Schnaps Distillery +4 food" s98.players[0]!.supply.food (f98 + 4)
  let some s86h ← assertOk ctx "Corn Storehouse 86 harvest sow" (step s98 (.useHarvestCard p0 86 (.cornStorehouse [c20]))) | return
  assertEq ctx "Corn Storehouse 86 + Planter Box 90 places 4 grain (c20 adj to room 1,0)" (s86h.players[0]!.farm.getCell c20).tile (.field (some (.grain, 4)))
  let f103p0 := s86h.players[0]!.supply.food
  let f103p1 := s86h.players[1]!.supply.food
  let some s103h ← assertOk ctx "P1 uses P0 Water Mill 103"
    (step { s86h with phase := .harvestFeeding p1 } (.useHarvestCard p1 103)) | return
  assertEq ctx "Water Mill 103 non-owner P1 +2 food" s103h.players[1]!.supply.food (f103p1 + 2)
  assertEq ctx "Water Mill 103 owner P0 +1 food" s103h.players[0]!.supply.food (f103p0 + 1)
  let pSchnaps : PlayerState := { id := p0, playedMinors := [98], supply := { vegetable := 6 } }
  assertEq ctx "Schnaps Distillery 98 6 veg -> +2 pts" pSchnaps.scoreSummary.bonusPoints (2 : Int)

  -- 92 Manure (non-harvest round prompt) & 93 Milking Shed (harvest sheep/cattle count) & 97 feedingQueue last
  let s92r := { (reopen s103h) with
    round := 5
    players := s103h.players.map fun p =>
      if p.id == p0 then { p with availableWorkers := 1, playedMinors := 92 :: 93 :: p.playedMinors, livestock := { sheep := 5, cattle := 3 } }
      else { p with availableWorkers := 0 } }
  let some s92p ← assertOk ctx "end R5 triggers Manure 92" (step s92r (.placeWorker p0 .dayLaborer)) | return
  let is92 := match s92p.phase with | .awaitingChoice pr => pr.sourceCard == 92 | _ => false
  assertTrue ctx "Manure 92 prompt emitted" is92
  let some s92d ← assertOk ctx "resolve Manure 92 confirm" (step s92p (.resolveChoice p0 .confirm)) | return
  assertEq ctx "Manure 92 advances to R6" s92d.round 6
  let s93r := { s92d with
    round := 7
    phase := .work p0
    spaces := s92d.spaces.map fun sp => { sp with occupants := [] }
    players := s92d.players.map fun p =>
      if p.id == p0 then { p with availableWorkers := 1 } else { p with availableWorkers := 0 } }
  let f93 := s93r.players[0]!.supply.food
  let some s93 ← assertOk ctx "end R7 harvest triggers Milking Shed 93 & Slaughterhouse 97 queue" (step s93r (.placeWorker p0 .dayLaborer)) | return
  -- total sheep = 5 + 3 = 8 (/5=1), cattle = 3 (/3=1) => +2 food (+2 from dayLaborer = +4)
  assertEq ctx "Milking Shed 93 +2 food" s93.players[0]!.supply.food (f93 + 4)
  assertEq ctx "Slaughterhouse 97 puts P0 last in feedingQueue" s93.feedingQueue.getLast? (some p0)

  -- 99 Straw-thatched Roof: room building requires 0 reed
  let r99 := s93.players[0]!.supply.reed
  let some s99 ← assertOk ctx "build wood room w/ Straw-thatched Roof 99 (0 reed)"
    (step (reopen s93) (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [c11] []))) | return
  assertEq ctx "Straw-thatched Roof 99 reed=0" s99.players[0]!.supply.reed r99

  -- 100 Tavern: dynamic action space
  let some s100 ← assertOk ctx "play Tavern 100"
    (step (reopen s99) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 100 }))) | return
  let some s100p ← assertOk ctx "P0 uses own Tavern 100"
    (step (reopen s100) (.placeWorker p0 (.cardSpace 100 p0))) | return
  let some s100d ← assertOk ctx "P0 chooses +2 pts at Tavern 100"
    (step s100p (.resolveChoice p0 (.takeFoodOrPoints true))) | return
  assertEq ctx "Tavern 100 bonusPointsEarned=2" s100d.players[0]!.bonusPointsEarned 2

  -- 101 Animal Feed & 102 Wildlife Reserve
  let p102 : PlayerState := { id := p0, playedMinors := [102] }
  assertTrue ctx "Wildlife Reserve 102 holds 1 sheep+1 boar+1 cattle (+1 pet)"
    (canAccommodateWithMods p102.capacityMods Farm.initial { sheep := 2, boar := 1, cattle := 1 })
  let p101 : PlayerState := { id := p0, playedMinors := [101, 102], livestock := { sheep := 1, boar := 1, cattle := 1 } }
  -- 1 pet slot left: Animal Feed (101) picks cattle 1->2 for max score (+1 pt vs +0 pt for sheep/boar)
  assertEq ctx "Animal Feed 101 optimizes 1 free pet slot -> cattle=2" p101.scoreSummary.cattle 2
  let e2 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨4, by decide⟩, .horiz ⟨3, by decide⟩ ⟨4, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨4, by decide⟩, .vert ⟨2, by decide⟩ ⟨5, by decide⟩
  ]
  let farm101 := syncPastureTiles { Farm.initial with fences := e2.toArray } [[c24]]
  let p101Full : PlayerState := { id := p0, farm := farm101, playedMinors := [101, 102, 58], livestock := { sheep := 1, boar := 1, cattle := 1 } }
  assertEq ctx "Animal Feed 101 w/ pasture boosts sheep=2" p101Full.scoreSummary.sheep 2
  assertEq ctx "Animal Feed 101 w/ pasture boosts boar=2" p101Full.scoreSummary.boar 2
  assertEq ctx "Animal Feed 101 w/ pasture boosts cattle=2" p101Full.scoreSummary.cattle 2

  -- 83 < 89 < 94 Road tier ranking
  let pR1 : PlayerState := { id := p0, playedMinors := [83] }
  let pR2 : PlayerState := { id := p1, playedMinors := [89] }
  let pR3 : PlayerState := { id := p2, playedMinors := [94] }
  assertEq ctx "Paved Road 94 beats Clay Path 89 and Wooden Path 83" (pR3.scoreSummaryInGame #[pR1, pR2, pR3]).bonusPoints (2 : Int)
  assertEq ctx "Clay Path 89 loses to Paved Road 94" (pR2.scoreSummaryInGame #[pR1, pR2, pR3]).bonusPoints (0 : Int)
  assertEq ctx "Wooden Path 83 loses to Paved Road 94" (pR1.scoreSummaryInGame #[pR1, pR2, pR3]).bonusPoints (0 : Int)

private def testIOccupationsBatch1 (ctx : TestCtx) : IO Unit := do
  let base := GameState.init5p
  let s0 : GameState := {
    base with
    round := 5 -- rem = 9 -> 4 wood for 221/227
    spaces := base.spaces
      |>.push { id := .roundMajorOrMinor }
      |>.push { id := .roundSowAndBake }
      |>.push { id := .roundRenovation1 }
      |>.push { id := .roundFamilyGrowth }
    players := base.players
      |>.modify 0 (fun p => { p with
        availableWorkers := 2
        handOccupations := [221, 227, 230, 231]
        playedOccupations := [219, 220, 222, 223, 225, 226, 228, 233]
        farm := p.farm
          |>.setCell c20 { tile := .field none }
          |>.setCell c21 { tile := .field none }
          |>.setCell c22 { tile := .field (some (.vegetable, 2)) }
          |>.setCell c23 { tile := .field none }
        supply := { wood := 10, clay := 10, reed := 5, stone := 10, food := 15, grain := 5, vegetable := 3 } })
      |>.modify 1 (fun p => { p with
        availableWorkers := 2
        playedOccupations := [224, 229, 232, 234]
        farm := p.farm.setCell c20 { tile := .field (some (.grain, 2)) }
        supply := { wood := 5, clay := 5, reed := 2, stone := 2, food := 10, grain := 2, vegetable := 1 } })
  }
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.map (fun p => { p with availableWorkers := 2 }) }

  -- 219 Fieldsman (1 field -> +2, 2 fields -> +1 each) + 224 Field Worker (P1 gets +1 food in 5p)
  let f224 := s0.players[1]!.supply.food
  let some s219a ← assertOk ctx "sow 1 field w/ Fieldsman 219"
    (step s0 (.placeWorker p0 .roundSowAndBake (.sowAndBake [(c20, .grain)] []))) | return
  assertEq ctx "Fieldsman 219 1 field -> 3+2=5 grain" (s219a.players[0]!.farm.getCell c20).tile (.field (some (.grain, 5)))
  assertEq ctx "Field Worker 224 P1 +1 food (5p)" s219a.players[1]!.supply.food (f224 + 1)
  let some s219b ← assertOk ctx "sow 2 fields w/ Fieldsman 219"
    (step (reopen s219a) (.placeWorker p0 .roundSowAndBake (.sowAndBake [(c21, .grain), (c23, .vegetable)] []))) | return
  assertEq ctx "Fieldsman 219 2 fields grain -> 3+1=4" (s219b.players[0]!.farm.getCell c21).tile (.field (some (.grain, 4)))
  assertEq ctx "Fieldsman 219 2 fields veg -> 2+1=3" (s219b.players[0]!.farm.getCell c23).tile (.field (some (.vegetable, 3)))

  -- 220 Well Builder: build .well in minor slot for stone 1, wood 1
  let w220 := s219b.players[0]!.supply.wood
  let st220 := s219b.players[0]!.supply.stone
  let some s220p ← assertOk ctx "build well via Well Builder 220 on startingPlayer"
    (step (reopen s219b) (.placeWorker p0 .startingPlayerAndMinor (.startingPlayer none (some { id := .well })))) | return
  assertEq ctx "Well Builder 220 wood-1" s220p.players[0]!.supply.wood (w220 - 1)
  assertEq ctx "Well Builder 220 stone-1" s220p.players[0]!.supply.stone (st220 - 1)
  -- 228 Businessman emitted prompt on startingPlayer
  let is228 := match s220p.phase with | .awaitingChoice pr => pr.sourceCard == 228 | _ => false
  assertTrue ctx "Businessman 228 prompt emitted" is228
  let some s228d ← assertOk ctx "Businessman 228 buys fireplace2 free of extra fee"
    (step s220p (.resolveChoice p0 (.buyMajorChoice { id := .fireplace2 }))) | return
  assertTrue ctx "Businessman 228 added fireplace2" (s228d.players[0]!.majors.contains .fireplace2)

  -- 221 Village Elder + 227 Church Warden: play in R5 (rem=9) -> +4 wood each
  let w221 := s228d.players[0]!.supply.wood
  let some s221 ← assertOk ctx "play Village Elder 221"
    (step (reopen s228d) (.placeWorker p0 .occupationBasic (.playOccupation 221))) | return
  assertEq ctx "Village Elder 221 rem=9 -> +4 wood" s221.players[0]!.supply.wood (w221 + 4)
  let w227 := s221.players[0]!.supply.wood
  let some s227 ← assertOk ctx "play Church Warden 227"
    (step (reopen s221) (.placeWorker p0 .occupationBasic (.playOccupation 227))) | return
  assertEq ctx "Church Warden 227 rem=9 -> +4 wood" s227.players[0]!.supply.wood (w227 + 4)
  -- Endgame checks for 221 & 227
  let p221a : PlayerState := { id := p0, playedOccupations := [221], majors := [.well, .fireplace2], r14WorkersPlaced := 5 }
  let p221b : PlayerState := { id := p1, playedOccupations := [227], majors := [.cookingHearth4], r14WorkersPlaced := 4 }
  assertEq ctx "Village Elder 221 +3 & Church Warden 227 +3" (p221a.scoreSummaryInGame #[p221a, p221b]).bonusPoints (6 : Int)
  assertEq ctx "Church Warden 227 requires 5 R14 workers" (p221b.scoreSummaryInGame #[p221a, p221b]).bonusPoints (0 : Int)

  -- 222 Social Climber (first to clay -> +3 stone, first to stone -> +3 stone) + 231 Manservant (stone -> 3 food/round)
  let st222 := s227.players[0]!.supply.stone
  let some s222a ← assertOk ctx "renovate to clay w/ Social Climber 222"
    (step (reopen s227) (.placeWorker p0 .roundRenovation1)) | return
  assertEq ctx "Social Climber 222 1st to clay -> +3 stone" s222a.players[0]!.supply.stone (st222 + 3)
  let some s231 ← assertOk ctx "play Manservant 231"
    (step (reopen s222a) (.placeWorker p0 .occupationBasic (.playOccupation 231))) | return
  let some s222b ← assertOk ctx "renovate to stone w/ 222 & 231"
    (step (reopen s231) (.placeWorker p0 .roundRenovation1)) | return
  assertEq ctx "Social Climber 222 1st to stone -> net +1 stone (3-2)" s222b.players[0]!.supply.stone (st222 + 3 + 1)
  assertTrue ctx "Manservant 231 scheduled 3 food on R6" (s222b.players[0]!.scheduledFood.contains (6, 3))

  -- 225 Field Watchman (plow prompt on take1Grain) + 229 Sycophant (P0 pays 1 food to P1, P1 gets +2 total)
  let f229p0 := s222b.players[0]!.supply.food
  let f229p1 := s222b.players[1]!.supply.food
  let some s225p ← assertOk ctx "take1Grain triggers Sycophant 229 & Field Watchman 225"
    (step (reopen s222b) (.placeWorker p0 .take1Grain)) | return
  assertEq ctx "Sycophant 229 P0 paid 1 food" s225p.players[0]!.supply.food (f229p0 - 1)
  assertEq ctx "Sycophant 229 P1 got 1+1=2 food" s225p.players[1]!.supply.food (f229p1 + 2)
  let fc225 := s225p.players[0]!.farm.fieldCount
  let some s225d ← assertOk ctx "Field Watchman 225 plows 1" (step s225p (.resolveChoice p0 (.plowCoord c24))) | return
  assertEq ctx "Field Watchman 225 fieldCount+1" s225d.players[0]!.farm.fieldCount (fc225 + 1)

  -- 223 Harvest Helper (take 1 grain from P1's field, P1 gets +2 food) + 226 Gardener (veg field stays intact)
  let s223r := { (reopen s225d) with
    round := 7
    players := s225d.players.map fun p =>
      if p.id == p0 then { p with availableWorkers := 1 } else { p with availableWorkers := 0 } }
  let veg226 := s223r.players[0]!.supply.vegetable
  let some s226 ← assertOk ctx "harvest R7 w/ Gardener 226" (step s223r (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "Gardener 226 harvested +2 veg (c22 and c23)" s226.players[0]!.supply.vegetable (veg226 + 2)
  assertEq ctx "Gardener 226 kept c22 at 2 veg" (s226.players[0]!.farm.getCell c22).tile (.field (some (.vegetable, 2)))
  assertEq ctx "Gardener 226 kept c23 at 3 veg" (s226.players[0]!.farm.getCell c23).tile (.field (some (.vegetable, 3)))
  let g223 := s226.players[0]!.supply.grain
  let f223 := s226.players[1]!.supply.food
  let some s223 ← assertOk ctx "Harvest Helper 223 takes grain from P1"
    (step { s226 with phase := .harvestFeeding p0 } (.useHarvestCard p0 223 (.harvestHelper p1 c20))) | return
  assertEq ctx "Harvest Helper 223 P0 +1 grain" s223.players[0]!.supply.grain (g223 + 1)
  assertEq ctx "Harvest Helper 223 P1 +2 food" s223.players[1]!.supply.food (f223 + 2)
  assertEq ctx "Harvest Helper 223 decremented P1 field (2->1 harvest->0 helper)" (s223.players[1]!.farm.getCell c20).tile (.field none)

  -- 230 Clay Digger (cardSpace starts with 3 clay, P1 pays 3 food to P0)
  let some s230 ← assertOk ctx "play Clay Digger 230"
    (step (reopen s223) (.placeWorker p0 .occupationBasic (.playOccupation 230))) | return
  let f230p0 := s230.players[0]!.supply.food
  let c230p1 := s230.players[1]!.supply.clay
  let some s230u ← assertOk ctx "P1 uses Clay Digger 230"
    (step { s230 with phase := .work p1 } (.placeWorker p1 (.cardSpace 230 p0))) | return
  assertEq ctx "Clay Digger 230 P1 +3 clay" s230u.players[1]!.supply.clay (c230p1 + 3)
  assertEq ctx "Clay Digger 230 P0 +3 food" s230u.players[0]!.supply.food (f230p0 + 3)

  -- 233 Farm Steward (free no-room growth in stone house) + 232 Midwife (P1 gets +1 food when P0 family 3 > P1 family 2)
  let f232 := s230u.players[1]!.supply.food
  let some s233 ← assertOk ctx "grow family w/ Farm Steward 233 (2 rooms -> 3 family)"
    (step (reopen s230u) (.placeWorker p0 .roundFamilyGrowth .familyGrowth)) | return
  assertEq ctx "Farm Steward 233 familyMembers=3" s233.players[0]!.familyMembers 3
  assertEq ctx "Midwife 232 P1 +1 food" s233.players[1]!.supply.food (f232 + 1)

  -- 234 Wood Buyer: P0 takes wood3, P1 pays 1 food to buy 1 wood
  let s234r := { (reopen s233) with
    spaces := (reopen s233).spaces.map fun sp => if sp.id == .wood3 then { sp with accumulated := 3 } else sp }
  let w234p0 := s234r.players[0]!.supply.wood
  let w234p1 := s234r.players[1]!.supply.wood
  let some s234p ← assertOk ctx "P0 takes wood3 prompting Wood Buyer 234" (step s234r (.placeWorker p0 .wood3)) | return
  let some s234d ← assertOk ctx "P1 buys 1 wood via Wood Buyer 234"
    (step s234p (.resolveChoice p1 (.buyResourceFrom p0 .wood 1 1))) | return
  assertEq ctx "Wood Buyer 234 P0 net +2 wood" s234d.players[0]!.supply.wood (w234p0 + 2)
  assertEq ctx "Wood Buyer 234 P1 +1 wood" s234d.players[1]!.supply.wood (w234p1 + 1)

private def testIOccupationsBatch2 (ctx : TestCtx) : IO Unit := do
  let base := GameState.init5p
  let s0 : GameState := {
    base with
    round := 5
    spaces := base.spaces
      |>.push { id := .roundMajorOrMinor }
      |>.push { id := .roundRenovation1 }
      |>.push { id := .roundCattle, accumulated := 1 }
    players := base.players
      |>.modify 0 (fun p => { p with
        availableWorkers := 2
        handOccupations := [235, 238, 242, 244, 250]
        playedOccupations := [237, 239, 240, 241, 243, 245, 246, 247, 248]
        livestock := { sheep := 1, boar := 1, cattle := 3 }
        playedMinors := [58, 102]
        farm := syncPastureTiles { p.farm with fences := #[
          .horiz ⟨2, by decide⟩ ⟨4, by decide⟩, .horiz ⟨3, by decide⟩ ⟨4, by decide⟩,
          .vert ⟨2, by decide⟩ ⟨4, by decide⟩, .vert ⟨2, by decide⟩ ⟨5, by decide⟩
        ] } [[c24]]
        handMinors := [97]
        majors := []
        supply := { wood := 10, clay := 10, reed := 5, stone := 10, food := 15, grain := 5, vegetable := 2 } })
      |>.modify 1 (fun p => { p with
        availableWorkers := 2
        playedOccupations := [249]
        playedMinors := [97]
        livestock := { sheep := 2 }
        supply := { wood := 5, clay := 5, reed := 2, stone := 2, food := 10, grain := 2, vegetable := 1 } })
      |>.modify 2 (fun p => { p with
        availableWorkers := 2
        supply := { food := 1 } })
  }
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.map (fun p => { p with availableWorkers := 2 }) }

  -- 249 Puppeteer minPlayers == 4
  assertEq ctx "Puppeteer 249 minPlayers=4" ((findCardSpec 249).map (·.minPlayers)) (some 4)

  -- 235 Wood Collector (5 rounds of wood) & 250 Sheep Whisperer (R9, R12, R14)
  let some s235 ← assertOk ctx "play Wood Collector 235 in R5" (step s0 (.placeWorker p0 .occupationBasic (.playOccupation 235))) | return
  assertEq ctx "Wood Collector 235 scheduled 5 rounds" (s235.players[0]!.scheduledResources.filter (fun (_, r, _) => r == .wood)).length 5
  let some s250 ← assertOk ctx "play Sheep Whisperer 250 in R5" (step (reopen s235) (.placeWorker p0 .occupationBasic (.playOccupation 250))) | return
  assertEq ctx "Sheep Whisperer 250 scheduled R9,R12,R14" (s250.players[0]!.scheduledAnimals.map (fun (r, _, _) => r)) [9, 12, 14]

  -- 236 Hide Farmer: unusedCount capped by food
  let p236 : PlayerState := { id := p0, playedOccupations := [236], supply := { food := 4 } }
  assertEq ctx "Hide Farmer 236 offsets 4 unused spaces" p236.scoreSummary.bonusPoints (4 : Int)

  -- 237 Juggler + P1 Puppeteer 249: TP has 2 food -> double (+2 extra), pays 1 food to P1
  let s237r := { (reopen s250) with
    spaces := (reopen s250).spaces.map fun sp => if sp.id == .build1RoomOrTravelingPlayers then { sp with accumulated := 2 } else sp }
  let f237p0 := s237r.players[0]!.supply.food
  let f237p1 := s237r.players[1]!.supply.food
  let some s237p ← assertOk ctx "TP triggers Juggler 237" (step s237r (.placeWorker p0 .build1RoomOrTravelingPlayers (.build1RoomOrFood none))) | return
  let some s237d ← assertOk ctx "Juggler 237 doubles 2 food, pays P1 (249)" (step s237p (.resolveChoice p0 (.jugglerDouble 2))) | return
  let s237done := s237d
  assertEq ctx "Juggler 237 P0 net +3 food (2+2-1)" s237done.players[0]!.supply.food (f237p0 + 3)
  assertEq ctx "Juggler 237 paid 1 food to Puppeteer 249 P1" s237done.players[1]!.supply.food (f237p1 + 1)

  -- 239 Corn Profiteer: P1 bids 2 food; also all-pass path -> +3 food
  let g239p0 := s237done.players[0]!.supply.grain
  let g239p1 := s237done.players[1]!.supply.grain
  let some s239p ← assertOk ctx "start Corn Profiteer 239" (step (reopen s237done) (.useCardAbility p0 239 .cornProfiteer)) | return
  let some s239d ← assertOk ctx "P1 bids 2 food on Corn Profiteer 239" (step s239p (.resolveChoice p1 (.bidCornProfiteer p0))) | return
  assertEq ctx "Corn Profiteer 239 P0 -1 grain" s239d.players[0]!.supply.grain (g239p0 - 1)
  assertEq ctx "Corn Profiteer 239 P1 +1 grain" s239d.players[1]!.supply.grain (g239p1 + 1)
  let s239Solo := { (reopen s239d) with
    players := (reopen s239d).players.map fun p => if p.id == p0 then p else { p with supply := { p.supply with food := 0 } } }
  let f239s := s239Solo.players[0]!.supply.food
  let some s239sd ← assertOk ctx "Corn Profiteer 239 no bidders -> +3 food" (step s239Solo (.useCardAbility p0 239 .cornProfiteer)) | return
  assertEq ctx "Corn Profiteer 239 auto +3 food" s239sd.players[0]!.supply.food (f239s + 3)

  -- 240 Cowherd: roundCattle gives 1+1=2 cattle (with Animal Yard 58 + Wildlife Reserve 102)
  let c240 := s239d.players[0]!.livestock.cattle
  let some s240 ← assertOk ctx "roundCattle w/ Cowherd 240" (step (reopen s239d) (.placeWorker p0 .roundCattle)) | return
  assertEq ctx "Cowherd 240 +2 cattle" s240.players[0]!.livestock.cattle (c240 + 2)

  -- 241 Clay Plasterer (wood->clay base 1, clay room base 3) & 243 Bricklayer (renovation -1 -> 0 clay, clay room -2 -> 1 clay, major -1 clay)
  let some s242 ← assertOk ctx "play Clay Hut Builder 242" (step (reopen s240) (.placeWorker p0 .occupationBasic (.playOccupation 242))) | return
  let cl241 := s242.players[0]!.supply.clay
  let some s241 ← assertOk ctx "renovate wood->clay w/ 241+243 (0 clay!) + trigger 242" (step (reopen s242) (.placeWorker p0 .roundRenovation1)) | return
  assertEq ctx "241+243 wood->clay costs 0 clay" s241.players[0]!.supply.clay cl241
  assertEq ctx "Clay Hut Builder 242 scheduled 5 rounds of 2 clay" (s241.players[0]!.scheduledResources.filter (fun (_, r, amt) => r == .clay && amt == 2)).length 5
  let cl243r := s241.players[0]!.supply.clay
  let some s243room ← assertOk ctx "build clay room w/ 241+243 (3-2=1 clay)" (step (reopen s241) (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [c01] []))) | return
  assertEq ctx "241+243 clay room costs 1 clay" s243room.players[0]!.supply.clay (cl243r - 1)
  let cl243m := s243room.players[0]!.supply.clay
  let some s243maj ← assertOk ctx "buy fireplace2 w/ Bricklayer 243 (2-1=1 clay)" (step (reopen s243room) (.placeWorker p0 .roundMajorOrMinor (.buyMajor { id := .fireplace2 }))) | return
  assertEq ctx "Bricklayer 243 discounted major clay 2->1" s243maj.players[0]!.supply.clay (cl243m - 1)

  -- 245 Market Crier: prompt on take1Grain -> P0 +1 grain +1 veg, others +1 grain
  let g245p0 := s243maj.players[0]!.supply.grain
  let v245p0 := s243maj.players[0]!.supply.vegetable
  let g245p1 := s243maj.players[1]!.supply.grain
  let some s245p ← assertOk ctx "take1Grain triggers Market Crier 245" (step (reopen s243maj) (.placeWorker p0 .take1Grain)) | return
  let some s245d ← assertOk ctx "confirm Market Crier 245" (step s245p (.resolveChoice p0 .confirm)) | return
  assertEq ctx "Market Crier 245 P0 +2 grain total" s245d.players[0]!.supply.grain (g245p0 + 2)
  assertEq ctx "Market Crier 245 P0 +1 veg" s245d.players[0]!.supply.vegetable (v245p0 + 1)
  assertEq ctx "Market Crier 245 P1 +1 grain" s245d.players[1]!.supply.grain (g245p1 + 1)

  -- 247 Butcher: boar -> 2 food (triggers Slaughterhouse 97 for P1)
  let f247p0 := s245d.players[0]!.supply.food
  let f247p1 := s245d.players[1]!.supply.food
  let some s247 ← assertOk ctx "Butcher 247 converts 1 boar -> 2 food" (step (reopen s245d) (.convertToFood p0 (.butcher .boar) 1)) | return
  assertEq ctx "Butcher 247 P0 +2 food" s247.players[0]!.supply.food (f247p0 + 2)
  assertEq ctx "Butcher 247 triggered Slaughterhouse 97 for P1" s247.players[1]!.supply.food (f247p1 + 1)

  -- 246 Milking Hand (endgame cattle/2 + harvest food) & 248 Net Fisherman & 244 Layabout
  let p246 : PlayerState := { id := p0, playedOccupations := [246], livestock := { cattle := 5 } }
  assertEq ctx "Milking Hand 246 5 cattle -> +2 pts" p246.scoreSummary.bonusPoints (2 : Int)
  let s248r := { (reopen s247) with
    round := 7
    spaces := (reopen s247).spaces.map fun sp => if sp.id == .fishing then { sp with accumulated := 3 } else sp
    players := (reopen s247).players.map fun p =>
      if p.id == p0 then { p with availableWorkers := 1 } else { p with availableWorkers := 0 } }
  let f248 := s248r.players[0]!.supply.food
  let some s248 ← assertOk ctx "reed1 w/ Net Fisherman 248 ends R7 -> +3 fishing +3 milking(5 cattle)" (step s248r (.placeWorker p0 .reed1)) | return
  assertEq ctx "Net Fisherman 248 (+3) + Milking Hand 246 (+3) = +6 food" s248.players[0]!.supply.food (f248 + 6)

  -- 244 Layabout: skip next harvest completely (fields/feeding/breeding)
  let some s244play ← assertOk ctx "play Layabout 244" (step (reopen s248) (.placeWorker p0 .occupationBasic (.playOccupation 244))) | return
  let s244r := { s244play with
    round := 7
    phase := .work p0
    spaces := s244play.spaces.map fun sp => { sp with occupants := [] }
    players := s244play.players.map fun p =>
      if p.id == p0 then { p with availableWorkers := 1, farm := p.farm.setCell c20 { tile := .field (some (.grain, 2)) } }
      else { p with availableWorkers := 0 } }
  let some s244h ← assertOk ctx "end R7 with Layabout 244 skipping harvest" (step s244r (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "Layabout 244 P0 skipped from harvestFeeding -> starts at P2 (P1 has Slaughterhouse 97)" s244h.phase (.harvestFeeding p2)
  assertEq ctx "Layabout 244 P0 field untouched" (s244h.players[0]!.farm.getCell c20).tile (.field (some (.grain, 2)))

  -- 238 Chamberlain: R11 reveals R12..14; P0 can use R14 space, P1 cannot
  let s238r := { (reopen s244h) with round := 11 }
  let some s238 ← assertOk ctx "play Chamberlain 238 in R11" (step s238r (.placeWorker p0 .occupationBasic (.playOccupation 238))) | return
  assertTrue ctx "Chamberlain 238 reveals roundRenovation2 in R11" (s238.spaces.any (·.id == .roundRenovation2))
  assertErr ctx "non-Chamberlain P1 blocked from R14 space in R11"
    (step { s238 with phase := .work p1 } (.placeWorker p1 .roundRenovation2))
  let some s238u ← assertOk ctx "Chamberlain P0 can use future R14 space (roundPlowAndSow)"
    (step { s238 with phase := .work p0, players := s238.players.modify 0 fun p => { p with availableWorkers := 2, farm := p.farm.setCell c21 { tile := .empty } } }
      (.placeWorker p0 .roundPlowAndSow (.plowAndSow (some c21) []))) | return
  assertTrue ctx "Chamberlain P0 used future round space" (s238u.players[0]!.farm.fieldCount ≥ 1)

private def testIOccupationsBatch3 (ctx : TestCtx) : IO Unit := do
  let base := GameState.init5p
  let e1 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨4, by decide⟩, .horiz ⟨3, by decide⟩ ⟨4, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨4, by decide⟩, .vert ⟨2, by decide⟩ ⟨5, by decide⟩
  ]
  let s0 : GameState := {
    base with
    round := 5
    spaces := base.spaces
      |>.push { id := .roundMajorOrMinor }
      |>.push { id := .roundFences }
      |>.push { id := .roundSheep, accumulated := 1 }
      |>.push { id := .roundStone1, accumulated := 1 }
      |>.push { id := .roundFamilyGrowth } -- R5 in defaultRoundDeck!
    players := base.players
      |>.modify 0 (fun p => { p with
        availableWorkers := 2
        handOccupations := [252, 258, 262, 263, 265, 341]
        playedOccupations := [253, 254, 256, 259, 261, 340]
        playedMinors := [26, 58, 102]
        farm := { p.farm.setCell c01 { tile := .room } with houseType := .stone }
        supply := { wood := 15, clay := 10, reed := 5, stone := 10, food := 15, grain := 5, vegetable := 2 } })
      |>.modify 1 (fun p => { p with
        availableWorkers := 2
        playedOccupations := [251, 255, 257, 260, 264]
        supply := { wood := 5, clay := 5, reed := 2, stone := 2, food := 10, grain := 2, vegetable := 1 } })
  }
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.map (fun p => { p with availableWorkers := 2 }) }

  -- Cross-ref 1: Guildmaster (341) x Cabinetmaker (258) — Order A: 258 first, then 341 (+2 wood retro)
  let some sA1 ← assertOk ctx "Order A: play Cabinetmaker 258" (step s0 (.placeWorker p0 .occupationBasic (.playOccupation 258))) | return
  let wA := sA1.players[0]!.supply.wood
  let some sA2 ← assertOk ctx "Order A: play Guildmaster 341 (+2 wood for 258)" (step (reopen sA1) (.placeWorker p0 .occupationBasic (.playOccupation 341))) | return
  assertEq ctx "Guildmaster 341 retro +2 wood for Cabinetmaker 258" sA2.players[0]!.supply.wood (wA + 2)

  -- Cross-ref 2: Guildmaster (341) x Cabinetmaker (258) — Order B: 341 first, then 258 (+4 wood)
  let sB0 := { s0 with players := s0.players.modify 0 fun p => { p with
    playedOccupations := 341 :: p.playedOccupations, handOccupations := [258] } }
  let wB := sB0.players[0]!.supply.wood
  let some sB1 ← assertOk ctx "Order B: play Cabinetmaker 258 w/ Guildmaster 341" (step sB0 (.placeWorker p0 .occupationBasic (.playOccupation 258))) | return
  assertEq ctx "Cabinetmaker 258 w/ Guildmaster 341 +4 wood" sB1.players[0]!.supply.wood (wB + 4)

  -- Cross-ref 3: Plane (26) x Cabinetmaker (258) harvest (1w->3f AND 2w->4f), + Stone Carver (256: 1s->3f)
  let s258r := { (reopen sA2) with
    phase := .harvestFeeding p0
    players := sA2.players.modify 0 fun p => { p with usedHarvestCards := [] } }
  let f258a := s258r.players[0]!.supply.food
  let w258a := s258r.players[0]!.supply.wood
  let some s258a ← assertOk ctx "Cabinetmaker 258 + Plane 26 (1 wood -> 3 food)" (step s258r (.useHarvestCard p0 258 (.cabinetmaker false))) | return
  assertEq ctx "258+26 1w->3f food" s258a.players[0]!.supply.food (f258a + 3)
  assertEq ctx "258+26 1w->3f wood" s258a.players[0]!.supply.wood (w258a - 1)
  let s258r2 := { s258r with players := s258r.players.modify 0 fun p => { p with usedHarvestCards := [] } }
  let f258b := s258r2.players[0]!.supply.food
  let w258b := s258r2.players[0]!.supply.wood
  let some s258b ← assertOk ctx "Cabinetmaker 258 + Plane 26 (2 wood -> 4 food)" (step s258r2 (.useHarvestCard p0 258 (.cabinetmaker true))) | return
  assertEq ctx "258+26 2w->4f food" s258b.players[0]!.supply.food (f258b + 4)
  assertEq ctx "258+26 2w->4f wood" s258b.players[0]!.supply.wood (w258b - 2)
  let f256 := s258b.players[0]!.supply.food
  let some s256 ← assertOk ctx "Stone Carver 256 harvest 1 stone->3 food" (step s258b (.useHarvestCard p0 256)) | return
  assertEq ctx "Stone Carver 256 +3 food" s256.players[0]!.supply.food (f256 + 3)
  -- Cabinetmaker without Plane (26): 1w->2f, rejects planeExtraWood=true
  let s258NoPlane := { s258r with players := s258r.players.modify 0 fun p => { p with playedMinors := [], usedHarvestCards := [] } }
  assertErr ctx "Cabinetmaker 258 rejects planeExtraWood without Plane 26" (step s258NoPlane (.useHarvestCard p0 258 (.cabinetmaker true)))
  let some s258np ← assertOk ctx "Cabinetmaker 258 alone 1w->2f" (step s258NoPlane (.useHarvestCard p0 258 .none)) | return
  assertEq ctx "Cabinetmaker 258 alone +2 food" s258np.players[0]!.supply.food (f258a + 2)

  -- 251 Reed Buyer & 255 Stone Buyer (first reed/stone in round -> buyer pays 1 food, seller gets +2 food total!)
  let s251r := { (reopen s256) with
    roundFirstReedTaken := false
    roundFirstStoneTaken := false
    spaces := (reopen s256).spaces.map fun sp => if sp.id == .reed1 then { sp with accumulated := 1 } else if sp.id == .roundStone1 then { sp with accumulated := 1 } else sp }
  let f251p0 := s251r.players[0]!.supply.food
  let r251p1 := s251r.players[1]!.supply.reed
  let some s251p ← assertOk ctx "P0 takes reed1 triggering Reed Buyer 251" (step s251r (.placeWorker p0 .reed1)) | return
  let some s251d ← assertOk ctx "P1 buys 1 reed via Reed Buyer 251" (step s251p (.resolveChoice p1 (.buyResourceFrom p0 .reed 1 1))) | return
  assertEq ctx "Reed Buyer 251 P0 got +2 food (1 buyer + 1 stock)" s251d.players[0]!.supply.food (f251p0 + 2)
  assertEq ctx "Reed Buyer 251 P1 got +1 reed" s251d.players[1]!.supply.reed (r251p1 + 1)
  let f255p0 := s251d.players[0]!.supply.food
  let st255p1 := s251d.players[1]!.supply.stone
  let some s255p ← assertOk ctx "P0 takes roundStone1 triggering Stone Buyer 255" (step (reopen s251d) (.placeWorker p0 .roundStone1)) | return
  let some s255d ← assertOk ctx "P1 buys 1 stone via Stone Buyer 255" (step s255p (.resolveChoice p1 (.buyResourceFrom p0 .stone 1 1))) | return
  assertEq ctx "Stone Buyer 255 P0 got +2 food (1 buyer + 1 stock)" s255d.players[0]!.supply.food (f255p0 + 2)
  assertEq ctx "Stone Buyer 255 P1 got +1 stone" s255d.players[1]!.supply.stone (st255p1 + 1)

  -- 252 Pig Breeder (play +1 boar & R12 end breeding)
  let b252 := s255d.players[0]!.livestock.boar
  let some s252 ← assertOk ctx "play Pig Breeder 252" (step (reopen s255d) (.placeWorker p0 .occupationBasic (.playOccupation 252))) | return
  assertEq ctx "Pig Breeder 252 +1 boar on play" s252.players[0]!.livestock.boar (b252 + 1)
  let s252r12 := { (reopen s252) with
    round := 12
    players := s252.players.map fun p =>
      if p.id == p0 then { p with availableWorkers := 1, livestock := { boar := 2 } } else { p with availableWorkers := 0 } }
  let some s252end ← assertOk ctx "end R12 triggers Pig Breeder 252" (step s252r12 (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "Pig Breeder 252 R12 bred boar 2->3" s252end.players[0]!.livestock.boar 3

  -- 253 Pig Catcher (leave 2 wood on wood3 for 1 boar)
  let s253r := { (reopen s252) with
    spaces := (reopen s252).spaces.map fun sp => if sp.id == .wood3 then { sp with accumulated := 3 } else sp }
  let b253 := s253r.players[0]!.livestock.boar
  let some s253p ← assertOk ctx "wood3 prompts Pig Catcher 253" (step s253r (.placeWorker p0 .wood3)) | return
  let some s253d ← assertOk ctx "Pig Catcher 253 leaves 2 wood for boar" (step s253p (.resolveChoice p0 (.leaveWoodForBoar .wood3 2))) | return
  assertEq ctx "Pig Catcher 253 +1 boar" s253d.players[0]!.livestock.boar (b253 + 1)

  -- 257 Street Musician (+1 grain when P0 takes TP) + Juggler 237 cross-ref!
  let s257r := { (reopen s253d) with
    spaces := (reopen s253d).spaces.map fun sp => if sp.id == .build1RoomOrTravelingPlayers then { sp with accumulated := 2 } else sp
    players := (reopen s253d).players.modify 0 fun p => { p with playedOccupations := 237 :: p.playedOccupations } }
  let g257p1 := s257r.players[1]!.supply.grain
  let f257p1 := s257r.players[1]!.supply.food
  let some s257p ← assertOk ctx "P0 Juggler 237 TP w/ P1 Street Musician 257" (step s257r (.placeWorker p0 .build1RoomOrTravelingPlayers (.build1RoomOrFood none))) | return
  let some s257d ← assertOk ctx "Juggler 237 doubles, pays 1 food to 257" (step s257p (.resolveChoice p0 (.jugglerDouble 2))) | return
  assertEq ctx "Street Musician 257 P1 +1 grain" s257d.players[1]!.supply.grain (g257p1 + 1)
  assertEq ctx "Juggler 237 paid 1 food to Street Musician 257" s257d.players[1]!.supply.food (f257p1 + 1)

  -- 259 Animal Dealer (pay 1 food for +1 sheep on roundSheep)
  let sh259 := s257d.players[0]!.livestock.sheep
  let some s259p ← assertOk ctx "roundSheep prompts Animal Dealer 259" (step (reopen s257d) (.placeWorker p0 .roundSheep)) | return
  let some s259d ← assertOk ctx "Animal Dealer 259 buys extra sheep" (step s259p (.resolveChoice p0 (.buyExtraAnimal .sheep))) | return
  assertEq ctx "Animal Dealer 259 +2 sheep total" s259d.players[0]!.livestock.sheep (sh259 + 2)

  -- 261 Outrider (+1 grain on newly revealed R5 round card)
  let g261 := s259d.players[0]!.supply.grain
  let some s261 ← assertOk ctx "newly revealed R5 roundFamilyGrowth triggers Outrider 261"
    (step (reopen s259d) (.placeWorker p0 .roundFamilyGrowth .familyGrowth)) | return
  assertEq ctx "Outrider 261 +1 grain" s261.players[0]!.supply.grain (g261 + 1)

  -- 262 Water Carrier (when well is bought -> schedule 1 food all future rounds)
  let some s262 ← assertOk ctx "play Water Carrier 262" (step (reopen s261) (.placeWorker p0 .occupationBasic (.playOccupation 262))) | return
  let some s262w ← assertOk ctx "P1 buys .well triggering Water Carrier 262"
    (step { (reopen s262) with phase := .work p1 } (.placeWorker p1 .roundMajorOrMinor (.buyMajor { id := .well }))) | return
  assertTrue ctx "Water Carrier 262 scheduled R6 food" (s262w.players[0]!.scheduledFood.contains (6, 1))

  -- 263 Fence Builder (costs 1 fence, marks clay1, triggers extra fence build) + 264 Fencer (P1 gets +1 wood)
  let fStock263 := s262w.players[0]!.fencesInStock
  let some s263p ← assertOk ctx "play Fence Builder 263" (step (reopen s262w) (.placeWorker p0 .occupationBasic (.playOccupation 263))) | return
  assertEq ctx "Fence Builder 263 deducted 1 fence" s263p.players[0]!.fencesInStock (fStock263 - 1)
  let some s263m ← assertOk ctx "Fence Builder 263 marks clay1" (step s263p (.resolveChoice p0 (.markSpace .clay1))) | return
  let w264 := s263m.players[1]!.supply.wood
  let some s263u ← assertOk ctx "P0 uses marked clay1 -> Fence Builder 263 prompt" (step (reopen s263m) (.placeWorker p0 .clay1)) | return
  let some s263d ← assertOk ctx "P0 builds 4 fences via Fence Builder 263" (step s263u (.resolveChoice p0 (.buildFencesChoice e1))) | return
  assertEq ctx "Fencer 264 P1 +1 wood for 4 fences" s263d.players[1]!.supply.wood (w264 + 1)

  -- 265 Fence Deliveryman (R5 -> R11, R15 dropped), 254 Groom, 260 Taster, 340 Rancher (start of R11!)
  let some s265 ← assertOk ctx "play Fence Deliveryman 265 in R5" (step (reopen s263d) (.placeWorker p0 .occupationBasic (.playOccupation 265))) | return
  assertEq ctx "Fence Deliveryman 265 scheduled [11]" s265.players[0]!.scheduledFenceDeliveries [11]
  let sR10 := { (reopen s265) with
    round := 10
    players := s265.players.map fun p =>
      if p.id == p0 then { p with availableWorkers := 1 } else { p with availableWorkers := 0 } }
  let w340 := sR10.players[0]!.supply.wood
  let some sR11 ← assertOk ctx "start R11 triggers 340 Rancher, 254 Groom, 265 Fence Deliveryman, 260 Taster"
    (step sR10 (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "Rancher 340 +1 wood for fewest unused spaces" sR11.players[0]!.supply.wood (w340 + 1)
  -- Drain start-of-round prompts: plough(194)? no, groom(254) -> pass, fenceDeliv(265) -> pass, taster(260) -> confirm!
  let some sG ← assertOk ctx "Groom 254 builds stable for 1 wood" (step sR11 (.resolveChoice p0 (.buildFreeStableCoord c20))) | return
  assertEq ctx "Groom 254 placed stable" sG.players[0]!.stablesInStock 3
  let some sFD ← assertOk ctx "Fence Deliveryman 265 passes in R11" (step sG (.resolveChoice p0 .pass)) | return
  -- Direct check: Fence Deliveryman 265 builds 3 fences (enclosing c23 adj to c24) with 0 wood cost (only 2 food)
  let e265 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨3, by decide⟩, .horiz ⟨3, by decide⟩ ⟨3, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨3, by decide⟩
  ]
  let s265Test : GameState := {
    sG with
    round := 11
    phase := .awaitingChoice {
      id := "fence-delivery-265-r11-p0"
      player := p0
      sourceCard := 265
      description := "test 265"
      options := [.pass, .buildFencesChoice []]
    }
    choiceQueue := []
    players := sG.players.modify 0 fun p => { p with supply := { p.supply with wood := 0, food := 5 }, fencesInStock := 10, scheduledFenceDeliveries := [11] }
  }
  let some s265Built ← assertOk ctx "Fence Deliveryman 265 builds 3 fences w/ 0 wood" (step s265Test (.resolveChoice p0 (.buildFencesChoice e265))) | return
  assertEq ctx "Fence Deliveryman 265 wood stays 0" s265Built.players[0]!.supply.wood 0
  assertEq ctx "Fence Deliveryman 265 food paid 2" s265Built.players[0]!.supply.food 3
  assertEq ctx "Fence Deliveryman 265 fencesInStock=7" s265Built.players[0]!.fencesInStock 7
  let some sT ← assertOk ctx "Taster 260 P1 pays 1 food to act first" (step sFD (.resolveChoice p1 .confirm)) | return
  assertEq ctx "Taster 260 sets phase to work P1" sT.phase (.work p1)
  let some sTret ← assertOk ctx "Taster 260 returns turn to startPlayer P0" (step sT (.placeWorker p1 .clay1)) | return
  assertEq ctx "Taster 260 returned turn to P0" sTret.phase (.work p0)

private def testIDeckRegistryIntegrity (ctx : TestCtx) : IO Unit := do
  assertEq ctx "I minors count is 43" iMinorCards.length 43
  assertEq ctx "I occupations count is 48" iOccupationCards.length 48
  let allI := iMinorCards ++ iOccupationCards
  assertEq ctx "I deck total is 91" allI.length 91
  let expectedMinors : List CardId := (List.range 42).map (· + 63) ++ [337]
  let expectedOccs : List CardId := (List.range 47).map (· + 219) ++ [340]
  assertTrue ctx "I minor IDs match 63..104, 337"
    (expectedMinors.all (fun id => iMinorCards.any (·.id == id)))
  assertTrue ctx "I occupation IDs match 219..265, 340"
    (expectedOccs.all (fun id => iOccupationCards.any (·.id == id)))
  assertTrue ctx "registeredCards includes all E+I (≥217)" (registeredCards.length ≥ 217)
  assertTrue ctx "registeredCards has no duplicate IDs (E+I)" (!hasDuplicates (registeredCards.map (·.id)))
  for spec in allI do
    assertTrue ctx s!"findCardSpec {spec.id} exists and deck=I"
      (match findCardSpec spec.id with | some s => s.deck == .I | none => false)

private def testKMinorsBatch1 (ctx : TestCtx) : IO Unit := do
  let c11 : Coord := ⟨⟨1, by decide⟩, ⟨1, by decide⟩⟩
  let c12 : Coord := ⟨⟨1, by decide⟩, ⟨2, by decide⟩⟩
  let base := GameState.init5p
  let e1 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨4, by decide⟩, .horiz ⟨3, by decide⟩ ⟨4, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨4, by decide⟩, .vert ⟨2, by decide⟩ ⟨5, by decide⟩
  ]
  let s0 : GameState := {
    base with
    round := 5
    minorDrawPile := [11, 12, 13, 14, 15, 16, 17, 18]
    spaces := base.spaces
      |>.push { id := .roundMajorOrMinor }
      |>.push { id := .roundSowAndBake }
      |>.push { id := .roundPlowAndSow }
      |>.push { id := .roundFences }
    players := base.players
      |>.modify 0 (fun p => { p with
        availableWorkers := 2
        majors := [.clayOven, .joinery, .fireplace2]
        playedOccupations := [159, 160, 166]
        playedMinors := [26, 63, 105, 109, 111, 112, 113, 115, 118, 119, 120, 121, 126]
        cardStates := [
          { cardId := 105, virtualFields := [{ seed := .grain, yieldAmount := 3, remaining := 0 }, { seed := .grain, yieldAmount := 3, remaining := 0 }] },
          { cardId := 115, counters := [("usesLeft", 2)] },
          { cardId := 119, counters := [("usesLeft", 1)] },
          { cardId := 121, counters := [("freePastureStable", 1)] }
        ]
        handMinors := [106, 107, 108, 110, 114, 116, 117, 122, 123, 124, 125]
        handOccupations := [176]
        livestock := { sheep := 1, cattle := 1 }
        farm := syncPastureTiles { p.farm with fences := e1.toArray } [[c24]]
        fencesInStock := 11
        supply := { wood := 15, clay := 10, reed := 5, stone := 15, food := 15, grain := 10, vegetable := 2 } })
      |>.modify 1 (fun p => { p with
        availableWorkers := 2
        playedOccupations := [161]
        playedMinors := [70]
        supply := { wood := 5, clay := 5, reed := 2, stone := 2, food := 10, grain := 2, vegetable := 1 } })
  }
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.map (fun p => { p with availableWorkers := 2 }) }

  -- 105 Acreage + 118 Liquid Manure: sow virtual grain gets 3+1=4
  let some s105 ← assertOk ctx "sow Acreage 105 w/ Liquid Manure 118" (step s0 (.placeWorker p0 .roundSowAndBake (.sowAndBake [] [] [105]))) | return
  assertEq ctx "Acreage 105 + Liquid Manure 118 remaining=4" (s105.players[0]!.cardStates.find? (·.cardId == 105)).get!.virtualFields.head!.remaining 4

  -- 106 Bakehouse (return clayOven, 3 stone, immediate bake 2->10)
  let st106 := s105.players[0]!.supply.stone
  let f106 := s105.players[0]!.supply.food
  let some s106p ← assertOk ctx "play Bakehouse 106" (step (reopen s105) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 106 }))) | return
  assertEq ctx "Bakehouse 106 cost 3 stone" s106p.players[0]!.supply.stone (st106 - 3)
  let some s106d ← assertOk ctx "Bakehouse 106 immediate bake 2 grain" (step s106p (.resolveChoice p0 (.bakeBread [(.card 106, 2)]))) | return
  assertEq ctx "Bakehouse 106 +10 food" s106d.players[0]!.supply.food (f106 + 10)

  -- 107 Lumber (passLeft + 3 wood), 108 Beehive (even rounds), 114 Duck Pond (3 rounds), 116 Granary (R8,10,12), 117 Greenhouse (R9,12)
  let w107 := s106d.players[0]!.supply.wood
  let some s107 ← assertOk ctx "play Lumber 107" (step (reopen s106d) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 107 }))) | return
  assertEq ctx "Lumber 107 +3 wood" s107.players[0]!.supply.wood (w107 + 3)
  assertTrue ctx "Lumber 107 passed left" (s107.players[1]!.handMinors.contains 107)
  let some s108 ← assertOk ctx "play Beehive 108 in R5" (step (reopen s107) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 108 }))) | return
  assertEq ctx "Beehive 108 schedules R6,8,10,12,14" (s108.players[0]!.scheduledFood.map Prod.fst) [6, 8, 10, 12, 14]
  let some s114 ← assertOk ctx "play Duck Pond 114 in R5" (step (reopen s108) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 114 }))) | return
  assertTrue ctx "Duck Pond 114 scheduled R6,7,8" (s114.players[0]!.scheduledFood.contains (7, 1))
  let some s116 ← assertOk ctx "play Granary 116 in R5" (step (reopen s114) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 116 }))) | return
  assertEq ctx "Granary 116 schedules R8,10,12 grain" (s116.players[0]!.scheduledResources.map (fun (r, _, _) => r)) [8, 10, 12]
  let some s117 ← assertOk ctx "play Greenhouse 117 in R5" (step (reopen s116) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 117 }))) | return
  assertEq ctx "Greenhouse 117 schedules [9,12]" s117.players[0]!.scheduledGreenhouse [9, 12]

  -- 111 Bread Paddle + 112 Bookshelf (+3 food before fee, bake after occ)
  let f112 := s117.players[0]!.supply.food
  let some s111p ← assertOk ctx "play occ 176 w/ Bookshelf 112 & Bread Paddle 111" (step (reopen s117) (.placeWorker p0 .occupationBasic (.playOccupation 176))) | return
  assertEq ctx "Bookshelf 112 +3 food (0 fee)" s111p.players[0]!.supply.food (f112 + 3)
  let some s111d ← assertOk ctx "Bread Paddle 111 bakes 1 grain -> 5 food" (step s111p (.resolveChoice p0 (.bakeBread [(.card 106, 1)]))) | return
  assertEq ctx "Bread Paddle 111 +5 food" s111d.players[0]!.supply.food (f112 + 8)

  -- 115 Swing Plough & 119 Crooked Plough (plow 3 on plow1Field, triggers 113 Flail & 70 Punner!)
  let some s119p ← assertOk ctx "Crooked Plough 119 plows 3 on plow1Field" (step (reopen s111d) (.placeWorker p0 .plow1Field (.plowField c20 [c21, c22]))) | return
  let some s113d ← assertOk ctx "Flail 113 passes bake" (step s119p (.resolveChoice p0 .pass)) | return
  let some s70k ← assertOk ctx "Punner 70 triggered by Crooked Plough 119" (step s113d (.resolveChoice p1 (.plowCoord c20))) | return
  assertEq ctx "Crooked Plough 119 fieldCount=3" s70k.players[0]!.farm.fieldCount 3
  assertEq ctx "Punner 70 P1 fieldCount=1" s70k.players[1]!.farm.fieldCount 1
  -- Swing Plough 115 rejected on roundPlowAndSow
  assertErr ctx "Swing Plough 115 blocked on roundPlowAndSow" (step (reopen s70k) (.placeWorker p0 .roundPlowAndSow (.plowAndSow (some c23) [] [] [c11, c12])))

  -- 121 Sawhorse (free stable in pasture, free 3rd/6th fence)
  let w121 := s70k.players[0]!.supply.wood
  let some s121s ← assertOk ctx "Sawhorse 121 free stable in pasture c24" (step (reopen s70k) (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [] [c24]))) | return
  assertEq ctx "Sawhorse 121 stable wood cost=0" s121s.players[0]!.supply.wood w121
  let e121 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨3, by decide⟩, .horiz ⟨3, by decide⟩ ⟨3, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨3, by decide⟩
  ]
  -- fencesInStock=11 -> startIdx=4, fences #5,#6,#7 -> #6 is free (1 wood saved)
  let some s121f ← assertOk ctx "Sawhorse 121 fences 5,6,7 (#6 free)" (step (reopen s121s) (.placeWorker p0 .roundFences (.buildFences e121))) | return
  assertEq ctx "Sawhorse 121 paid 2 wood for 3 fences" s121f.players[0]!.supply.wood (w121 - 2)

  -- 124 Yoke: counts all plow cards in play (63, 115, 119 = 3)
  let some s124p ← assertOk ctx "play Yoke 124" (step (reopen s121f) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 124 }))) | return
  let some s124a ← assertOk ctx "Yoke 124 plow 1 (c12 adj to c22)" (step s124p (.resolveChoice p0 (.plowCoord c12))) | return
  let some s124b ← assertOk ctx "Yoke 124 pass 2" (step s124a (.resolveChoice p0 .pass)) | return
  let some s124c ← assertOk ctx "Yoke 124 pass 3" (step s124b (.resolveChoice p0 .pass)) | return
  assertEq ctx "Yoke 124 fieldCount=4" s124c.players[0]!.farm.fieldCount 4
  -- Rake 76 cross-ref w/ Yoke 124 (needs 6 fields!)
  let pRakeYoke : PlayerState := { s124c.players[0]! with majors := [], playedOccupations := [], playedMinors := [76, 124] }
  assertEq ctx "Rake 76 w/ Yoke 124 and 4 fields -> 0 pts" pRakeYoke.scoreSummary.bonusPoints (0 : Int)

  -- 126 Landing Net (+2 food on reed1, cross-ref Fisherman 161 pays P0!)
  let s126r := { (reopen s124c) with
    spaces := (reopen s124c).spaces.map fun sp => if sp.id == .reed1 then { sp with accumulated := 1 } else if sp.id == .fishing then { sp with accumulated := 2 } else sp }
  let f126 := s126r.players[0]!.supply.food
  let some s126 ← assertOk ctx "reed1 w/ Landing Net 126" (step s126r (.placeWorker p0 .reed1)) | return
  assertEq ctx "Landing Net 126 +2 food on reed1" s126.players[0]!.supply.food (f126 + 2)
  let f126b := s126.players[0]!.supply.food
  let some s161p ← assertOk ctx "P1 Fisherman 161 prompts" (step { (reopen s126) with phase := .work p1 } (.placeWorker p1 .fishing)) | return
  let some s161d ← assertOk ctx "P1 Fisherman 161 doubles -> pays Landing Net 126 owner P0" (step s161p (.resolveChoice p1 (.fishermanDouble 2))) | return
  assertEq ctx "Fisherman 161 paid 1 food to Landing Net 126 owner P0" s161d.players[0]!.supply.food (f126b + 1)

  -- 122 Sawmill (return joinery) + cross-ref Plane (26): 1w->4f, 2w->5f; 109 Spit Roast; 110 Brewery; 120 House Goat; 123 Strongbox
  let some s122 ← assertOk ctx "play Sawmill 122 returning joinery" (step (reopen s161d) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 122 }))) | return
  let some s110 ← assertOk ctx "play Brewery 110" (step (reopen s122) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 110 }))) | return
  let sHarv := { (reopen s110) with
    phase := .harvestFeeding p0
    players := s110.players.modify 0 fun p => { p with usedHarvestCards := [], spitRoastUsed := false } }
  let fSpit := sHarv.players[0]!.supply.food
  let some sSpit ← assertOk ctx "Spit Roast 109 +1 food on harvest animal cook" (step sHarv (.convertToFood p0 (.cook .fireplace2 .sheep) 1)) | return
  assertEq ctx "Spit Roast 109 sheep(2)+spit(1)=3" sSpit.players[0]!.supply.food (fSpit + 3)
  let fBrew := sSpit.players[0]!.supply.food
  let some sBrew ← assertOk ctx "Brewery 110 harvest 1 grain->3 food" (step sSpit (.useHarvestCard p0 110)) | return
  assertEq ctx "Brewery 110 +3 food" sBrew.players[0]!.supply.food (fBrew + 3)
  let fSaw := sBrew.players[0]!.supply.food
  let wSaw := sBrew.players[0]!.supply.wood
  let some sSaw ← assertOk ctx "Sawmill 122 + Plane 26 (2 wood -> 5 food)" (step sBrew (.useHarvestCard p0 122 (.sawmill true))) | return
  assertEq ctx "Sawmill 122 + Plane 26 +5 food" sSaw.players[0]!.supply.food (fSaw + 5)
  assertEq ctx "Sawmill 122 + Plane 26 -2 wood" sSaw.players[0]!.supply.wood (wSaw - 2)
  -- House Goat 120 blocks pet slot even with Animal Tamer 306
  let pGoatTamer : PlayerState := { id := p0, playedMinors := [120], playedOccupations := [306] }
  assertTrue ctx "House Goat 120 forces housePetSlots=0 even w/ 306" (!canAccommodateWithMods pGoatTamer.capacityMods Farm.initial { sheep := 1 })
  -- Strongbox 123 (5 rooms -> +2 pts)
  let f5Rooms := Farm.initial.setCell c01 { tile := .room } |>.setCell c02 { tile := .room } |>.setCell c11 { tile := .room }
  let pBox : PlayerState := { id := p0, farm := f5Rooms, playedMinors := [123] }
  assertEq ctx "Wooden Strongbox 123 5 rooms -> +2 pts" pBox.scoreSummary.bonusPoints (2 : Int)

  -- 125 Broom: discards hand, draws 7 from minorDrawPile, optional play
  let some s125p ← assertOk ctx "play Broom 125" (step (reopen sSaw) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 125 }))) | return
  assertEq ctx "Broom 125 drew 7 cards" s125p.players[0]!.handMinors.length 7
  assertEq ctx "Broom 125 left 1 card in minorDrawPile" s125p.minorDrawPile.length 1
  let some s125d ← assertOk ctx "Broom 125 pass optional play" (step s125p (.resolveChoice p0 .pass)) | return
  assertTrue ctx "Broom 125 resolved cleanly" (s125d.phase == .work p1)

private def testKMinorsBatch2 (ctx : TestCtx) : IO Unit := do
  let c12 : Coord := ⟨⟨1, by decide⟩, ⟨2, by decide⟩⟩
  let base := GameState.init5p
  let s0 : GameState := {
    base with
    round := 5
    spaces := base.spaces
      |>.push { id := .roundMajorOrMinor }
      |>.push { id := .roundFamilyGrowth }
      |>.push { id := .roundSowAndBake }
    players := base.players
      |>.modify 0 (fun p => { p with
        availableWorkers := 2
        majors := [.fireplace2]
        playedOccupations := [157, 159, 160, 166]
        playedMinors := [21, 91, 127, 131, 133, 136, 139, 145, 146, 339]
        handMinors := [128, 129, 130, 132, 134, 135, 137, 138, 140, 141, 142, 143, 144]
        livestock := { sheep := 4, boar := 5, cattle := 3 }
        farm := { p.farm.setCell c20 { tile := .field (some (.grain, 2)) }
                         |>.setCell c21 { tile := .field (some (.vegetable, 2)) }
                         |>.setCell c22 { tile := .field (some (.grain, 2)) }
                         |>.setCell c01 { tile := .room } with
          houseType := .clay
          fences := #[
            .horiz ⟨0, by decide⟩ ⟨3, by decide⟩, .horiz ⟨0, by decide⟩ ⟨4, by decide⟩,
            .horiz ⟨1, by decide⟩ ⟨3, by decide⟩, .horiz ⟨1, by decide⟩ ⟨4, by decide⟩,
            .vert ⟨0, by decide⟩ ⟨3, by decide⟩, .vert ⟨0, by decide⟩ ⟨5, by decide⟩,
            .horiz ⟨2, by decide⟩ ⟨3, by decide⟩, .horiz ⟨2, by decide⟩ ⟨4, by decide⟩,
            .vert ⟨1, by decide⟩ ⟨3, by decide⟩, .vert ⟨1, by decide⟩ ⟨5, by decide⟩
          ] }
        supply := { wood := 15, clay := 15, reed := 5, stone := 15, food := 15, grain := 5, vegetable := 2 } })
      |>.modify 1 (fun p => { p with
        availableWorkers := 2
        supply := { wood := 5, clay := 5, reed := 2, stone := 2, food := 10, grain := 2, vegetable := 1 } })
  }
  let reopen (st : GameState) : GameState :=
    { st with
      phase := .work p0
      spaces := st.spaces.map (fun sp => { sp with occupants := [] })
      players := st.players.map (fun p => { p with availableWorkers := 2 }) }

  -- 145 Forest Pasture: unlimited boar!
  assertTrue ctx "Forest Pasture 145 holds 5 boar without pasture"
    (canAccommodateWithMods s0.players[0]!.capacityMods Farm.initial { boar := 5 })

  -- 127 Clapper + 139 Sleeping Corner (share occupied familyGrowth)
  let some sFamP1 ← assertOk ctx "P1 occupies roundFamilyGrowth? No, use P0 first then check Sleeping Corner"
    (step s0 (.placeWorker p0 .roundFamilyGrowth .familyGrowth)) | return
  assertEq ctx "Clapper 127 boosted grain field c20 2->3" (sFamP1.players[0]!.farm.getCell c20).tile (.field (some (.grain, 3)))
  let s139r := { (reopen sFamP1) with
    spaces := (reopen sFamP1).spaces.map fun sp => if sp.id == .roundFamilyGrowth then { sp with occupants := [p1] } else sp
    players := (reopen sFamP1).players.modify 0 fun p => { p with farm := p.farm.setCell c02 { tile := .room } } }
  assertTrue ctx "Sleeping Corner 139 allows sharing roundFamilyGrowth"
    ((step s139r (.placeWorker p0 .roundFamilyGrowth .familyGrowth)).isOk)

  -- 128 Cooking Hearth minor: return fireplace2, cook veg 1->3
  let some s128 ← assertOk ctx "play Cooking Hearth 128" (step (reopen sFamP1) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 128 }))) | return
  assertTrue ctx "fireplace2 returned by 128" (s128.availableMajors.contains .fireplace2)
  let f128 := s128.players[0]!.supply.food
  let some s128c ← assertOk ctx "Cooking Hearth 128 cooks 1 veg -> 3 food" (step s128 (.convertToFood p0 (.cookCard 128 .vegetable) 1)) | return
  assertEq ctx "Cooking Hearth 128 +3 food" s128c.players[0]!.supply.food (f128 + 3)

  -- 129 Corn Sheaf (passLeft +1 grain), 130 Herb Garden (5 rounds), 140 Swan Lake (5 rounds), 141 Boar Breeding (passLeft +1 boar), 142 Stone Cart (even rounds), 143 Stone Exchange (passLeft +2 stone)
  let g129 := s128c.players[0]!.supply.grain
  let some s129 ← assertOk ctx "play Corn Sheaf 129" (step (reopen s128c) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 129 }))) | return
  assertEq ctx "Corn Sheaf 129 +1 grain" s129.players[0]!.supply.grain (g129 + 1)
  assertTrue ctx "Corn Sheaf 129 passed left" (s129.players[1]!.handMinors.contains 129)
  let some s130 ← assertOk ctx "play Herb Garden 130" (step (reopen s129) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 130 }))) | return
  assertEq ctx "Herb Garden 130 scheduled 5 rounds" s130.players[0]!.scheduledFood.length 5
  let some s140 ← assertOk ctx "play Swan Lake 140" (step (reopen s130) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 140 }))) | return
  assertEq ctx "Swan Lake 140 scheduled +5 rounds" s140.players[0]!.scheduledFood.length 10
  let b141 := s140.players[0]!.livestock.boar
  let some s141 ← assertOk ctx "play Boar Breeding 141" (step (reopen s140) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 141 }))) | return
  assertEq ctx "Boar Breeding 141 +1 boar" s141.players[0]!.livestock.boar (b141 + 1)
  assertTrue ctx "Boar Breeding 141 passed left" (s141.players[1]!.handMinors.contains 141)
  let some s142 ← assertOk ctx "play Stone Cart 142" (step (reopen s141) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 142 }))) | return
  assertEq ctx "Stone Cart 142 scheduled even rounds R6,8,10,12,14" (s142.players[0]!.scheduledResources.map (fun (r, _, _) => r)) [6, 8, 10, 12, 14]
  let st143 := s142.players[0]!.supply.stone
  let some s143 ← assertOk ctx "play Stone Exchange 143" (step (reopen s142) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 143 }))) | return
  assertEq ctx "Stone Exchange 143 +2 stone" s143.players[0]!.supply.stone (st143 + 2)
  assertTrue ctx "Stone Exchange 143 passed left" (s143.players[1]!.handMinors.contains 143)

  -- 131 Clay Pit: +3 clay on dayLaborer
  let cl131 := s143.players[0]!.supply.clay
  let some s131 ← assertOk ctx "dayLaborer w/ Clay Pit 131" (step (reopen s143) (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "Clay Pit 131 +3 clay" s131.players[0]!.supply.clay (cl131 + 3)

  -- 132 Clay Hut Extension: passLeft + free room prompt
  let some s132p ← assertOk ctx "play Clay Hut Extension 132" (step (reopen s131) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 132 }))) | return
  assertTrue ctx "Clay Hut Ext 132 passed left" (s132p.players[1]!.handMinors.contains 132)
  let some s132d ← assertOk ctx "Clay Hut Ext 132 builds free room c02" (step s132p (.resolveChoice p0 (.buildFreeRoomCoord c02))) | return
  assertEq ctx "Clay Hut Ext 132 roomCount=4" s132d.players[0]!.farm.roomCount 4

  -- 134 Ox Team (3 plows max in R5)
  let some s134p ← assertOk ctx "play Ox Team 134" (step (reopen s132d) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 134 }))) | return
  let some s134a ← assertOk ctx "Ox Team 134 plow 1" (step s134p (.resolveChoice p0 (.plowCoord c23))) | return
  let some s134b ← assertOk ctx "Ox Team 134 pass 2" (step s134a (.resolveChoice p0 .pass)) | return
  let some s134c ← assertOk ctx "Ox Team 134 pass 3" (step s134b (.resolveChoice p0 .pass)) | return
  assertEq ctx "Ox Team 134 plowed c23" s134c.players[0]!.farm.fieldCount 4

  -- 137 Turnip Field (virtual veg + bonus sow prompt)
  let some s137p ← assertOk ctx "play Turnip Field 137" (step (reopen s134c) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 137 }))) | return
  let some s137d ← assertOk ctx "Turnip Field 137 bonus sow" (step s137p (.resolveChoice p0 (.sowFieldsChoice [] [137]))) | return
  assertEq ctx "Turnip Field 137 remaining=2" (s137d.players[0]!.cardStates.find? (·.cardId == 137)).get!.virtualFields.head!.remaining 2

  -- 138 Reed Hut (adds extra adult worker + food requirement!)
  let reqBefore138 := s137d.players[0]!.requiredFood
  let some s138 ← assertOk ctx "play Reed Hut 138" (step (reopen s137d) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 138 }))) | return
  assertTrue ctx "Reed Hut 138 member active" s138.players[0]!.reedHutMember
  assertEq ctx "Reed Hut 138 +2 requiredFood" s138.players[0]!.requiredFood (reqBefore138 + 2)

  -- 144 Mansion + cross-ref Thatcher 157 & Ladder 91 (reed 2->0) + overrides Half-timbered 21!
  let r144 := s138.players[0]!.supply.reed
  let some s144 ← assertOk ctx "play Mansion 144 w/ Thatcher 157 & Ladder 91" (step (reopen s138) (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 144 }))) | return
  assertEq ctx "Mansion 144 reed discounted 2->0 by 157+91" s144.players[0]!.supply.reed r144
  let pMan : PlayerState := { id := p0, farm := { s144.players[0]!.farm with houseType := .stone }, playedMinors := [21, 144] }
  assertEq ctx "Mansion 144 overrides Half-timbered 21 (4 rooms * 2 = 8)" pMan.scoreSummary.bonusPoints (8 : Int)

  -- 135 Horse (+2 pts if missing a livestock type)
  let pHorse : PlayerState := { id := p0, playedMinors := [135], livestock := { sheep := 1, cattle := 1 } }
  assertEq ctx "Horse 135 missing boar -> +2 pts" pHorse.scoreSummary.bonusPoints (2 : Int)

  -- 133 Milking Stool (3 cattle -> +2 food) & 146 Loom (4 sheep -> +2 food) on harvest field phase
  let s133r := { (reopen s144) with
    round := 7
    players := s144.players.map fun p =>
      if p.id == p0 then { p with availableWorkers := 1 } else { p with availableWorkers := 0 } }
  let f133 := s133r.players[0]!.supply.food
  let some s133 ← assertOk ctx "end R7 harvest triggers 133+146" (step s133r (.placeWorker p0 .dayLaborer)) | return
  -- dayLaborer(+2) + Milking Stool(+2) + Loom(+2) = +6 food
  assertEq ctx "133+146 harvest food +4 (+2 DL)" s133.players[0]!.supply.food (f133 + 6)

  -- 339 Pelts (slaughter 2 boar -> place 2 food on Pelts -> +2 bonus pts)
  let some sP1 ← assertOk ctx "cook 2 boar for Pelts 339" (step s133 (.convertToFood p0 (.cookCard 128 .boar) 2)) | return
  let some sP2 ← assertOk ctx "place 2 food on Pelts 339" (step sP1 (.useCardAbility p0 339 (.placePeltsFood 2))) | return
  assertEq ctx "Pelts 339 peltsFood=2" (sP2.players[0]!.getCardCounter 339 "peltsFood") 2

  -- 136 Brushwood Roof: room build with 0 reed substitutes wood!
  let s136base := reopen sP2
  let s136r := { s136base with
    players := s136base.players.modify 0 fun p => { p with playedMinors := [136], playedOccupations := [], supply := { wood := 10, clay := 10, reed := 0 } } }
  let some s136 ← assertOk ctx "136 Brushwood Roof substitutes wood for reed"
    (step s136r (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [c12] []))) | return
  assertEq ctx "Brushwood Roof 136 paid 2 wood for 2 reed" s136.players[0]!.supply.wood 8

private def testKOccupationsBatch1 (ctx : TestCtx) : IO Unit := do
  let p0 : PlayerId := ⟨0, by decide⟩
  let p1 : PlayerId := ⟨1, by decide⟩
  let c01 : Coord := ⟨⟨0, by decide⟩, ⟨1, by decide⟩⟩
  let c12 : Coord := ⟨⟨1, by decide⟩, ⟨2, by decide⟩⟩
  let c20 : Coord := ⟨⟨2, by decide⟩, ⟨0, by decide⟩⟩
  let c21 : Coord := ⟨⟨2, by decide⟩, ⟨1, by decide⟩⟩
  let c22 : Coord := ⟨⟨2, by decide⟩, ⟨2, by decide⟩⟩
  let base0 := GameState.init5p
  let reopen (s : GameState) : GameState :=
    { s with phase := .work p0, choiceQueue := [], resumeTurnAfterPlayer := none, resumePhase := none, pendingRoundEnd := false, pendingWorkEnd := false,
             spaces := s.spaces.map (fun sp => { sp with occupants := [] }),
             players := s.players.map (fun p => { p with availableWorkers := 2 }) }
  let pushSp (s : GameState) (sid : ActionSpaceId) (acc : Nat := 0) : GameState :=
    if s.spaces.any (·.id == sid) then s else { s with spaces := s.spaces.push { id := sid, accumulated := acc } }

  -- 266 Serf: +1 grain before sowAndBake OR trade 1 grain -> 1 veg
  let s266 := pushSp { base0 with
    round := 5
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [266]
      supply := { grain := 1 }
      farm := p.farm.setCell c20 { tile := .field none } } } .roundSowAndBake
  let some s266a ← assertOk ctx "266 Serf +1 grain"
    (step s266 (.placeWorker p0 .roundSowAndBake (.sowAndBake [(c20, .grain)] [] [] [] false))) | return
  assertEq ctx "266 Serf grain=1 after +1 and sow" s266a.players[0]!.supply.grain 1
  let some s266b ← assertOk ctx "266 Serf trade grain->veg"
    (step s266 (.placeWorker p0 .roundSowAndBake (.sowAndBake [] [] [] [] true))) | return
  assertEq ctx "266 Serf veg=1 after trade" s266b.players[0]!.supply.vegetable 1
  assertEq ctx "266 Serf grain=0 after trade" s266b.players[0]!.supply.grain 0

  -- 267 Adoptive Parents: pay 1 food after family growth -> immediate worker
  let s267 := pushSp { base0 with
    round := 5
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [267]
      supply := { food := 3 }
      farm := p.farm.setCell c01 { tile := .room } } } .roundFamilyGrowth
  let some s267a ← assertOk ctx "267 Adoptive Parents prompt"
    (step s267 (.placeWorker p0 .roundFamilyGrowth .familyGrowth)) | return
  assertEq ctx "267 Adoptive Parents awaiting confirm" (match s267a.phase with | .awaitingChoice pr => pr.sourceCard == 267 | _ => false) true
  let some s267b ← assertOk ctx "267 Adoptive Parents confirm"
    (step s267a (.resolveChoice p0 .confirm)) | return
  assertEq ctx "267 Adoptive Parents food=2" s267b.players[0]!.supply.food 2
  assertEq ctx "267 Adoptive Parents newborns=0" s267b.players[0]!.newborns 0
  assertEq ctx "267 Adoptive Parents workers=2 (2-1+1)" s267b.players[0]!.availableWorkers 2

  -- 268 Pieceworker: buy +1 wood for 1 food; +1 veg for 2 food
  let s268 := pushSp { base0 with
    players := base0.players.modify 0 fun p => { p with playedOccupations := [268], supply := { food := 3 } } } .roundVegetable
  let some s268a ← assertOk ctx "268 Pieceworker wood prompt"
    (step s268 (.placeWorker p0 .wood3)) | return
  assertEq ctx "268 prompts wood" (match s268a.phase with | .awaitingChoice pr => pr.sourceCard == 268 && pr.options.contains (.pieceworkerBuy .wood) | _ => false) true
  let some s268b ← assertOk ctx "268 buy wood" (step s268a (.resolveChoice p0 (.pieceworkerBuy .wood))) | return
  assertEq ctx "268 wood=4" s268b.players[0]!.supply.wood 4
  assertEq ctx "268 food=2" s268b.players[0]!.supply.food 2
  let some s268c ← assertOk ctx "268 Pieceworker veg prompt" (step (reopen s268b) (.placeWorker p0 .roundVegetable)) | return
  let some s268d ← assertOk ctx "268 buy veg" (step s268c (.resolveChoice p0 (.pieceworkerBuy .vegetable))) | return
  assertEq ctx "268 veg=2" s268d.players[0]!.supply.vegetable 2
  assertEq ctx "268 food=0" s268d.players[0]!.supply.food 0

  -- 269 Acrobat: TP food mode -> pendingWorkEnd move to unoccupied take1Grain
  let s269 := { base0 with
    round := 2
    spaces := base0.spaces.map (fun sp => if sp.id == .build1RoomOrTravelingPlayers then { sp with accumulated := 2 } else sp)
    players := base0.players.map fun p =>
      if p.id == p0 then { p with playedOccupations := [269], availableWorkers := 1 }
      else { p with availableWorkers := 0 } }
  let some s269a ← assertOk ctx "269 Acrobat TP triggers move prompt"
    (step s269 (.placeWorker p0 .build1RoomOrTravelingPlayers .none)) | return
  assertEq ctx "269 awaiting Acrobat" (match s269a.phase with | .awaitingChoice pr => pr.sourceCard == 269 && pr.options.contains (.acrobatMove .take1Grain) | _ => false) true
  assertEq ctx "269 pendingWorkEnd=true" s269a.pendingWorkEnd true
  let some s269b ← assertOk ctx "269 Acrobat move to take1Grain"
    (step s269a (.resolveChoice p0 (.acrobatMove .take1Grain .none))) | return
  assertEq ctx "269 gained grain=1" s269b.players[0]!.supply.grain 1
  assertEq ctx "269 advanced to round 3" s269b.round 3

  -- 270 Wet Nurse: build room -> pay 1 food to grow newborn
  let s270 := { base0 with
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [270]
      supply := { wood := 5, reed := 2, food := 3 } } }
  let some s270a ← assertOk ctx "270 Wet Nurse build room prompt"
    (step s270 (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [c01] []))) | return
  assertEq ctx "270 awaiting Wet Nurse" (match s270a.phase with | .awaitingChoice pr => pr.sourceCard == 270 | _ => false) true
  let some s270b ← assertOk ctx "270 Wet Nurse grow 1" (step s270a (.resolveChoice p0 (.wetNurseGrow 1))) | return
  assertEq ctx "270 family=3" s270b.players[0]!.familyMembers 3
  assertEq ctx "270 newborns=1" s270b.players[0]!.newborns 1
  assertEq ctx "270 food=2" s270b.players[0]!.supply.food 2

  -- 271 Educator: opponent plays occ -> P1 prompted (fee 3 for <3 occs)
  let s271 := { base0 with
    players := base0.players.map fun p =>
      if p.id == p0 then { p with handOccupations := [266], supply := { food := 5 } }
      else if p.id == p1 then { p with playedOccupations := [271], handOccupations := [267], supply := { food := 5 } }
      else p }
  let some s271a ← assertOk ctx "271 Educator triggers on opp occ"
    (step s271 (.placeWorker p0 .occupationBasic (.playOccupation 266))) | return
  assertEq ctx "271 awaiting P1" (match s271a.phase with | .awaitingChoice pr => pr.sourceCard == 271 && pr.player == p1 | _ => false) true
  let some s271b ← assertOk ctx "271 P1 plays occ for 3 food"
    (step s271a (.resolveChoice p1 (.playOccupation 267))) | return
  assertTrue ctx "271 P1 now has 267" (s271b.players[1]!.hasCard 267)
  assertEq ctx "271 P1 paid 3 food" s271b.players[1]!.supply.food 2

  -- 272 Frame Builder: renovate clay with 1 short substituted by 1 wood; room clay short by 2 substituted by 1 wood
  let s272 := pushSp { base0 with
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [272]
      supply := { clay := 1, wood := 2, reed := 1 } } } .roundRenovation1
  let some s272a ← assertOk ctx "272 Frame Builder renovate"
    (step s272 (.placeWorker p0 .roundRenovation1 .none)) | return
  assertEq ctx "272 renovated to clay" s272a.players[0]!.farm.houseType .clay
  assertEq ctx "272 paid 1 wood sub" s272a.players[0]!.supply.wood 1
  let s272r := { reopen s272a with
    players := s272a.players.modify 0 fun p => { p with supply := { clay := 3, wood := 1, reed := 2 } } }
  let some s272b ← assertOk ctx "272 Frame Builder room"
    (step s272r (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [c01] []))) | return
  assertEq ctx "272 built room=3" s272b.players[0]!.farm.roomCount 3
  assertEq ctx "272 used 1 wood for 2 clay" s272b.players[0]!.supply.wood 0

  -- 273 Basin Maker + 280 Tanner: cook 2 boar + 2 cattle -> Basin Maker stores 4 wood (2 pts: 1,4 excluded) + Tanner (1+1=2 pts)
  let s273 := { base0 with
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [273, 280]
      majors := [.fireplace2]
      livestock := { boar := 2, cattle := 2 }
      supply := { wood := 4 } } }
  let some s273a ← assertOk ctx "273+280 cook 2 boar" (step s273 (.convertToFood p0 (.cook .fireplace2 .boar) 2)) | return
  let some s273b ← assertOk ctx "273+280 cook 2 cattle" (step s273a (.convertToFood p0 (.cook .fireplace2 .cattle) 2)) | return
  let some s273c ← assertOk ctx "273 Basin Maker place 4 wood" (step s273b (.useCardAbility p0 273 (.placeBasinWood 4))) | return
  assertEq ctx "273 woodStored=4" (s273c.players[0]!.getCardCounter 273 "woodStored") 4
  assertEq ctx "280 tannerBoar=2" (s273c.players[0]!.getCardCounter 280 "tannerBoar") 2
  assertEq ctx "280 tannerCattle=2" (s273c.players[0]!.getCardCounter 280 "tannerCattle") 2
  -- Bonus = Basin Maker (4 -> 2pts) + Tanner (boar 2 -> 1pt, cattle 2 -> 1pt) = 4 pts
  assertEq ctx "273+280 endgame bonus=4" (cardEndgameBonus s273c.players[0]!) 4

  -- 274 Organic Farmer + 145 Forest Pasture: Forest Pasture with 1 boar (+1) + 2-cell pasture cap=4 with sheep (+1) = +2
  let edges274 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨1, by decide⟩, .horiz ⟨2, by decide⟩ ⟨2, by decide⟩,
    .horiz ⟨3, by decide⟩ ⟨1, by decide⟩, .horiz ⟨3, by decide⟩ ⟨2, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨1, by decide⟩, .vert ⟨2, by decide⟩ ⟨3, by decide⟩
  ]
  let p274 := { base0.players[0]! with
    playedOccupations := [274]
    playedMinors := [145]
    livestock := { boar := 1, sheep := 1 }
    farm := { base0.players[0]!.farm with fences := edges274.toArray } }
  assertEq ctx "274 Organic Farmer + 145 Forest Pasture bonus=2" (cardEndgameBonus p274) 2

  -- 275 Perpetual Student: draws deterministically from hand + gains 3 food before paying fee
  let s275 := { base0 with
    round := 3
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [275]
      occupationsCount := 1
      handOccupations := [266]
      supply := { food := 0 } } }
  let some s275a ← assertOk ctx "275 Perpetual Student play"
    (step s275 (.placeWorker p0 .occupationBasic (.playOccupation 266 { usePerpetualStudent := true }))) | return
  assertTrue ctx "275 played 266" (s275a.players[0]!.hasCard 266)
  assertEq ctx "275 food=2 (0+3-1)" s275a.players[0]!.supply.food 2

  -- 276 Constable: on-play wood at R5 (rem=9 -> 4 wood) + 0-neg bonus (+5)
  let s276 := { base0 with
    round := 5
    players := base0.players.modify 0 fun p => { p with handOccupations := [276] } }
  let some s276a ← assertOk ctx "276 Constable play"
    (step s276 (.placeWorker p0 .occupationBasic (.playOccupation 276))) | return
  assertEq ctx "276 wood=4 at R5" s276a.players[0]!.supply.wood 4
  let fullFarm := { Farm.initial with
    houseType := .stone
    fences := edges274.toArray
    cells := Farm.initial.cells.mapIdx fun i cell =>
      let r := i / 5; let c := i % 5
      if (r == 0 && c == 0) || (r == 1 && c == 0) then { tile := .room }
      else if (r == 2 && c == 1) || (r == 2 && c == 2) then { tile := .pasture }
      else { tile := .field none } }
  let p276Full := { s276a.players[0]! with
    farm := fullFarm
    supply := { grain := 1, vegetable := 1 }
    livestock := { sheep := 1, boar := 1, cattle := 1 }
    beggingCards := 0 }
  let pls276 := s276a.players.set! 0 p276Full
  let s276Base := p276Full.scoreSummary
  let s276InGame := p276Full.scoreSummaryInGame pls276
  assertEq ctx "276 Constable +5 bonus for 0 neg" (s276InGame.bonusPoints - s276Base.bonusPoints) 5

  -- 277 Manufacturer: clay house -> joinery in minor slot with 2 resources discounted
  let s277 := { base0 with
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [277]
      farm := { p.farm with houseType := .clay }
      supply := { wood := 2, stone := 0 } } }
  let some s277a ← assertOk ctx "277 Manufacturer joinery in minor slot"
    (step s277 (.placeWorker p0 .startingPlayerAndMinor
      (.startingPlayer none (some { id := .joinery, discountRes2 := [.stone, .stone] })))) | return
  assertTrue ctx "277 owns joinery" (s277a.players[0]!.majors.contains .joinery)
  assertEq ctx "277 paid 2 wood, 0 stone" s277a.players[0]!.supply.wood 0

  -- 278 Forester: 3 wood virtual slots, excluded from Fieldsman crop count
  let s278 := pushSp { base0 with
    round := 5
    players := base0.players.modify 0 fun p => { p with handOccupations := [278], supply := { wood := 1 } } } .roundSowAndBake
  let some s278a ← assertOk ctx "278 Forester play" (step s278 (.placeWorker p0 .occupationBasic (.playOccupation 278))) | return
  assertEq ctx "278 has 3 virtual slots" ((s278a.players[0]!.cardStates.find? (·.cardId == 278)).map (·.virtualFields.length)) (some 3)
  let some s278b ← assertOk ctx "278 Forester sow wood"
    (step (reopen s278a) (.placeWorker p0 .roundSowAndBake (.sowAndBake [] [] [278]))) | return
  assertEq ctx "278 remaining=3 on slot 0" ((s278b.players[0]!.cardStates.find? (·.cardId == 278)).map (fun cs => cs.virtualFields[0]!.remaining)) (some 3)

  -- 279 Scholar: start-of-round prompt in stone house
  let s279 := { base0 with
    round := 2
    players := base0.players.map fun p =>
      if p.id == p0 then { p with
        playedOccupations := [279]
        handOccupations := [266]
        availableWorkers := 1
        supply := { food := 2 }
        farm := { p.farm with houseType := .stone } }
      else { p with availableWorkers := 0 } }
  let some s279a ← assertOk ctx "279 Scholar triggers next round prompt" (step s279 (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "279 awaiting Scholar" (match s279a.phase with | .awaitingChoice pr => pr.sourceCard == 279 | _ => false) true
  let some s279b ← assertOk ctx "279 Scholar plays occ for 1 food" (step s279a (.resolveChoice p0 (.playOccupation 266))) | return
  assertTrue ctx "279 has 266" (s279b.players[0]!.hasCard 266)

  -- 281 Traveling Salesman: any major in minor slot + 2nd minor on roundMajorOrMinor
  let s281 := pushSp { base0 with
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [281]
      handMinors := [12, 13]
      supply := { clay := 2, wood := 2 } } } .roundMajorOrMinor
  let some s281a ← assertOk ctx "281 Salesman major in minor slot"
    (step s281 (.placeWorker p0 .startingPlayerAndMinor (.startingPlayer none (some { id := .fireplace2 })))) | return
  assertTrue ctx "281 owns fireplace2" (s281a.players[0]!.majors.contains .fireplace2)
  let s281r := { reopen s281a with
    players := s281a.players.modify 0 fun p => { p with supply := { wood := 4, clay := 4 } } }
  let some s281b ← assertOk ctx "281 Salesman double minor prompt"
    (step s281r (.placeWorker p0 .roundMajorOrMinor (.playMinor { cardId := 12 }))) | return
  assertEq ctx "281 awaiting 2nd minor" (match s281b.phase with | .awaitingChoice pr => pr.sourceCard == 281 | _ => false) true

private def testKOccupationsBatch2 (ctx : TestCtx) : IO Unit := do
  let p0 : PlayerId := ⟨0, by decide⟩
  let c01 : Coord := ⟨⟨0, by decide⟩, ⟨1, by decide⟩⟩
  let c20 : Coord := ⟨⟨2, by decide⟩, ⟨0, by decide⟩⟩
  let c21 : Coord := ⟨⟨2, by decide⟩, ⟨1, by decide⟩⟩
  let base0 := GameState.init5p
  let reopen (s : GameState) : GameState :=
    { s with phase := .work p0, choiceQueue := [], resumeTurnAfterPlayer := none, resumePhase := none, pendingRoundEnd := false, pendingWorkEnd := false,
             spaces := s.spaces.map (fun sp => { sp with occupants := [] }),
             players := s.players.map (fun p => { p with availableWorkers := 2 }) }
  let pushSp (s : GameState) (sid : ActionSpaceId) (acc : Nat := 0) : GameState :=
    if s.spaces.any (·.id == sid) then s else { s with spaces := s.spaces.push { id := sid, accumulated := acc } }

  -- 282 House Steward: on-play wood 4 at R5 + +3 tied-max rooms bonus
  let s282 := { base0 with
    round := 5
    players := base0.players.modify 0 fun p => { p with handOccupations := [282], farm := p.farm.setCell c01 { tile := .room } } }
  let some s282a ← assertOk ctx "282 House Steward play"
    (step s282 (.placeWorker p0 .occupationBasic (.playOccupation 282))) | return
  assertEq ctx "282 wood=4 at R5" s282a.players[0]!.supply.wood 4
  let p282 := s282a.players[0]!
  assertEq ctx "282 +3 bonus for max rooms" ((p282.scoreSummaryInGame s282a.players).bonusPoints - p282.scoreSummary.bonusPoints) 3
  assertEq ctx "282 other player (2 rooms) gets 0" ((s282a.players[1]!.scoreSummaryInGame s282a.players).bonusPoints - s282a.players[1]!.scoreSummary.bonusPoints) 0

  -- 283 Wood Deliveryman: schedules wood on R8..14
  let s283 := { base0 with
    round := 6
    players := base0.players.modify 0 fun p => { p with handOccupations := [283] } }
  let some s283a ← assertOk ctx "283 Wood Deliveryman play"
    (step s283 (.placeWorker p0 .occupationBasic (.playOccupation 283))) | return
  assertEq ctx "283 scheduled 7 wood (R8..14)" s283a.players[0]!.scheduledResources.length 7

  -- 284 Wood Distributor: +2 wood on play + start-of-round distribute 3 from wood3 -> +1 bonusWood on clay1/reed1/fishing
  let s284 := { base0 with
    round := 1
    spaces := base0.spaces.map (fun sp => if sp.id == .wood3 then { sp with accumulated := 3 } else sp)
    players := base0.players.map fun p =>
      if p.id == p0 then { p with handOccupations := [284], availableWorkers := 1 }
      else { p with availableWorkers := 0 } }
  let some s284a ← assertOk ctx "284 Wood Distributor play & end R1"
    (step s284 (.placeWorker p0 .occupationBasic (.playOccupation 284))) | return
  assertEq ctx "284 gained 2 wood on play" s284a.players[0]!.supply.wood 2
  assertEq ctx "284 awaiting distributeWood prompt" (match s284a.phase with | .awaitingChoice pr => pr.sourceCard == 284 | _ => false) true
  let some s284b ← assertOk ctx "284 distribute 1 each"
    (step s284a (.resolveChoice p0 (.distributeWood 1))) | return
  let claySp := s284b.spaces.find? (·.id == .clay1)
  let reedSp := s284b.spaces.find? (·.id == .reed1)
  let fishSp := s284b.spaces.find? (·.id == .fishing)
  assertEq ctx "284 clay1 bonusWood=1" (claySp.map (·.bonusWood)) (some 1)
  assertEq ctx "284 reed1 bonusWood=1" (reedSp.map (·.bonusWood)) (some 1)
  assertEq ctx "284 fishing bonusWood=1" (fishSp.map (·.bonusWood)) (some 1)

  -- 285 Tinsmith: 1 clay -> 1 food; with Well built, 2 clay -> 3 food
  let s285 := { base0 with
    players := base0.players.modify 0 fun p => { p with playedOccupations := [285], supply := { clay := 3, food := 0 } } }
  let some s285a ← assertOk ctx "285 Tinsmith 1 clay -> 1 food"
    (step s285 (.convertToFood p0 (.tinsmithClay false) 1)) | return
  assertEq ctx "285 clay=2, food=1" (s285a.players[0]!.supply.clay, s285a.players[0]!.supply.food) (2, 1)
  let s285well := { s285a with
    availableMajors := s285a.availableMajors.erase .well
    players := s285a.players.modify 1 fun p => { p with majors := [.well] } }
  let some s285b ← assertOk ctx "285 Tinsmith well pair 2 clay -> 3 food"
    (step s285well (.convertToFood p0 (.tinsmithClay true) 1)) | return
  assertEq ctx "285 well pair clay=0, food=4" (s285b.players[0]!.supply.clay, s285b.players[0]!.supply.food) (0, 4)

  -- 286 Smallholder: cap-2 pasture holds 3 + +1 crop when fieldCount <= 2
  let edges1Cell : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨0, by decide⟩, .horiz ⟨3, by decide⟩ ⟨0, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨0, by decide⟩, .vert ⟨2, by decide⟩ ⟨1, by decide⟩
  ]
  let p286 := { base0.players[0]! with
    playedOccupations := [286]
    farm := { base0.players[0]!.farm with fences := edges1Cell.toArray } }
  assertTrue ctx "286 Smallholder holds 3 sheep in 1-cell pasture" (canAccommodateWithMods p286.capacityMods p286.farm { sheep := 3 })
  let s286 := pushSp { base0 with
    round := 5
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [286]
      supply := { grain := 1 }
      farm := p.farm.setCell c20 { tile := .field none } } } .roundSowAndBake
  let some s286a ← assertOk ctx "286 Smallholder sow +1 grain"
    (step s286 (.placeWorker p0 .roundSowAndBake (.sowAndBake [(c20, .grain)] []))) | return
  assertEq ctx "286 field has 4 grain (3+1)" (match (s286a.players[0]!.farm.getCell c20).tile with | .field (some (.grain, n)) => n | _ => 0) 4

  -- 287 Storehouse Clerk: start of round stone>=5/reed>=6/clay>=7/wood>=8 -> +1 each
  let s287 := { base0 with
    round := 2
    players := base0.players.map fun p =>
      if p.id == p0 then { p with
        playedOccupations := [287]
        availableWorkers := 1
        supply := { stone := 5, reed := 6, clay := 7, wood := 8 } }
      else { p with availableWorkers := 0 } }
  let some s287a ← assertOk ctx "287 Storehouse Clerk start of R3" (step s287 (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "287 gained +1 each" (s287a.players[0]!.supply.stone, s287a.players[0]!.supply.reed, s287a.players[0]!.supply.clay, s287a.players[0]!.supply.wood) (6, 7, 8, 9)

  -- 288 Storehouse Keeper: reedStoneWood -> prompt clay or grain
  let s288 := pushSp { base0 with
    players := base0.players.modify 0 fun p => { p with playedOccupations := [288] } } .reedStoneWood 1
  let some s288a ← assertOk ctx "288 Storehouse Keeper prompt" (step s288 (.placeWorker p0 .reedStoneWood)) | return
  let some s288b ← assertOk ctx "288 choose clay" (step s288a (.resolveChoice p0 (.chooseResource .clay))) | return
  assertEq ctx "288 clay=1" s288b.players[0]!.supply.clay 1

  -- 289 Countryman: take1Grain -> pendingWorkEnd move to roundSowAndBake
  let s289 := pushSp { base0 with
    round := 2
    players := base0.players.map fun p =>
      if p.id == p0 then { p with
        playedOccupations := [289]
        availableWorkers := 1
        farm := p.farm.setCell c20 { tile := .field none } }
      else { p with availableWorkers := 0 } } .roundSowAndBake
  let some s289a ← assertOk ctx "289 Countryman triggers move prompt" (step s289 (.placeWorker p0 .take1Grain)) | return
  assertEq ctx "289 awaiting Countryman" (match s289a.phase with | .awaitingChoice pr => pr.sourceCard == 289 && pr.options.contains (.countrymanMove .roundSowAndBake) | _ => false) true
  let some s289b ← assertOk ctx "289 move to roundSowAndBake"
    (step s289a (.resolveChoice p0 (.countrymanMove .roundSowAndBake (.sowAndBake [(c20, .grain)] [])))) | return
  assertEq ctx "289 sowed grain on c20" (match (s289b.players[0]!.farm.getCell c20).tile with | .field (some (.grain, 3)) => true | _ => false) true
  assertEq ctx "289 advanced to R3" s289b.round 3

  -- 290 Clay Worker: +1 clay on wood3 and clay1
  let s290 := { base0 with
    players := base0.players.modify 0 fun p => { p with playedOccupations := [290] } }
  let some s290a ← assertOk ctx "290 Clay Worker on wood3" (step s290 (.placeWorker p0 .wood3)) | return
  assertEq ctx "290 clay=1 on wood3" s290a.players[0]!.supply.clay 1

  -- 291 Lover: costs 4 food, immediate growFamily without room
  let s291 := { base0 with
    players := base0.players.modify 0 fun p => { p with handOccupations := [291], supply := { food := 5 } } }
  let some s291a ← assertOk ctx "291 Lover play" (step s291 (.placeWorker p0 .occupationBasic (.playOccupation 291))) | return
  assertEq ctx "291 family=3 without room" s291a.players[0]!.familyMembers 3
  assertEq ctx "291 food=1 (5-4)" s291a.players[0]!.supply.food 1

  -- 292 Market Woman: +2 grain on veg gain
  let s292 := pushSp { base0 with
    players := base0.players.modify 0 fun p => { p with playedOccupations := [292] } } .roundVegetable
  let some s292a ← assertOk ctx "292 Market Woman on roundVegetable" (step s292 (.placeWorker p0 .roundVegetable)) | return
  assertEq ctx "292 veg=1, grain=2" (s292a.players[0]!.supply.vegetable, s292a.players[0]!.supply.grain) (1, 2)

  -- 293 Ploughman: schedules R+4, R+7, R+10 plows; start-of-round 1 food -> plow
  let s293 := { base0 with
    round := 2
    players := base0.players.modify 0 fun p => { p with handOccupations := [293] } }
  let some s293a ← assertOk ctx "293 Ploughman play" (step s293 (.placeWorker p0 .occupationBasic (.playOccupation 293))) | return
  assertEq ctx "293 scheduled [6,9,12]" s293a.players[0]!.scheduledPlows [6, 9, 12]
  let s293r := { reopen s293a with
    round := 5
    players := s293a.players.map fun p =>
      if p.id == p0 then { p with availableWorkers := 1, supply := { food := 2 } }
      else { p with availableWorkers := 0 } }
  let some s293b ← assertOk ctx "293 Ploughman prompt at start of R6" (step s293r (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "293 awaiting Ploughman" (match s293b.phase with | .awaitingChoice pr => pr.sourceCard == 293 | _ => false) true
  let some s293c ← assertOk ctx "293 plow c20" (step s293b (.resolveChoice p0 (.plowCoord c20))) | return
  assertEq ctx "293 c20 is empty field" (s293c.players[0]!.farm.getCell c20).tile (.field none)

  -- 294 Brushwood Collector: substitutes ALL required reed (2) with 1 wood on room build
  let s294 := { base0 with
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [294]
      supply := { wood := 6, reed := 0 } } }
  let some s294a ← assertOk ctx "294 Brushwood Collector room build"
    (step s294 (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [c01] []))) | return
  assertEq ctx "294 paid 6 wood (5+1 for 2 reed)" s294a.players[0]!.supply.wood 0
  assertEq ctx "294 room count=3" s294a.players[0]!.farm.roomCount 3

  -- 295 Cattle Breeder: +1 cattle on play + R12 end breeding
  let edges295 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨0, by decide⟩, .horiz ⟨2, by decide⟩ ⟨1, by decide⟩,
    .horiz ⟨3, by decide⟩ ⟨0, by decide⟩, .horiz ⟨3, by decide⟩ ⟨1, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨0, by decide⟩, .vert ⟨2, by decide⟩ ⟨2, by decide⟩
  ]
  let s295 := { base0 with
    round := 12
    players := base0.players.map fun p =>
      if p.id == p0 then { p with
        handOccupations := [295]
        livestock := { cattle := 1 }
        availableWorkers := 1
        farm := { p.farm with fences := edges295.toArray } }
      else { p with availableWorkers := 0 } }
  let some s295a ← assertOk ctx "295 Cattle Breeder play & R12 end breed"
    (step s295 (.placeWorker p0 .occupationBasic (.playOccupation 295))) | return
  assertEq ctx "295 cattle=3 (1+1 on play+1 R12 breed)" s295a.players[0]!.livestock.cattle 3

  -- 296 Seed Seller: +1 grain on play + +1 grain on take1Grain
  let s296 := { base0 with
    players := base0.players.modify 0 fun p => { p with handOccupations := [296] } }
  let some s296a ← assertOk ctx "296 Seed Seller play" (step s296 (.placeWorker p0 .occupationBasic (.playOccupation 296))) | return
  assertEq ctx "296 grain=1 on play" s296a.players[0]!.supply.grain 1
  let some s296b ← assertOk ctx "296 Seed Seller take1Grain" (step (reopen s296a) (.placeWorker p0 .take1Grain)) | return
  assertEq ctx "296 grain=3 (1+1+1)" s296b.players[0]!.supply.grain 3

  -- 297 Sheep Farmer: +1 sheep on roundSheep + trade 3 sheep -> 1 boar + 1 cattle
  let edges297 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨0, by decide⟩, .horiz ⟨2, by decide⟩ ⟨1, by decide⟩,
    .horiz ⟨3, by decide⟩ ⟨0, by decide⟩, .horiz ⟨3, by decide⟩ ⟨1, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨0, by decide⟩, .vert ⟨2, by decide⟩ ⟨2, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨1, by decide⟩
  ]
  let s297 := pushSp { base0 with
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [297]
      livestock := { sheep := 1 }
      farm := { p.farm with fences := edges297.toArray } } } .roundSheep 1
  let some s297a ← assertOk ctx "297 Sheep Farmer roundSheep" (step s297 (.placeWorker p0 .roundSheep)) | return
  assertEq ctx "297 sheep=3 (1+1+1)" s297a.players[0]!.livestock.sheep 3
  let some s297b ← assertOk ctx "297 Sheep Farmer trade 3 sheep" (step s297a (.useCardAbility p0 297 .sheepFarmerTrade)) | return
  assertEq ctx "297 sheep=0, boar=1, cattle=1" (s297b.players[0]!.livestock.sheep, s297b.players[0]!.livestock.boar, s297b.players[0]!.livestock.cattle) (0, 1, 1)

private def testKOccupationsBatch3 (ctx : TestCtx) : IO Unit := do
  let p0 : PlayerId := ⟨0, by decide⟩
  let p1 : PlayerId := ⟨1, by decide⟩
  let p2 : PlayerId := ⟨2, by decide⟩
  let p3 : PlayerId := ⟨3, by decide⟩
  let c01 : Coord := ⟨⟨0, by decide⟩, ⟨1, by decide⟩⟩
  let c20 : Coord := ⟨⟨2, by decide⟩, ⟨0, by decide⟩⟩
  let c21 : Coord := ⟨⟨2, by decide⟩, ⟨1, by decide⟩⟩
  let base0 := GameState.init5p
  let reopen (s : GameState) : GameState :=
    { s with phase := .work p0, choiceQueue := [], resumeTurnAfterPlayer := none, resumePhase := none, pendingRoundEnd := false, pendingWorkEnd := false,
             spaces := s.spaces.map (fun sp => { sp with occupants := [] }),
             players := s.players.map (fun p => { p with availableWorkers := 2 }) }
  let pushSp (s : GameState) (sid : ActionSpaceId) (acc : Nat := 0) : GameState :=
    if s.spaces.any (·.id == sid) then s else { s with spaces := s.spaces.push { id := sid, accumulated := acc } }

  -- 298 Shepherd Boy: stone house schedules 1 sheep for all future rounds (once)
  let s298 := { base0 with
    round := 10
    players := base0.players.modify 0 fun p => { p with handOccupations := [298], farm := { p.farm with houseType := .stone } } }
  let some s298a ← assertOk ctx "298 Shepherd Boy play with stone house"
    (step s298 (.placeWorker p0 .occupationBasic (.playOccupation 298))) | return
  assertEq ctx "298 scheduled 4 sheep (R11..14)" s298a.players[0]!.scheduledAnimals.length 4
  assertTrue ctx "298 marked usedOnce" (s298a.players[0]!.isCardUsedOnce 298)

  -- 299 Slaughterman: +1 food when opp converts animal + last in feedingQueue
  let s299 := { base0 with
    round := 4
    phase := .harvestFeeding p0
    feedingQueue := [p1]
    feedingQueueActive := true
    players := base0.players.map fun p =>
      if p.id == p0 then { p with majors := [.fireplace2], livestock := { sheep := 1 }, supply := { food := 0 } }
      else if p.id == p1 then { p with playedOccupations := [299], supply := { food := 0 } }
      else p }
  let some s299a ← assertOk ctx "299 Slaughterman triggers on opp animal convert"
    (step s299 (.convertToFood p0 (.cook .fireplace2 .sheep) 1)) | return
  assertEq ctx "299 P1 gained +1 food" s299a.players[1]!.supply.food 1
  -- Check feedingQueue order via R4 harvest end
  let s299fq := { base0 with
    round := 4
    players := base0.players.map fun p =>
      if p.id == p0 then { p with playedOccupations := [299], availableWorkers := 1, supply := { food := 10 } }
      else { p with availableWorkers := 0, supply := { food := 10 } } }
  let some s299fqA ← assertOk ctx "299 R4 ends into harvestFeeding" (step s299fq (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "299 P0 feeds last (starts with P1)" (match s299fqA.phase with | .harvestFeeding fp => fp == p1 | _ => false) true
  assertEq ctx "299 P0 is last in feedingQueue" s299fqA.feedingQueue.getLast? (some p0)

  -- 300 Schnaps Distiller: 1 veg -> 5 food once per harvest
  let s300 := { base0 with
    phase := .harvestFeeding p0
    players := base0.players.modify 0 fun p => { p with playedOccupations := [300], supply := { vegetable := 2, food := 0 } } }
  let some s300a ← assertOk ctx "300 Schnaps Distiller use" (step s300 (.useHarvestCard p0 300)) | return
  assertEq ctx "300 veg=1, food=5" (s300a.players[0]!.supply.vegetable, s300a.players[0]!.supply.food) (1, 5)
  assertErr ctx "300 already used once this harvest" (step s300a (.useHarvestCard p0 300))

  -- 301 Wood Carver (authentic AG1): once/round -1 wood on wood room / minor / stable / fences
  let s301 := { base0 with
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [301]
      supply := { wood := 4, reed := 2 } } }
  let some s301a ← assertOk ctx "301 Wood Carver wood room costs 4 instead of 5"
    (step s301 (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [c01] []))) | return
  assertEq ctx "301 room count=3, wood=0" (s301a.players[0]!.farm.roomCount, s301a.players[0]!.supply.wood) (3, 0)
  assertTrue ctx "301 woodCarverUsed=true" s301a.players[0]!.woodCarverUsed
  let s301r := { reopen s301a with players := s301a.players.modify 0 fun p => { p with supply := { wood := 2 } } }
  let some s301b ← assertOk ctx "301 already used this round -> stable costs 2"
    (step s301r (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [] [c20]))) | return
  assertEq ctx "301 stable paid full 2 wood" s301b.players[0]!.supply.wood 0

  -- 302 Pig Whisperer (authentic AG1): schedules boar at R+4, R+7, R+10
  let s302 := { base0 with
    round := 3
    players := base0.players.modify 0 fun p => { p with handOccupations := [302] } }
  let some s302a ← assertOk ctx "302 Pig Whisperer play" (step s302 (.placeWorker p0 .occupationBasic (.playOccupation 302))) | return
  assertEq ctx "302 scheduled 3 boars [7,10,13]" (s302a.players[0]!.scheduledAnimals.map (·.1)) [7, 10, 13]

  -- 303 Stone Breaker: anytime clay->stone renovation
  let s303 := { base0 with
    players := base0.players.modify 0 fun p => { p with
      playedOccupations := [303]
      farm := { p.farm with houseType := .clay }
      supply := { stone := 2, reed := 1 } } }
  let some s303a ← assertOk ctx "303 Stone Breaker renovate" (step s303 (.useCardAbility p0 303 (.stoneBreakerRenovate 0))) | return
  assertEq ctx "303 house is now stone" s303a.players[0]!.farm.houseType .stone
  assertEq ctx "303 paid 2 stone, 1 reed" (s303a.players[0]!.supply.stone, s303a.players[0]!.supply.reed) (0, 0)

  -- 304 Veterinarian: initial bag counters white:4, black:3, brown:2
  let s304 := { base0 with
    round := 1
    players := base0.players.map fun p =>
      if p.id == p0 then { p with handOccupations := [304], availableWorkers := 1 }
      else { p with availableWorkers := 0 } }
  let some s304a ← assertOk ctx "304 Veterinarian play" (step s304 (.placeWorker p0 .occupationBasic (.playOccupation 304))) | return
  assertEq ctx "304 bag total is 8 or 9 (draw ran at R2)" (
    let pl := s304a.players[0]!
    let tot := pl.getCardCounter 304 "white" + pl.getCardCounter 304 "black" + pl.getCardCounter 304 "brown"
    tot == 8 || tot == 9) true

  -- 305 Animal Handler: schedules (7,sheep), (10,boar), (14,cattle); buy at start of R7 for 1 food
  let s305 := { base0 with
    round := 2
    players := base0.players.modify 0 fun p => { p with handOccupations := [305] } }
  let some s305a ← assertOk ctx "305 Animal Handler play" (step s305 (.placeWorker p0 .occupationBasic (.playOccupation 305))) | return
  assertEq ctx "305 scheduled 3 animals" s305a.players[0]!.scheduledAnimalHandler.length 3
  let s305r := { reopen s305a with
    round := 6
    players := s305a.players.map fun p =>
      if p.id == p0 then { p with availableWorkers := 1, supply := { food := 2 } }
      else { p with availableWorkers := 0 } }
  let some s305b ← assertOk ctx "305 R7 prompt" (step s305r (.placeWorker p0 .dayLaborer)) | return
  assertEq ctx "305 awaiting Animal Handler" (match s305b.phase with | .awaitingChoice pr => pr.sourceCard == 305 | _ => false) true
  let some s305c ← assertOk ctx "305 confirm sheep" (step s305b (.resolveChoice p0 .confirm)) | return
  assertEq ctx "305 sheep=1" s305c.players[0]!.livestock.sheep 1

  -- 306 Animal Tamer alone (2 rooms -> 2 mixed pets) & blocked by House Goat 120
  let p306 := { base0.players[0]! with playedOccupations := [306] }
  assertTrue ctx "306 Tamer holds sheep+boar in 2 rooms" (canAccommodateWithMods p306.capacityMods p306.farm { sheep := 1, boar := 1 })
  let p306Goat := { p306 with playedMinors := [120] }
  assertEq ctx "306 Tamer blocked by House Goat 120" (canAccommodateWithMods p306Goat.capacityMods p306Goat.farm { sheep := 1 }) false

  -- 307 Animal Breeder: new pasture from empty -> buy sheep pair for 1 food
  let edges307 : List FenceEdge := [
    .horiz ⟨2, by decide⟩ ⟨0, by decide⟩, .horiz ⟨3, by decide⟩ ⟨0, by decide⟩,
    .vert ⟨2, by decide⟩ ⟨0, by decide⟩, .vert ⟨2, by decide⟩ ⟨1, by decide⟩
  ]
  let s307 := pushSp { base0 with
    players := base0.players.modify 0 fun p => { p with playedOccupations := [307], supply := { wood := 4, food := 2 } } } .roundFences
  let some s307a ← assertOk ctx "307 Animal Breeder fences prompt" (step s307 (.placeWorker p0 .roundFences (.buildFences edges307))) | return
  assertEq ctx "307 awaiting Animal Breeder" (match s307a.phase with | .awaitingChoice pr => pr.sourceCard == 307 | _ => false) true
  let some s307b ← assertOk ctx "307 buy sheep pair" (step s307a (.resolveChoice p0 (.buyAnimalPair .sheep))) | return
  assertEq ctx "307 sheep=2, food=1" (s307b.players[0]!.livestock.sheep, s307b.players[0]!.supply.food) (2, 1)

  -- 308 Foreman + 309 Weaver: start-of-round bonusFood on chosen space + sheep>=2 -> +1 food
  let s308 := { base0 with
    round := 2
    players := base0.players.map fun p =>
      if p.id == p0 then { p with
        playedOccupations := [308, 309]
        livestock := { sheep := 2 }
        farm := { p.farm with fences := edges307.toArray }
        availableWorkers := 1
        supply := { food := 0 } }
      else { p with availableWorkers := 0 } }
  let some s308a ← assertOk ctx "308+309 start of R3" (step s308 (.placeWorker p0 .dayLaborer)) | return
  -- dayLaborer(+2) + Weaver(+1) = 3 food
  assertEq ctx "309 Weaver gave +1 food" s308a.players[0]!.supply.food 3
  assertEq ctx "308 awaiting Foreman" (match s308a.phase with | .awaitingChoice pr => pr.sourceCard == 308 | _ => false) true
  let some s308b ← assertOk ctx "308 place bonusFood on wood3" (step s308a (.resolveChoice p0 (.placeBonusFood .wood3))) | return
  assertEq ctx "308 wood3 bonusFood=1" ((s308b.spaces.find? (·.id == .wood3)).map (·.bonusFood)) (some 1)

  -- 310 Resource Seller: top of stack is .wood -> taking wood3 pops .wood and grants +1 wood (next top is .clay)
  let s310 := { base0 with
    players := base0.players.modify 0 fun p => { p with handOccupations := [310] } }
  let some s310a ← assertOk ctx "310 Resource Seller play" (step s310 (.placeWorker p0 .occupationBasic (.playOccupation 310))) | return
  let some s310b ← assertOk ctx "310 Resource Seller takes wood3" (step (reopen s310a) (.placeWorker p0 .wood3)) | return
  assertEq ctx "310 wood=4 (3+1)" s310b.players[0]!.supply.wood 4
  assertEq ctx "310 next top is clay" ((s310b.players[0]!.cardStates.find? (·.cardId == 310)).map (·.resourceStack.head?)) (some (some .clay))

  -- 311 Magician + 342 Animal Trainer + 237 Juggler x K entertainers (269, 311, 342)
  let s311 := { base0 with
    spaces := base0.spaces.map (fun sp => if sp.id == .build1RoomOrTravelingPlayers then { sp with accumulated := 2 } else sp)
    players := base0.players.map fun p =>
      if p.id == p0 then { p with playedOccupations := [237, 311, 342], availableWorkers := 1, supply := { food := 0 } }
      else if p.id == p1 then { p with playedOccupations := [269], supply := { food := 0 } }
      else if p.id == p2 then { p with playedOccupations := [311], supply := { food := 0 } }
      else if p.id == p3 then { p with playedOccupations := [342], supply := { food := 0 } }
      else p }
  let some s311a ← assertOk ctx "311+342+237 TP last worker"
    (step s311 (.placeWorker p0 .build1RoomOrTravelingPlayers .none)) | return
  -- 311 Magician last worker: +1 grain, +1 food (plus TP 2 food = 3 food)
  assertEq ctx "311 Magician grain=1, food=3" (s311a.players[0]!.supply.grain, s311a.players[0]!.supply.food) (1, 3)
  let some s311b ← assertOk ctx "237 Juggler double pays 3 K entertainers"
    (step s311a (.resolveChoice p0 (.jugglerDouble 2))) | return
  assertEq ctx "237 paid P1 (269)" s311b.players[1]!.supply.food 1
  assertEq ctx "237 paid P2 (311)" s311b.players[2]!.supply.food 1
  assertEq ctx "237 paid P3 (342)" s311b.players[3]!.supply.food 1
  assertEq ctx "237 P0 food=2 (3+2-3)" s311b.players[0]!.supply.food 2
  -- Next prompt is 342 Animal Trainer (buy sheep for 2 food)
  assertEq ctx "342 awaiting Animal Trainer" (match s311b.phase with | .awaitingChoice pr => pr.sourceCard == 342 | _ => false) true
  let some s311c ← assertOk ctx "342 buy sheep for 2 food" (step s311b (.resolveChoice p0 (.animalTrainerBuy .sheep))) | return
  assertEq ctx "342 sheep=1, food=0" (s311c.players[0]!.livestock.sheep, s311c.players[0]!.supply.food) (1, 0)

  -- 312 Fence Overseer: after building stable, pay 1 food -> 0-wood 1-cell pasture around it
  let s312 := { base0 with
    players := base0.players.modify 0 fun p => { p with playedOccupations := [312], supply := { wood := 2, food := 2 } } }
  let some s312a ← assertOk ctx "312 Fence Overseer build stable prompt"
    (step s312 (.placeWorker p0 .buildRoomsOrStables (.buildRoomsAndStables [] [c20]))) | return
  assertEq ctx "312 awaiting Fence Overseer" (match s312a.phase with | .awaitingChoice pr => pr.sourceCard == 312 | _ => false) true
  let some s312b ← assertOk ctx "312 enclose stable at c20" (step s312a (.resolveChoice p0 (.buildMiniPasture c20))) | return
  assertEq ctx "312 pasture created around c20" (s312b.players[0]!.farm.getCell c20).tile .pasture
  assertEq ctx "312 paid 1 food, 0 wood, 4 fences" (s312b.players[0]!.supply.food, s312b.players[0]!.supply.wood, s312b.players[0]!.fencesInStock) (1, 0, 11)
  assertTrue ctx "312 fenceOverseerUsed=true" s312b.players[0]!.fenceOverseerUsed

private def testKDeckAndFullEIKIntegrity (ctx : TestCtx) : IO Unit := do
  assertEq ctx "K minors count is 43" kMinorCards.length 43
  assertEq ctx "K occupations count is 48" kOccupationCards.length 48
  let allK := kMinorCards ++ kOccupationCards
  assertEq ctx "K deck total is 91" allK.length 91
  assertEq ctx "full E/I/K registeredCards count is 308" registeredCards.length 308
  assertTrue ctx "registeredCards has zero duplicate IDs" (!hasDuplicates (registeredCards.map (·.id)))
  for spec in allK do
    assertTrue ctx s!"findCardSpec {spec.id} exists and deck=K"
      (match findCardSpec spec.id with | some s => s.deck == .K | none => false)
  let expectedKMinors := (List.range 42).map (· + 105) ++ [339]
  for cid in expectedKMinors do
    assertTrue ctx s!"K minor {cid} registered" (kMinorCards.any (·.id == cid))
  let expectedKOccs := (List.range 47).map (· + 266) ++ [342]
  for cid in expectedKOccs do
    assertTrue ctx s!"K occ {cid} registered" (kOccupationCards.any (·.id == cid))

private def testFull7CardDraftInit (ctx : TestCtx) : IO Unit := do
  let st0 := GameState.init5pWithCards sampleOccupationIds sampleMinorIds 42 true
  let stAlt := GameState.init5pWithCards sampleOccupationIds sampleMinorIds 99 true
  assertEq ctx "7-draft starts in phase draft 1" st0.phase (.draft 1)
  -- Random seating is a permutation of 0..4 and depends on seed
  assertEq ctx "seatOrder length is 5" st0.seatOrder.size 5
  assertTrue ctx "seatOrder has no duplicates" (!hasDuplicates st0.seatOrder.toList)
  assertTrue ctx "seatOrder contains 0..4" (([0, 1, 2, 3, 4] : List Nat).all st0.seatOrder.contains)
  assertTrue ctx "seatOrder varies across seeds" (st0.seatOrder != #[0, 1, 2, 3, 4] || stAlt.seatOrder != #[0, 1, 2, 3, 4])
  -- Initial deal: 7+7 per player, leftover minors placed in minorDrawPile
  assertTrue ctx "all players dealt 7 occ + 7 minor draft packs"
    (st0.players.all fun p => p.draftOccPack.length == 7 && p.draftMinorPack.length == 7 && p.handOccupations.isEmpty && p.handMinors.isEmpty)
  let dealtMinors := st0.players.toList.foldl (fun acc p => acc ++ p.draftMinorPack) []
  assertEq ctx "minorDrawPile holds remaining minors" st0.minorDrawPile.length (sampleMinorIds.length - 35)
  assertTrue ctx "minorDrawPile has zero overlap with dealt minors"
    (dealtMinors.all fun cid => !st0.minorDrawPile.contains cid)
  -- Run 6 draft rounds; round 6 auto-claims the 7th card and enters work p0
  let mut cur := st0
  for r in [1, 2, 3, 4, 5, 6] do
    assertEq ctx s!"draft at round {r}" cur.phase (.draft r)
    let picks := [p0, p1, p2, p3, p4].map fun pid =>
      let pl := cur.players[pid.val]!
      Action.draftPick pid pl.draftOccPack.head! pl.draftMinorPack.head!
    let some nxt ← assertOk ctx s!"draft round {r} picks" (runActions cur picks) | return
    cur := nxt
  assertEq ctx "after round 6 enters work p0" cur.phase (.work p0)
  assertTrue ctx "all players hold 7 occ + 7 minor with empty packs"
    (cur.players.all fun p =>
      p.handOccupations.length == 7 && p.handMinors.length == 7 &&
      p.draftOccPack.isEmpty && p.draftMinorPack.isEmpty && !p.draftPicked)
  let allOccs := cur.players.toList.foldl (fun acc p => acc ++ p.handOccupations) []
  let allMins := cur.players.toList.foldl (fun acc p => acc ++ p.handMinors) []
  assertEq ctx "35 total drafted occs" allOccs.length 35
  assertEq ctx "35 total drafted minors" allMins.length 35
  assertTrue ctx "all 35 drafted occs unique" (!hasDuplicates allOccs)
  assertTrue ctx "all 35 drafted minors unique" (!hasDuplicates allMins)
  -- Verify RPC init with draft returns seatOrder & masked publicView + full privateHands
  let respStr := handleJsonRequest "{\"cmd\":\"init\",\"seed\":42,\"withSampleCards\":true,\"useDraft\":true}"
  let some respJ ← assertOk ctx "parse draft init RPC json" (Json.parse respStr) | return
  let some okVal ← assertOk ctx "draft init RPC ok" (respJ.getObjValAs? Bool "ok") | return
  assertTrue ctx "draft init RPC ok=true" okVal
  let some pubV ← assertOk ctx "decode draft publicView" (respJ.getObjValAs? PublicGameView "publicView") | return
  assertEq ctx "publicView seatOrder matches" pubV.seatOrder st0.seatOrder
  let some privHs ← assertOk ctx "decode draft privateHands" (respJ.getObjValAs? (Array PrivateHandView) "privateHands") | return
  assertEq ctx "privateHands size 5" privHs.size 5
  assertTrue ctx "privateHands contain 7+7 draft cards"
    (privHs.all fun h => h.draftOccPack.length == 7 && h.draftMinorPack.length == 7)

private def testEDeckRegistryIntegrity (ctx : TestCtx) : IO Unit := do
  assertEq ctx "E minors count is 53" eMinorCards.length 53
  assertEq ctx "E occupations count is 73" eOccupationCards.length 73
  assertTrue ctx "registeredCards has no duplicate IDs" (!hasDuplicates (registeredCards.map (·.id)))
  let allE := eMinorCards ++ eOccupationCards
  assertEq ctx "E deck total is 126" allE.length 126
  for spec in allE do
    assertTrue ctx s!"findCardSpec {spec.id} exists and deck=E"
      (match findCardSpec spec.id with | some s => s.deck == .E | none => false)

private def testFull14RoundSimulation (ctx : TestCtx) : IO Unit := do
  let some stFinal ← assertOk ctx "14-round simulation completes" (simulateToEnd GameState.init5p 500) | return
  assertEq ctx "final round is 14" stFinal.round 14
  assertEq ctx "final phase is gameOver" stFinal.phase .gameOver
  assertEq ctx "all 10 majors purchased" stFinal.availableMajors.length 0

def main : IO UInt32 := do
  let ctx : TestCtx := {
    passed := ← IO.mkRef 0
    failed := ← IO.mkRef 0
  }
  testInitAndShuffle ctx
  testStateMachineAndErrors ctx
  testPastureAndGeometry ctx
  testMajorsSowBakeRenovateHarvest ctx
  testCardDslHooksAndDraft ctx
  testEMinorsBatchA ctx
  testEMinorsBatchB ctx
  testEOccupationsBatch1 ctx
  testEOccupationsBatch2 ctx
  testEOccupationsBatch3 ctx
  testEOccupationsBatch4 ctx
  testIMinorsBatch1 ctx
  testIMinorsBatch2 ctx
  testIOccupationsBatch1 ctx
  testIOccupationsBatch2 ctx
  testIOccupationsBatch3 ctx
  testIDeckRegistryIntegrity ctx
  testKMinorsBatch1 ctx
  testKMinorsBatch2 ctx
  testKOccupationsBatch1 ctx
  testKOccupationsBatch2 ctx
  testKOccupationsBatch3 ctx
  testKDeckAndFullEIKIntegrity ctx
  testFull7CardDraftInit ctx
  testEDeckRegistryIntegrity ctx
  testJsonRpcAndPrivacy ctx
  testFull14RoundSimulation ctx

  let p ← ctx.passed.get
  let f ← ctx.failed.get
  IO.println s!"Tests finished: {p} passed, {f} failed."
  return if f == 0 then 0 else 1
