import Agricola.State

namespace Agricola

/-- 任意の `Supply` コストを支払えるか検査し、支払後の `Supply` を返す -/
def paySupply (s cost : Supply) (label : String) : Except GameError Supply := do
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


/-- 資源1つを `Supply` から消費できるか検査して減算する -/
def deductSingleResource (s : Supply) (r : Resource) (n : Nat) (label : String) :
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


/-- 任意の1資材を1つ割引した `Supply` コストを返す（パン焼き桶 No.15 用） -/
def applyOneResDiscount (cost : Supply) (res : Resource) : Except GameError Supply :=
  match res with
  | .wood      => if cost.wood > 0 then .ok { cost with wood := cost.wood - 1 } else .error (.invalidOption "cost has no wood to discount")
  | .clay      => if cost.clay > 0 then .ok { cost with clay := cost.clay - 1 } else .error (.invalidOption "cost has no clay to discount")
  | .reed      => if cost.reed > 0 then .ok { cost with reed := cost.reed - 1 } else .error (.invalidOption "cost has no reed to discount")
  | .stone     => if cost.stone > 0 then .ok { cost with stone := cost.stone - 1 } else .error (.invalidOption "cost has no stone to discount")
  | .food      => if cost.food > 0 then .ok { cost with food := cost.food - 1 } else .error (.invalidOption "cost has no food to discount")
  | .grain     => if cost.grain > 0 then .ok { cost with grain := cost.grain - 1 } else .error (.invalidOption "cost has no grain to discount")
  | .vegetable => if cost.vegetable > 0 then .ok { cost with vegetable := cost.vegetable - 1 } else .error (.invalidOption "cost has no vegetable to discount")


/-- 作物指定で通常畑＋仮想畑の植え付け済み数を数える -/
def countPlantedFields (p : PlayerState) (filter : Option CropKind) : Nat :=
  let farmCnt := p.farm.cells.foldl (fun acc cell =>
    match cell.tile, filter with
    | .field (some (_, n)), none        => if n > 0 then acc + 1 else acc
    | .field (some (c, n)), some target => if c == target && n > 0 then acc + 1 else acc
    | _, _                              => acc) 0
  let virtualCnt := p.cardStates.foldl (fun acc cs =>
    acc + cs.virtualFields.foldl (fun a vf =>
      if vf.remaining == 0 || vf.seed == .wood then a
      else
        match filter, vf.seed with
        | none, _                  => a + 1
        | some .grain, .grain      => a + 1
        | some .vegetable, .vegetable => a + 1
        | _, _                     => a) 0) 0
  farmCnt + virtualCnt


/-- カード前提条件 DSL の評価 -/
def checkPrereq (st : GameState) (p : PlayerState) : CardPrereq → Except GameError Unit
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
def payCardCost (cost : CardCost) (p : PlayerState) (avail : List MajorImprovementId)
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
def initCardRuntime? (spec : CardSpec) : Option CardRuntimeState :=
  if spec.initialVirtualFields.isEmpty && spec.initialResourceStack.isEmpty && spec.initialCounters.isEmpty then
    none
  else
    some {
      cardId := spec.id
      virtualFields := spec.initialVirtualFields
      resourceStack := spec.initialResourceStack
      counters := spec.initialCounters
    }


/-- 複合コスト（`both` / `either`）を含む `CardCost` に葦・レンガ・石材・木材の割引を再帰適用する -/
def discountCardCost (cost : CardCost) (reedDisc clayDisc stoneDisc : Nat) (woodDisc : Nat := 0) : CardCost :=
  match cost with
  | .supply s =>
    .supply { s with
      wood  := if s.wood > woodDisc then s.wood - woodDisc else 0
      reed  := if s.reed > reedDisc then s.reed - reedDisc else 0
      clay  := if s.clay > clayDisc then s.clay - clayDisc else 0
      stone := if s.stone > stoneDisc then s.stone - stoneDisc else 0 }
  | .both a b =>
    .both (discountCardCost a reedDisc clayDisc stoneDisc woodDisc)
          (discountCardCost b reedDisc clayDisc stoneDisc woodDisc)
  | .either a b =>
    .either (discountCardCost a reedDisc clayDisc stoneDisc woodDisc)
            (discountCardCost b reedDisc clayDisc stoneDisc woodDisc)
  | other => other


/-- `CardCost` が木材コストを1以上含むか判定（彫刻家 No.301 用） -/
def costHasWood : CardCost → Bool
  | .supply s   => s.wood > 0
  | .both a b   => costHasWood a || costHasWood b
  | .either a b => costHasWood a || costHasWood b
  | _           => false


/-- 畜殺場 (No.97) / 畜殺人 (No.299): 他家が家畜を食料に変換するたびに所有者へ食料1 -/
def applySlaughterhouse (players : Array PlayerState) (actor : PlayerId) (isAnimal : Bool) :
    Array PlayerState :=
  if !isAnimal then players
  else
    players.map fun pl =>
      if pl.id != actor && (pl.hasCard 97 || pl.hasCard 299) then
        { pl with supply := pl.supply.add .food 1 }
      else pl


/-- 鍋アイコン設備での食料変換に対する スパイス (No.25) / 三つ足やかん (No.19) ボーナスを適用 -/
def applyPanBonuses (p : PlayerState) (isVegetable : Bool) (count : Nat) : PlayerState :=
  let spiceBonus := if isVegetable && p.hasCard 25 then count else 0
  let (crockBonus, pending') :=
    if p.hasCard 19 then
      let total := count + (if p.crockPendingItem then 1 else 0)
      (total / 2, total % 2 == 1)
    else (0, false)
  { p with
    supply := p.supply.add .food (spiceBonus + crockBonus)
    crockPendingItem := pending' }


/-- 調理場・かまど・毛皮 (No.339) / 骨細工 (No.273) / 革なめし工 (No.280) 用の家畜カウント加算 -/
private def bumpSlaughterCounters (p : PlayerState) (anim : Animal) (count : Nat) : PlayerState :=
  let p1 := if p.hasCard 339 then
    p.setCardCounter 339 "peltsAvailable" (p.getCardCounter 339 "peltsAvailable" + count)
  else p
  let p2 := if anim == .boar && p1.hasCard 273 then
    p1.setCardCounter 273 "boarSlots" (p1.getCardCounter 273 "boarSlots" + 2 * count)
  else p1
  let p3 := if anim == .boar && p2.hasCard 280 then
    p2.setCardCounter 280 "tannerBoar" (p2.getCardCounter 280 "tannerBoar" + count)
  else p2
  if anim == .cattle && p3.hasCard 280 then
    p3.setCardCounter 280 "tannerCattle" (p3.getCardCounter 280 "tannerCattle" + count)
  else p3

/-- いつでも食料変換の適用 -/
def applyFoodConversion (p : PlayerState) (conv : FoodConversion) (count : Nat)
    (wellBuilt : Bool := false) : Except GameError PlayerState := do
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
      pure (bumpSlaughterCounters (applyPanBonuses { p with
        livestock := { p.livestock with sheep := p.livestock.sheep - count }
        supply := p.supply.add .food (count * rate) } false count) .sheep count)
    | .boar =>
      if p.livestock.boar < count then
        throw (.insufficientResources s!"need {count} boar, have {p.livestock.boar}")
      let p1 := { p with
        livestock := { p.livestock with boar := p.livestock.boar - count }
        supply := p.supply.add .food (count * rate) }
      let p2 := if p1.hasCard 156 then
        p1.setCardCounter 156 "boarCount" (p1.getCardCounter 156 "boarCount" + count)
      else p1
      pure (bumpSlaughterCounters (applyPanBonuses p2 false count) .boar count)
    | .cattle =>
      if p.livestock.cattle < count then
        throw (.insufficientResources s!"need {count} cattle, have {p.livestock.cattle}")
      pure (bumpSlaughterCounters (applyPanBonuses { p with
        livestock := { p.livestock with cattle := p.livestock.cattle - count }
        supply := p.supply.add .food (count * rate) } false count) .cattle count)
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
    pure (let pOut := if spec.hasPanIcon then applyPanBonuses pCooked (item == .vegetable) count else pCooked
          match item with
          | .sheep  => bumpSlaughterCounters pOut .sheep count
          | .boar   => bumpSlaughterCounters pOut .boar count
          | .cattle => bumpSlaughterCounters pOut .cattle count
          | .vegetable => pOut)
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
      pure (bumpSlaughterCounters { p with
        livestock := { p.livestock with sheep := p.livestock.sheep - count }
        supply := p.supply.add .food (count * 2) } .sheep count)
    | .boar =>
      if p.livestock.boar < count then throw (.insufficientResources s!"need {count} boar for Meat-seller")
      let p1 := { p with
        livestock := { p.livestock with boar := p.livestock.boar - count }
        supply := p.supply.add .food (count * 3) }
      pure (bumpSlaughterCounters (if p1.hasCard 156 then
        p1.setCardCounter 156 "boarCount" (p1.getCardCounter 156 "boarCount" + count)
      else p1) .boar count)
    | .cattle =>
      if p.livestock.cattle < count then throw (.insufficientResources s!"need {count} cattle for Meat-seller")
      pure (bumpSlaughterCounters { p with
        livestock := { p.livestock with cattle := p.livestock.cattle - count }
        supply := p.supply.add .food (count * 4) } .cattle count)
    | .vegetable =>
      throw (.invalidOption "Meat-seller (No.162) only converts livestock")
  | .quarrymanStone =>
    if !p.hasCard 209 then
      throw (.insufficientResources "player does not have Quarryman (No.209) in play")
    if p.supply.stone < count then
      throw (.insufficientResources s!"need {count} stone for Quarryman (No.209)")
    pure { p with supply := { p.supply with stone := p.supply.stone - count, food := p.supply.food + count * 2 } }
  | .butcher item =>
    if !p.hasCard 247 then
      throw (.insufficientResources "player does not have Butcher (No.247) in play")
    match item with
    | .sheep =>
      if p.livestock.sheep < count then throw (.insufficientResources s!"need {count} sheep for Butcher")
      pure (bumpSlaughterCounters { p with livestock := { p.livestock with sheep := p.livestock.sheep - count }, supply := p.supply.add .food count } .sheep count)
    | .boar =>
      if p.livestock.boar < count then throw (.insufficientResources s!"need {count} boar for Butcher")
      let p1 := { p with livestock := { p.livestock with boar := p.livestock.boar - count }, supply := p.supply.add .food (count * 2) }
      pure (bumpSlaughterCounters (if p1.hasCard 156 then p1.setCardCounter 156 "boarCount" (p1.getCardCounter 156 "boarCount" + count) else p1) .boar count)
    | .cattle =>
      if p.livestock.cattle < count then throw (.insufficientResources s!"need {count} cattle for Butcher")
      pure (bumpSlaughterCounters { p with livestock := { p.livestock with cattle := p.livestock.cattle - count }, supply := p.supply.add .food (count * 3) } .cattle count)
    | .vegetable =>
      throw (.invalidOption "Butcher (No.247) only converts livestock")
  | .tinsmithClay wellPair =>
    if !p.hasCard 285 then
      throw (.insufficientResources "player does not have Tinsmith (No.285) in play")
    if wellPair then
      if !wellBuilt then
        throw (.invalidOption "Tinsmith (No.285) 2 clay -> 3 food requires a Well or Village Well to be built")
      if p.supply.clay < 2 * count then
        throw (.insufficientResources s!"need {2 * count} clay for Tinsmith (No.285)")
      pure { p with supply := { p.supply with clay := p.supply.clay - 2 * count, food := p.supply.food + 3 * count } }
    else
      if p.supply.clay < count then
        throw (.insufficientResources s!"need {count} clay for Tinsmith (No.285)")
      pure { p with supply := { p.supply with clay := p.supply.clay - count, food := p.supply.food + count } }


/-- 家畜を逃がす処理 -/
def applyReleaseAnimal (p : PlayerState) (anim : Animal) (count : Nat) :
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
def applyWorkshopHarvest (p : PlayerState) (workshop : MajorImprovementId)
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


/-- `FoodConversion` が家畜を食料に変換するものか判定（畜殺場 No.97 用） -/
def isAnimalConversion : FoodConversion → Bool
  | .cook _ .sheep | .cook _ .boar | .cook _ .cattle => true
  | .cookCard _ .sheep | .cookCard _ .boar | .cookCard _ .cattle => true
  | .meatSeller .sheep | .meatSeller .boar | .meatSeller .cattle => true
  | .butcher .sheep | .butcher .boar | .butcher .cattle => true
  | _ => false


end Agricola
