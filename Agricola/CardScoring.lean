import Agricola.State

namespace Agricola

/-- プレイ済みカードの基本勝利点合計 -/
def playedCardBasePoints (p : PlayerState) : Int :=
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
def cardEndgameBonus (p : PlayerState) : Int :=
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
  let rake : Int :=
    if p.hasCard 76 then
      let hasPlowLike := [61, 62, 63, 68, 70, 115, 119, 124].any p.hasCard
      let req := if hasPlowLike then 6 else 5
      if p.farm.fieldCount ≥ req then 2 else 0
    else 0
  let schnaps : Int :=
    if p.hasCard 98 then
      if p.supply.vegetable ≥ 6 then 2
      else if p.supply.vegetable == 5 then 1
      else 0
    else 0
  let hideFarmer : Int :=
    if p.hasCard 236 then (Nat.min p.farm.unusedCount p.supply.food : Int)
    else 0
  let milkingHand : Int :=
    if p.hasCard 246 then (p.livestock.cattle / 2 : Int)
    else 0
  let brewery : Int :=
    if p.hasCard 110 && p.supply.grain ≥ 9 then 1 else 0
  let sawmill : Int :=
    if p.hasCard 122 then
      if p.supply.wood ≥ 5 then 3
      else if p.supply.wood == 4 then 2
      else if p.supply.wood ≥ 2 then 1
      else 0
    else 0
  let strongbox : Int :=
    if p.hasCard 123 then
      if p.farm.roomCount ≥ 6 then 4
      else if p.farm.roomCount == 5 then 2
      else 0
    else 0
  let milkingStool : Int :=
    if p.hasCard 133 then (p.livestock.cattle / 2 : Int) else 0
  let horse : Int :=
    if p.hasCard 135 && (p.livestock.sheep == 0 || p.livestock.boar == 0 || p.livestock.cattle == 0) then 2 else 0
  let mansion : Int :=
    if p.hasCard 144 && p.farm.houseType == .stone then 2 * (p.farm.roomCount : Int) else 0
  let loom : Int :=
    if p.hasCard 146 then (p.livestock.sheep / 3 : Int) else 0
  let pelts : Int :=
    if p.hasCard 339 then (p.getCardCounter 339 "peltsFood" : Int) else 0
  let basinMaker : Int :=
    if p.hasCard 273 then
      let k := p.getCardCounter 273 "woodStored"
      if k == 0 then 0 else ((k - (k + 2) / 3) : Int)
    else 0
  let organicFarmer : Int :=
    if p.hasCard 274 then
      let forestBonus : Nat := if p.hasCard 145 && p.livestock.boar ≥ 1 then 1 else 0
      let totalAnim := p.livestock.sheep + p.livestock.boar + p.livestock.cattle
      let mods := p.capacityMods
      let qualPastures := p.farm.pastures.foldl (fun acc pi =>
        let effCap := (if mods.smallholderActive && pi.capacity == 2 then 3 else pi.capacity) + 2 * mods.drinkingTroughCount
        if effCap ≥ 4 then acc + 1 else acc) 0
      let remAnim := totalAnim - forestBonus
      ((forestBonus + Nat.min qualPastures remAnim) : Int)
    else 0
  let tanner : Int :=
    if p.hasCard 280 then
      let b := p.getCardCounter 280 "tannerBoar"
      let c := p.getCardCounter 280 "tannerCattle"
      let bPts : Int := if b ≥ 6 then 3 else if b ≥ 4 then 2 else if b ≥ 2 then 1 else 0
      let cPts : Int := if c ≥ 4 then 3 else if c ≥ 3 then 2 else if c ≥ 2 then 1 else 0
      bPts + cPts
    else 0
  halfTimbered + manger + clogs + brushMaker + yeoman + chief + chiefsDaughter + tutor + woodenHutBuilder + lordOfTheManor + braggart + tenantFarmer + rake + schnaps + hideFarmer + milkingHand + brewery + sawmill + strongbox + milkingStool + horse + mansion + loom + pelts + basinMaker + organicFarmer + tanner

/-- 家畜の餌 (No.101): 得点計算直前に所有済みの家畜種ごとに収容可能な範囲で最大+1頭（全6順から得点最大を採用） -/
private def bestAnimalFeedLivestock (p : PlayerState) : Livestock :=
  if !p.hasCard 101 then p.livestock
  else
    let mods := p.capacityMods
    let tryOrder (order : List Animal) : Livestock :=
      order.foldl (fun l anim =>
        let owned : Bool := match anim with
          | .sheep  => p.livestock.sheep > 0
          | .boar   => p.livestock.boar > 0
          | .cattle => p.livestock.cattle > 0
        if owned then accommodateUpToWithMods mods p.farm l anim 1 else l) p.livestock
    let orders : List (List Animal) := [
      [.sheep, .boar, .cattle], [.sheep, .cattle, .boar],
      [.boar, .sheep, .cattle], [.boar, .cattle, .sheep],
      [.cattle, .sheep, .boar], [.cattle, .boar, .sheep]
    ]
    let animScore (l : Livestock) : Int :=
      scoreGrainOrSheep l.sheep + scoreBoar l.boar + scoreCattle l.cattle
    orders.foldl (fun best ord =>
      let cand := tryOrder ord
      if animScore cand > animScore best then cand else best) p.livestock

/-- プレイヤーの現在盤面から得点サマリーを生成する（単体計算用） -/
def PlayerState.scoreSummary (p : PlayerState) : ScoreSummary :=
  let majorPts := p.majors.foldl (fun acc m => acc + m.basePoints) 0
  let cardPts := majorPts + playedCardBasePoints p
  let majBonus := p.majors.foldl (fun acc m =>
    if m == .joinery && p.hasCard 122 then acc else acc + m.bonusPoints p.supply) 0
  let bonusPts := majBonus + p.bonusPointsEarned + cardEndgameBonus p
  let effBegging :=
    if p.hasCard 153 then p.beggingCards - Nat.min p.beggingCards 2
    else p.beggingCards
  let effLivestock := bestAnimalFeedLivestock p
  mkScoreSummary p.farm p.supply effLivestock p.familyMembers effBegging cardPts bonusPts

/-- 他家比較が必要な終了時ボーナス（大農場管理人 No.170、代官 No.217 等）込みの得点サマリー -/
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
  let roadRank (pl : PlayerState) : Nat :=
    if pl.hasCard 94 then 3
    else if pl.hasCard 89 then 2
    else if pl.hasCard 83 then 1
    else 0
  let maxRoad := allPlayers.foldl (fun m pl => Nat.max m (roadRank pl)) 0
  let roadBonus : Int :=
    if maxRoad > 0 && roadRank p == maxRoad then 2 else 0
  let villageElder : Int :=
    if allPlayers.any (·.hasCard 221) then
      let impCnt (pl : PlayerState) := pl.majors.length + pl.playedMinors.length
      let maxImp := allPlayers.foldl (fun m pl => Nat.max m (impCnt pl)) 0
      if impCnt p == maxImp then 3 else 0
    else 0
  let churchWarden : Int :=
    if allPlayers.any (·.hasCard 227) && p.r14WorkersPlaced ≥ 5 then 3 else 0
  let constable : Int :=
    if allPlayers.any (·.hasCard 276) then
      let effBegging :=
        if p.hasCard 153 then p.beggingCards - Nat.min p.beggingCards 2 else p.beggingCards
      let effUnused :=
        if p.hasCard 236 then p.farm.unusedCount - Nat.min p.farm.unusedCount p.supply.food else p.farm.unusedCount
      let s := mkScoreSummary p.farm p.supply p.livestock p.familyMembers effBegging 0 0
      let noNeg :=
        scoreFields s.fields ≥ 0 &&
        scorePastures s.pastures ≥ 0 &&
        scoreGrainOrSheep s.grain ≥ 0 &&
        scoreVegetables s.vegetable ≥ 0 &&
        scoreGrainOrSheep s.sheep ≥ 0 &&
        scoreBoar s.boar ≥ 0 &&
        scoreCattle s.cattle ≥ 0 &&
        effUnused == 0 &&
        effBegging == 0
      if noNeg then 5 else 0
    else 0
  let houseSteward : Int :=
    if allPlayers.any (·.hasCard 282) then
      let maxRooms := allPlayers.foldl (fun m pl => Nat.max m pl.farm.roomCount) 0
      if p.farm.roomCount == maxRooms then 3 else 0
    else 0
  { base with bonusPoints := base.bonusPoints + estateMgr + reeve + roadBonus + villageElder + churchWarden + constable + houseSteward }

/-- プレイヤーの現在得点を計算する -/
def PlayerState.score (p : PlayerState) : Int :=
  totalScore p.scoreSummary

end Agricola
