import Agricola
import Lean.Data.Json

open Agricola
open Lean (toJson)

def main : IO Unit := do
  let farm := Farm.initial
  let initialScore : ScoreSummary := {
    fields := farm.fieldCount
    pastures := 0
    grain := 0
    vegetable := 0
    sheep := 0
    boar := 0
    cattle := 0
    unusedSpaces := farm.unusedCount
    fencedStables := 0
    houseType := farm.houseType
    rooms := farm.roomCount
    familyMembers := 2
    beggingCards := 0
  }
  IO.println s!"Initial farm: rooms={farm.roomCount}, unused={farm.unusedCount}"
  IO.println s!"Initial score (if game ended at start): {totalScore initialScore}"
  IO.println s!"JSON sample: {(toJson initialScore).compress}"
