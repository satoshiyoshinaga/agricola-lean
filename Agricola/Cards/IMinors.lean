import Agricola.Card

namespace Agricola

/-- Iデッキ 小さい進歩（順次追加、Batch 1: 63–83 + 337）の構造仕様定義 -/
def iMinorCards : List CardSpec := [
  { id := 63, deck := .I, kind := .minorImprovement
    nameJa := "突き鋤", nameEn := "Moldboard Plow"
    prereq := .occupationsAtLeast 1
    cost := .supply { wood := 2 }
    initialCounters := [("usesLeft", 2)] },
  { id := 64, deck := .I, kind := .minorImprovement
    nameJa := "喜捨", nameEn := "Alms"
    prereq := .noOccupations
    cost := .free
    passLeft := true },
  { id := 65, deck := .I, kind := .minorImprovement
    nameJa := "パン焼き部屋", nameEn := "Baker's Kitchen"
    cost := .both .returnOven (.supply { stone := 2 })
    basePoints := 4
    hasBreadIcon := true
    isOven := true
    bakeSpec := some (some 2, 5) },
  { id := 66, deck := .I, kind := .minorImprovement
    nameJa := "村の井戸", nameEn := "Village Well"
    cost := .returnMajor .well
    basePoints := 5 },
  { id := 67, deck := .I, kind := .minorImprovement
    nameJa := "脱穀そり", nameEn := "Threshing Board"
    prereq := .occupationsAtLeast 2
    cost := .supply { wood := 2 }
    basePoints := 1 },
  { id := 68, deck := .I, kind := .minorImprovement
    nameJa := "馬鍬", nameEn := "Harrow"
    cost := .supply { wood := 2 }
    initialCounters := [("usesLeft", 1)] },
  { id := 69, deck := .I, kind := .minorImprovement
    nameJa := "イチゴ花壇", nameEn := "Strawberry Patch"
    prereq := .vegFieldsAtLeast 2
    cost := .free
    basePoints := 2 },
  { id := 70, deck := .I, kind := .minorImprovement
    nameJa := "地固め機", nameEn := "Punner"
    cost := .supply { wood := 1 } },
  { id := 71, deck := .I, kind := .minorImprovement
    nameJa := "別荘", nameEn := "Holiday House"
    prereq := .maxRound 13
    cost := .both (.either (.supply { wood := 3 }) (.supply { clay := 3 })) (.supply { reed := 2 })
    basePoints := 8 },
  { id := 72, deck := .I, kind := .minorImprovement
    nameJa := "ガチョウ池", nameEn := "Goose Pond"
    prereq := .occupationsAtLeast 3
    cost := .free
    basePoints := 1 },
  { id := 73, deck := .I, kind := .minorImprovement
    nameJa := "ゲスト", nameEn := "Guest"
    cost := .supply { food := 2 }
    passLeft := true },
  { id := 74, deck := .I, kind := .minorImprovement
    nameJa := "小麦車", nameEn := "Grain Cart"
    prereq := .occupationsAtLeast 2
    cost := .supply { wood := 2 } },
  { id := 75, deck := .I, kind := .minorImprovement
    nameJa := "手挽き臼", nameEn := "Hand Mill"
    cost := .supply { stone := 1 } },
  { id := 76, deck := .I, kind := .minorImprovement
    nameJa := "くまで", nameEn := "Rake"
    cost := .supply { wood := 1 } },
  { id := 77, deck := .I, kind := .minorImprovement
    nameJa := "牧人の杖", nameEn := "Shepherd's Crook"
    cost := .supply { wood := 1 } },
  { id := 78, deck := .I, kind := .minorImprovement
    nameJa := "雑木林", nameEn := "Copse"
    prereq := .occupationsAtLeast 1
    cost := .supply { wood := 2 }
    basePoints := 1
    initialVirtualFields := [
      { seed := .wood, yieldAmount := 3, remaining := 0 },
      { seed := .wood, yieldAmount := 3, remaining := 0 }
    ] },
  { id := 79, deck := .I, kind := .minorImprovement
    nameJa := "木材荷車", nameEn := "Wood Cart"
    prereq := .occupationsAtLeast 3
    cost := .supply { wood := 3 } },
  { id := 80, deck := .I, kind := .minorImprovement
    nameJa := "林", nameEn := "Spinney"
    prereq := .occupationsAtLeast 3
    cost := .supply { wood := 1 }
    basePoints := 1 },
  { id := 81, deck := .I, kind := .minorImprovement
    nameJa := "木の家増築", nameEn := "Wooden Hut Extension"
    prereq := .houseTypeIs .wood
    cost := .supply { wood := 5, reed := 1 }
    passLeft := true },
  { id := 82, deck := .I, kind := .minorImprovement
    nameJa := "木のクレーン", nameEn := "Wooden Crane"
    cost := .supply { wood := 3 }
    basePoints := 1 },
  { id := 83, deck := .I, kind := .minorImprovement
    nameJa := "林道", nameEn := "Wooden Path"
    cost := .supply { wood := 1 } },
  { id := 337, deck := .I, kind := .minorImprovement
    nameJa := "レンガ置き場", nameEn := "Clay Deposit"
    prereq := .occupationsAtLeast 3
    cost := .free
    createsActionSpace := true }
]

end Agricola
