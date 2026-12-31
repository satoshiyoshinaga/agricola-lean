import Agricola.Card

namespace Agricola

/-- Iデッキ 小さい進歩 全43枚（No.63–104, 337）の構造仕様定義 -/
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
  { id := 84, deck := .I, kind := .minorImprovement
    nameJa := "鶏小屋", nameEn := "Chicken Coop"
    cost := .both (.either (.supply { wood := 2 }) (.supply { clay := 2 })) (.supply { reed := 1 })
    basePoints := 1 },
  { id := 85, deck := .I, kind := .minorImprovement
    nameJa := "調理コーナー", nameEn := "Cooking Corner"
    cost := .returnCookingHearth
    basePoints := 3
    hasBreadIcon := true
    hasPanIcon := true
    bakeSpec := some (none, 3)
    cookRates := [(.vegetable, 4), (.sheep, 2), (.boar, 3), (.cattle, 4)] },
  { id := 86, deck := .I, kind := .minorImprovement
    nameJa := "乾燥小屋", nameEn := "Corn Storehouse"
    cost := .both (.either (.supply { wood := 2 }) (.supply { clay := 2 })) (.supply { reed := 2 })
    basePoints := 1 },
  { id := 87, deck := .I, kind := .minorImprovement
    nameJa := "かめ", nameEn := "Flagon"
    cost := .supply { clay := 1 } },
  { id := 88, deck := .I, kind := .minorImprovement
    nameJa := "投げ縄", nameEn := "Lasso"
    cost := .supply { reed := 1 } },
  { id := 89, deck := .I, kind := .minorImprovement
    nameJa := "レンガ道", nameEn := "Clay Path"
    cost := .supply { clay := 3 }
    basePoints := 1 },
  { id := 90, deck := .I, kind := .minorImprovement
    nameJa := "プランター", nameEn := "Planter Box"
    prereq := .occupationsAtLeast 2
    cost := .free },
  { id := 91, deck := .I, kind := .minorImprovement
    nameJa := "はしご", nameEn := "Ladder"
    cost := .supply { wood := 2 } },
  { id := 92, deck := .I, kind := .minorImprovement
    nameJa := "堆肥", nameEn := "Manure"
    prereq := .totalLivestockAtLeast 2
    cost := .free },
  { id := 93, deck := .I, kind := .minorImprovement
    nameJa := "酪農場", nameEn := "Milking Shed"
    cost := .supply { stone := 3, clay := 2 }
    basePoints := 2 },
  { id := 94, deck := .I, kind := .minorImprovement
    nameJa := "舗装道路", nameEn := "Paved Road"
    cost := .supply { stone := 5 }
    basePoints := 2 },
  { id := 95, deck := .I, kind := .minorImprovement
    nameJa := "梁", nameEn := "Fish Trap"
    cost := .supply { wood := 1 } },
  { id := 96, deck := .I, kind := .minorImprovement
    nameJa := "葦の交換", nameEn := "Reed Exchange"
    cost := .either (.supply { wood := 2 }) (.supply { clay := 2 })
    passLeft := true },
  { id := 97, deck := .I, kind := .minorImprovement
    nameJa := "畜殺場", nameEn := "Slaughterhouse"
    cost := .supply { clay := 2, stone := 2 }
    basePoints := 2 },
  { id := 98, deck := .I, kind := .minorImprovement
    nameJa := "火酒製造所", nameEn := "Schnaps Distillery"
    cost := .supply { stone := 2, vegetable := 1 }
    basePoints := 2 },
  { id := 99, deck := .I, kind := .minorImprovement
    nameJa := "わら小屋", nameEn := "Straw-thatched Roof"
    prereq := .grainFieldsAtLeast 3
    cost := .free
    basePoints := 1 },
  { id := 100, deck := .I, kind := .minorImprovement
    nameJa := "酒場", nameEn := "Tavern"
    cost := .supply { wood := 2, stone := 2 }
    basePoints := 2
    createsActionSpace := true },
  { id := 101, deck := .I, kind := .minorImprovement
    nameJa := "家畜の餌", nameEn := "Animal Feed"
    prereq := .plantedFieldsAtLeast 4
    cost := .free },
  { id := 102, deck := .I, kind := .minorImprovement
    nameJa := "動物園", nameEn := "Wildlife Reserve"
    prereq := .occupationsAtLeast 2
    cost := .supply { wood := 2 }
    basePoints := 1 },
  { id := 103, deck := .I, kind := .minorImprovement
    nameJa := "水車", nameEn := "Water Mill"
    cost := .supply { wood := 1, clay := 2, reed := 1, stone := 2 }
    basePoints := 2 },
  { id := 104, deck := .I, kind := .minorImprovement
    nameJa := "週末市場", nameEn := "Weekly Market"
    cost := .supply { grain := 3 }
    passLeft := true },
  { id := 337, deck := .I, kind := .minorImprovement
    nameJa := "レンガ置き場", nameEn := "Clay Deposit"
    prereq := .occupationsAtLeast 3
    cost := .free
    createsActionSpace := true }
]

end Agricola
