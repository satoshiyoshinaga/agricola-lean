import Agricola.Card

namespace Agricola

/-- Kデッキ 小さい進歩（順次追加、Batch 1: 105–126）の構造仕様定義 -/
def kMinorCards : List CardSpec := [
  { id := 105, deck := .K, kind := .minorImprovement
    nameJa := "平地", nameEn := "Acreage"
    prereq := .occupationsAtLeast 1
    cost := .free
    initialVirtualFields := [
      { seed := .grain, yieldAmount := 3, remaining := 0 },
      { seed := .grain, yieldAmount := 3, remaining := 0 }
    ] },
  { id := 106, deck := .K, kind := .minorImprovement
    nameJa := "パン焼き小屋", nameEn := "Bakehouse"
    cost := .both .returnOven (.supply { stone := 3 })
    basePoints := 5
    hasBreadIcon := true
    isOven := true
    bakeSpec := some (some 2, 5) },
  { id := 107, deck := .K, kind := .minorImprovement
    nameJa := "建築用木材", nameEn := "Lumber"
    cost := .supply { stone := 1 }
    passLeft := true },
  { id := 108, deck := .K, kind := .minorImprovement
    nameJa := "ミツバチの巣", nameEn := "Beehive"
    prereq := .all [.improvementsAtLeast 2, .occupationsAtLeast 3]
    cost := .free
    basePoints := 1 },
  { id := 109, deck := .K, kind := .minorImprovement
    nameJa := "焼き串", nameEn := "Spit Roast"
    cost := .supply { wood := 1 } },
  { id := 110, deck := .K, kind := .minorImprovement
    nameJa := "醸造所", nameEn := "Brewery"
    cost := .supply { stone := 2, grain := 2 }
    basePoints := 2 },
  { id := 111, deck := .K, kind := .minorImprovement
    nameJa := "パン焼き棒", nameEn := "Bread Paddle"
    cost := .supply { wood := 1 } },
  { id := 112, deck := .K, kind := .minorImprovement
    nameJa := "本棚", nameEn := "Bookshelf"
    prereq := .occupationsAtLeast 3
    cost := .supply { wood := 1 }
    basePoints := 1 },
  { id := 113, deck := .K, kind := .minorImprovement
    nameJa := "脱穀棒", nameEn := "Flail"
    prereq := .occupationsAtLeast 1
    cost := .supply { wood := 1 } },
  { id := 114, deck := .K, kind := .minorImprovement
    nameJa := "鴨の池", nameEn := "Duck Pond"
    prereq := .occupationsAtLeast 2
    cost := .free
    basePoints := 1 },
  { id := 115, deck := .K, kind := .minorImprovement
    nameJa := "耕運鋤", nameEn := "Swing Plough"
    prereq := .occupationsAtLeast 3
    cost := .supply { wood := 3 }
    initialCounters := [("usesLeft", 2)] },
  { id := 116, deck := .K, kind := .minorImprovement
    nameJa := "穀物倉庫", nameEn := "Granary"
    cost := .either (.supply { wood := 3 }) (.supply { clay := 3 })
    basePoints := 1 },
  { id := 117, deck := .K, kind := .minorImprovement
    nameJa := "温室", nameEn := "Greenhouse"
    prereq := .occupationsAtLeast 1
    cost := .supply { wood := 2 }
    basePoints := 1 },
  { id := 118, deck := .K, kind := .minorImprovement
    nameJa := "肥溜め", nameEn := "Liquid Manure"
    prereq := .totalLivestockAtLeast 4
    cost := .free },
  { id := 119, deck := .K, kind := .minorImprovement
    nameJa := "鉤型鋤", nameEn := "Crooked Plough"
    prereq := .occupationsAtLeast 1
    cost := .supply { wood := 3 }
    initialCounters := [("usesLeft", 1)] },
  { id := 120, deck := .K, kind := .minorImprovement
    nameJa := "ヤギ", nameEn := "House Goat"
    cost := .free
    basePoints := 1 },
  { id := 121, deck := .K, kind := .minorImprovement
    nameJa := "木挽き台", nameEn := "Sawhorse"
    cost := .supply { wood := 2 }
    initialCounters := [("freePastureStable", 1)] },
  { id := 122, deck := .K, kind := .minorImprovement
    nameJa := "製材所", nameEn := "Sawmill"
    cost := .returnMajor .joinery
    basePoints := 3 },
  { id := 123, deck := .K, kind := .minorImprovement
    nameJa := "木の宝石箱", nameEn := "Wooden Strongbox"
    cost := .supply { wood := 1 } },
  { id := 124, deck := .K, kind := .minorImprovement
    nameJa := "くびき", nameEn := "Yoke"
    prereq := .cattleAtLeast 1
    cost := .supply { wood := 1 } },
  { id := 125, deck := .K, kind := .minorImprovement
    nameJa := "ほうき", nameEn := "Broom"
    cost := .supply { wood := 1 } },
  { id := 126, deck := .K, kind := .minorImprovement
    nameJa := "柄付き網", nameEn := "Landing Net"
    cost := .supply { reed := 1 } }
]

end Agricola
