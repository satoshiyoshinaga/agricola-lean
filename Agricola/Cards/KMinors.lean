import Agricola.Card

namespace Agricola

/-- Kデッキ 小さい進歩 全43枚（No.105–146, 339）の構造仕様定義 -/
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
    cost := .supply { reed := 1 } },
  { id := 127, deck := .K, kind := .minorImprovement
    nameJa := "がらがら", nameEn := "Clapper"
    cost := .supply { wood := 1 } },
  { id := 128, deck := .K, kind := .minorImprovement
    nameJa := "調理場", nameEn := "Cooking Hearth"
    cost := .returnFireplace
    basePoints := 1
    hasBreadIcon := true
    hasPanIcon := true
    bakeSpec := some (none, 3)
    cookRates := [(.vegetable, 3), (.sheep, 2), (.boar, 3), (.cattle, 4)] },
  { id := 129, deck := .K, kind := .minorImprovement
    nameJa := "穀物の束", nameEn := "Corn Sheaf"
    cost := .free
    passLeft := true },
  { id := 130, deck := .K, kind := .minorImprovement
    nameJa := "薬草畑", nameEn := "Herb Garden"
    prereq := .vegFieldsAtLeast 1
    cost := .free
    basePoints := 1 },
  { id := 131, deck := .K, kind := .minorImprovement
    nameJa := "レンガ坑", nameEn := "Clay Pit"
    prereq := .occupationsAtLeast 3
    cost := .free
    basePoints := 1 },
  { id := 132, deck := .K, kind := .minorImprovement
    nameJa := "レンガの家増築", nameEn := "Clay Hut Extension"
    prereq := .houseTypeIs .clay
    cost := .supply { clay := 4, reed := 1 }
    passLeft := true },
  { id := 133, deck := .K, kind := .minorImprovement
    nameJa := "搾乳台", nameEn := "Milking Stool"
    prereq := .occupationsAtLeast 2
    cost := .supply { wood := 1 } },
  { id := 134, deck := .K, kind := .minorImprovement
    nameJa := "牛車", nameEn := "Ox Team"
    prereq := .cattleAtLeast 2
    cost := .supply { wood := 3 }
    basePoints := 1 },
  { id := 135, deck := .K, kind := .minorImprovement
    nameJa := "ウマ", nameEn := "Horse"
    cost := .free },
  { id := 136, deck := .K, kind := .minorImprovement
    nameJa := "柴屋根", nameEn := "Brushwood Roof"
    prereq := .occupationsAtLeast 2
    cost := .free },
  { id := 137, deck := .K, kind := .minorImprovement
    nameJa := "カブ畑", nameEn := "Turnip Field"
    prereq := .occupationsAtLeast 3
    cost := .free
    basePoints := 1
    initialVirtualFields := [{ seed := .vegetable, yieldAmount := 2, remaining := 0 }] },
  { id := 138, deck := .K, kind := .minorImprovement
    nameJa := "葦の家", nameEn := "Reed Hut"
    cost := .supply { reed := 4, wood := 1 }
    basePoints := 1 },
  { id := 139, deck := .K, kind := .minorImprovement
    nameJa := "寝室", nameEn := "Sleeping Corner"
    prereq := .grainFieldsAtLeast 2
    cost := .supply { wood := 1 }
    basePoints := 1 },
  { id := 140, deck := .K, kind := .minorImprovement
    nameJa := "白鳥の湖", nameEn := "Swan Lake"
    prereq := .occupationsAtLeast 4
    cost := .free
    basePoints := 2 },
  { id := 141, deck := .K, kind := .minorImprovement
    nameJa := "猪の飼育", nameEn := "Boar Breeding"
    cost := .supply { food := 1 }
    passLeft := true },
  { id := 142, deck := .K, kind := .minorImprovement
    nameJa := "石車", nameEn := "Stone Cart"
    prereq := .occupationsAtLeast 2
    cost := .supply { wood := 2 } },
  { id := 143, deck := .K, kind := .minorImprovement
    nameJa := "石の交換", nameEn := "Stone Exchange"
    cost := .either (.supply { wood := 2 }) (.supply { clay := 2 })
    passLeft := true },
  { id := 144, deck := .K, kind := .minorImprovement
    nameJa := "ヴィラ", nameEn := "Mansion"
    cost := .supply { wood := 3, clay := 3, reed := 2, stone := 3 } },
  { id := 145, deck := .K, kind := .minorImprovement
    nameJa := "森の牧場", nameEn := "Forest Pasture"
    prereq := .occupationsAtLeast 3
    cost := .free
    basePoints := 1 },
  { id := 146, deck := .K, kind := .minorImprovement
    nameJa := "織機", nameEn := "Loom"
    prereq := .occupationsAtLeast 2
    cost := .supply { wood := 2 }
    basePoints := 1 },
  { id := 339, deck := .K, kind := .minorImprovement
    nameJa := "毛皮", nameEn := "Pelts"
    prereq := .occupationsAtLeast 3
    cost := .free }
]

end Agricola
