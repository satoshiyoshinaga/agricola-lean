import Agricola.Card

namespace Agricola

/-- Eデッキ 小さい進歩 全53枚（Batch A 32枚 + Batch B 21枚）の構造仕様定義 -/
def eMinorCards : List CardSpec := [
  { id := 11, deck := .E, kind := .minorImprovement
    nameJa := "畑", nameEn := "Field"
    cost := .supply { food := 1 }
    passLeft := true },
  { id := 12, deck := .E, kind := .minorImprovement
    nameJa := "釣竿", nameEn := "Fishing Rod"
    cost := .supply { wood := 1 } },
  { id := 13, deck := .E, kind := .minorImprovement
    nameJa := "斧", nameEn := "Axe"
    cost := .supply { wood := 1, stone := 1 } },
  { id := 14, deck := .E, kind := .minorImprovement
    nameJa := "パン焼き暖炉", nameEn := "Baker's Oven"
    cost := .returnOven
    basePoints := 3
    hasBreadIcon := true
    isOven := true
    bakeSpec := some (some 2, 5) },
  { id := 15, deck := .E, kind := .minorImprovement
    nameJa := "パン焼き桶", nameEn := "Baking Tray"
    cost := .supply { wood := 1 } },
  { id := 16, deck := .E, kind := .minorImprovement
    nameJa := "建築資材", nameEn := "Building Material"
    cost := .free
    passLeft := true },
  { id := 17, deck := .E, kind := .minorImprovement
    nameJa := "風車小屋", nameEn := "Windmill"
    cost := .supply { wood := 3, stone := 1 }
    basePoints := 2 },
  { id := 18, deck := .E, kind := .minorImprovement
    nameJa := "マメ畑", nameEn := "Beanfield"
    prereq := .occupationsAtLeast 2
    cost := .free
    basePoints := 1
    initialVirtualFields := [{ seed := .vegetable, yieldAmount := 2, remaining := 0 }] },
  { id := 19, deck := .E, kind := .minorImprovement
    nameJa := "三つ足やかん", nameEn := "Gypsy's Crock"
    cost := .supply { clay := 2 }
    basePoints := 1 },
  { id := 20, deck := .E, kind := .minorImprovement
    nameJa := "簡易かまど", nameEn := "Simple Fireplace"
    cost := .supply { clay := 1 }
    basePoints := 1
    hasBreadIcon := true
    hasPanIcon := true
    bakeSpec := some (none, 2)
    cookRates := [(.vegetable, 2), (.sheep, 1), (.boar, 2), (.cattle, 3)] },
  { id := 21, deck := .E, kind := .minorImprovement
    nameJa := "木骨の小屋", nameEn := "Half-timbered House"
    cost := .supply { wood := 1, clay := 1, reed := 1, stone := 2 } },
  { id := 22, deck := .E, kind := .minorImprovement
    nameJa := "いかだ", nameEn := "Raft"
    cost := .supply { wood := 2 }
    basePoints := 1 },
  { id := 23, deck := .E, kind := .minorImprovement
    nameJa := "かいば桶", nameEn := "Manger"
    cost := .supply { wood := 2 } },
  { id := 24, deck := .E, kind := .minorImprovement
    nameJa := "檻", nameEn := "Animal Pen"
    prereq := .occupationsAtLeast 4
    cost := .supply { wood := 2 }
    basePoints := 1 },
  { id := 25, deck := .E, kind := .minorImprovement
    nameJa := "スパイス", nameEn := "Spices"
    cost := .free },
  { id := 26, deck := .E, kind := .minorImprovement
    nameJa := "かんな", nameEn := "Plane"
    cost := .supply { wood := 1 } },
  { id := 27, deck := .E, kind := .minorImprovement
    nameJa := "木の暖炉", nameEn := "Wood-fired Oven"
    cost := .supply { wood := 3, stone := 1 }
    basePoints := 2
    hasBreadIcon := true
    isOven := true
    bakeSpec := some (none, 3) },
  { id := 28, deck := .E, kind := .minorImprovement
    nameJa := "木のスリッパ", nameEn := "Clogs"
    cost := .supply { wood := 1 } },
  { id := 29, deck := .E, kind := .minorImprovement
    nameJa := "角笛", nameEn := "Shepherd's Pipe"
    prereq := .sheepAtLeast 1
    cost := .free },
  { id := 30, deck := .E, kind := .minorImprovement
    nameJa := "カヌー", nameEn := "Canoe"
    prereq := .occupationsAtLeast 2
    cost := .supply { wood := 2 }
    basePoints := 1 },
  { id := 31, deck := .E, kind := .minorImprovement
    nameJa := "鯉の池", nameEn := "Carp Pond"
    prereq := .all [.occupationsAtLeast 1, .improvementsAtLeast 2]
    cost := .free
    basePoints := 1 },
  { id := 32, deck := .E, kind := .minorImprovement
    nameJa := "じゃがいも掘り", nameEn := "Potato Dibber"
    cost := .supply { wood := 1 } },
  { id := 33, deck := .E, kind := .minorImprovement
    nameJa := "陶器", nameEn := "Ceramics"
    prereq := .ownsBakingOven
    cost := .supply { clay := 1 } },
  { id := 34, deck := .E, kind := .minorImprovement
    nameJa := "かご", nameEn := "Basket"
    cost := .supply { reed := 1 } },
  { id := 35, deck := .E, kind := .minorImprovement
    nameJa := "穀物スコップ", nameEn := "Corn Scoop"
    cost := .supply { wood := 1 } },
  { id := 36, deck := .E, kind := .minorImprovement
    nameJa := "レンガの屋根", nameEn := "Clay Roof"
    prereq := .occupationsAtLeast 1
    cost := .free
    basePoints := 1 },
  { id := 37, deck := .E, kind := .minorImprovement
    nameJa := "レンガの柱", nameEn := "Clay Supports"
    cost := .supply { wood := 2 } },
  { id := 38, deck := .E, kind := .minorImprovement
    nameJa := "聖マリア像", nameEn := "Madonna Statue"
    cost := .sacrificeImprovements 2
    basePoints := 2 },
  { id := 39, deck := .E, kind := .minorImprovement
    nameJa := "露店", nameEn := "Market Stall"
    cost := .supply { grain := 1 }
    passLeft := true },
  { id := 40, deck := .E, kind := .minorImprovement
    nameJa := "小牧場", nameEn := "Mini Pasture"
    cost := .supply { food := 2 }
    passLeft := true },
  { id := 41, deck := .E, kind := .minorImprovement
    nameJa := "石臼", nameEn := "Millstone"
    cost := .supply { stone := 1 } },
  { id := 42, deck := .E, kind := .minorImprovement
    nameJa := "親切な隣人", nameEn := "Helpful Neighbors"
    cost := .either (.supply { wood := 1 }) (.supply { clay := 1 })
    passLeft := true },
  { id := 43, deck := .E, kind := .minorImprovement
    nameJa := "果物の木", nameEn := "Fruit Tree"
    prereq := .occupationsAtLeast 3
    cost := .free
    basePoints := 1 },
  { id := 44, deck := .E, kind := .minorImprovement
    nameJa := "離れのトイレ", nameEn := "Outhouse"
    prereq := .otherPlayerOccupationsUnder 2
    cost := .supply { wood := 1, clay := 1 }
    basePoints := 2 },
  { id := 45, deck := .E, kind := .minorImprovement
    nameJa := "個人の森", nameEn := "Private Forest"
    cost := .supply { food := 2 } },
  { id := 46, deck := .E, kind := .minorImprovement
    nameJa := "荷車", nameEn := "Sack Cart"
    prereq := .occupationsAtLeast 2
    cost := .supply { wood := 2 } },
  { id := 47, deck := .E, kind := .minorImprovement
    nameJa := "レタス畑", nameEn := "Lettuce Patch"
    prereq := .occupationsAtLeast 3
    cost := .free
    basePoints := 1
    initialVirtualFields := [{ seed := .vegetable, yieldAmount := 2, remaining := 0 }] },
  { id := 48, deck := .E, kind := .minorImprovement
    nameJa := "葦の池", nameEn := "Reed Pond"
    prereq := .occupationsAtLeast 3
    cost := .free
    basePoints := 1 },
  { id := 49, deck := .E, kind := .minorImprovement
    nameJa := "書き机", nameEn := "Writing Desk"
    prereq := .occupationsAtLeast 2
    cost := .supply { wood := 1 }
    basePoints := 1 },
  { id := 50, deck := .E, kind := .minorImprovement
    nameJa := "へら", nameEn := "Builder's Trowel"
    cost := .supply { wood := 1 } },
  { id := 51, deck := .E, kind := .minorImprovement
    nameJa := "糸巻き棒", nameEn := "Spindle"
    cost := .supply { wood := 1 } },
  { id := 52, deck := .E, kind := .minorImprovement
    nameJa := "厩", nameEn := "Stable"
    cost := .supply { wood := 1 }
    passLeft := true },
  { id := 53, deck := .E, kind := .minorImprovement
    nameJa := "攪乳器", nameEn := "Butter Churn"
    cost := .supply { wood := 2 } },
  { id := 54, deck := .E, kind := .minorImprovement
    nameJa := "石切り場", nameEn := "Quarry"
    prereq := .occupationsAtLeast 4
    cost := .free
    basePoints := 2 },
  { id := 55, deck := .E, kind := .minorImprovement
    nameJa := "石の家増築", nameEn := "Stone House Extension"
    prereq := .houseTypeIs .stone
    cost := .supply { stone := 3, reed := 1 }
    passLeft := true },
  { id := 56, deck := .E, kind := .minorImprovement
    nameJa := "石ばさみ", nameEn := "Stone Tongs"
    cost := .supply { wood := 1 } },
  { id := 57, deck := .E, kind := .minorImprovement
    nameJa := "ハト小屋", nameEn := "Dovecote"
    cost := .supply { stone := 2 }
    basePoints := 2 },
  { id := 58, deck := .E, kind := .minorImprovement
    nameJa := "家畜庭", nameEn := "Animal Yard"
    prereq := .occupationsAtLeast 1
    cost := .supply { wood := 2 }
    basePoints := 1 },
  { id := 59, deck := .E, kind := .minorImprovement
    nameJa := "水飲み場", nameEn := "Drinking Trough"
    cost := .supply { wood := 2 }
    basePoints := 1 },
  { id := 60, deck := .E, kind := .minorImprovement
    nameJa := "家畜市場", nameEn := "Cattle Market"
    cost := .livestock .sheep 1
    passLeft := true },
  { id := 61, deck := .E, kind := .minorImprovement
    nameJa := "鋤車", nameEn := "Riding Plough"
    prereq := .occupationsAtLeast 3
    cost := .supply { wood := 4 }
    initialCounters := [("usesLeft", 2)] },
  { id := 62, deck := .E, kind := .minorImprovement
    nameJa := "折り返し鋤", nameEn := "Turnwrest Plow"
    prereq := .occupationsAtLeast 2
    cost := .supply { wood := 3 }
    initialCounters := [("usesLeft", 1)] },
  { id := 338, deck := .E, kind := .minorImprovement
    nameJa := "強力餌", nameEn := "Feed Pellets"
    cost := .free }
]

end Agricola
