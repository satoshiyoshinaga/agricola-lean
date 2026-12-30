import Agricola.Card

namespace Agricola

/-- Eデッキ 小さい進歩 Batch A（32/53 枚）の構造仕様定義 -/
def eMinorCards : List CardSpec := [
  { id := 11, deck := .E, kind := .minorImprovement
    nameJa := "畑", nameEn := "Field"
    cost := .supply { food := 1 }
    passLeft := true },
  { id := 12, deck := .E, kind := .minorImprovement
    nameJa := "釣竿", nameEn := "Fishing Rod"
    cost := .supply { wood := 1 } },
  { id := 16, deck := .E, kind := .minorImprovement
    nameJa := "建築資材", nameEn := "Building Material"
    cost := .free
    passLeft := true },
  { id := 18, deck := .E, kind := .minorImprovement
    nameJa := "マメ畑", nameEn := "Beanfield"
    prereq := .occupationsAtLeast 2
    cost := .free
    basePoints := 1
    initialVirtualFields := [{ seed := .vegetable, yieldAmount := 2, remaining := 0 }] },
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
  { id := 35, deck := .E, kind := .minorImprovement
    nameJa := "穀物スコップ", nameEn := "Corn Scoop"
    cost := .supply { wood := 1 } },
  { id := 38, deck := .E, kind := .minorImprovement
    nameJa := "聖マリア像", nameEn := "Madonna Statue"
    cost := .sacrificeImprovements 2
    basePoints := 2 },
  { id := 39, deck := .E, kind := .minorImprovement
    nameJa := "露店", nameEn := "Market Stall"
    cost := .supply { grain := 1 }
    passLeft := true },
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
  { id := 48, deck := .E, kind := .minorImprovement
    nameJa := "葦の池", nameEn := "Reed Pond"
    prereq := .occupationsAtLeast 3
    cost := .free
    basePoints := 1 },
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
    passLeft := true }
]

end Agricola
