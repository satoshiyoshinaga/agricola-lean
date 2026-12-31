import Agricola.Card

namespace Agricola

/-- Kデッキ 職業（順次追加、最終48枚: No.266–312, 342）の構造仕様定義 -/
def kOccupationCards : List CardSpec := [
  { id := 266, deck := .K, kind := .occupation
    nameJa := "畑好き", nameEn := "Serf", minPlayers := 4 },
  { id := 267, deck := .K, kind := .occupation
    nameJa := "養父母", nameEn := "Adoptive Parents", minPlayers := 1 },
  { id := 268, deck := .K, kind := .occupation
    nameJa := "出来高労働者", nameEn := "Pieceworker", minPlayers := 1 },
  { id := 269, deck := .K, kind := .occupation
    nameJa := "曲芸師", nameEn := "Acrobat", minPlayers := 4 },
  { id := 270, deck := .K, kind := .occupation
    nameJa := "乳母", nameEn := "Wet Nurse", minPlayers := 1 },
  { id := 271, deck := .K, kind := .occupation
    nameJa := "職業訓練士", nameEn := "Educator", minPlayers := 4 },
  { id := 272, deck := .K, kind := .occupation
    nameJa := "梁打ち", nameEn := "Frame Builder", minPlayers := 1 },
  { id := 273, deck := .K, kind := .occupation
    nameJa := "骨細工", nameEn := "Basin Maker", minPlayers := 4 },
  { id := 274, deck := .K, kind := .occupation
    nameJa := "有機農業者", nameEn := "Organic Farmer", minPlayers := 1 },
  { id := 275, deck := .K, kind := .occupation
    nameJa := "ぶらつき学生", nameEn := "Perpetual Student", minPlayers := 4 },
  { id := 276, deck := .K, kind := .occupation
    nameJa := "村長", nameEn := "Constable", minPlayers := 3 },
  { id := 277, deck := .K, kind := .occupation
    nameJa := "工場主", nameEn := "Manufacturer", minPlayers := 3 },
  { id := 278, deck := .K, kind := .occupation
    nameJa := "林務官", nameEn := "Forester", minPlayers := 1
    initialVirtualFields := [
      { seed := .wood, yieldAmount := 3, remaining := 0 },
      { seed := .wood, yieldAmount := 3, remaining := 0 },
      { seed := .wood, yieldAmount := 3, remaining := 0 }
    ] },
  { id := 279, deck := .K, kind := .occupation
    nameJa := "学者", nameEn := "Scholar", minPlayers := 1 },
  { id := 280, deck := .K, kind := .occupation
    nameJa := "革なめし工", nameEn := "Tanner", minPlayers := 3 },
  { id := 281, deck := .K, kind := .occupation
    nameJa := "行商人", nameEn := "Traveling Salesman", minPlayers := 1 },
  { id := 282, deck := .K, kind := .occupation
    nameJa := "執事", nameEn := "House Steward", minPlayers := 3 },
  { id := 283, deck := .K, kind := .occupation
    nameJa := "木材運び", nameEn := "Wood Deliveryman", minPlayers := 1 },
  { id := 284, deck := .K, kind := .occupation
    nameJa := "木材配り", nameEn := "Wood Distributor", minPlayers := 1 },
  { id := 285, deck := .K, kind := .occupation
    nameJa := "ブリキ職人", nameEn := "Tinsmith", minPlayers := 3 },
  { id := 286, deck := .K, kind := .occupation
    nameJa := "小農夫", nameEn := "Smallholder", minPlayers := 1 },
  { id := 287, deck := .K, kind := .occupation
    nameJa := "倉庫主", nameEn := "Storehouse Clerk", minPlayers := 4 },
  { id := 288, deck := .K, kind := .occupation
    nameJa := "倉庫番", nameEn := "Storehouse Keeper", minPlayers := 4 },
  { id := 289, deck := .K, kind := .occupation
    nameJa := "営農家", nameEn := "Countryman", minPlayers := 4 },
  { id := 290, deck := .K, kind := .occupation
    nameJa := "レンガ職人", nameEn := "Clay Worker", minPlayers := 1 },
  { id := 291, deck := .K, kind := .occupation
    nameJa := "愛人", nameEn := "Lover", minPlayers := 3
    cost := .supply { food := 4 } },
  { id := 292, deck := .K, kind := .occupation
    nameJa := "露天商の女", nameEn := "Market Woman", minPlayers := 1 },
  { id := 293, deck := .K, kind := .occupation
    nameJa := "鋤手", nameEn := "Ploughman", minPlayers := 1 },
  { id := 294, deck := .K, kind := .occupation
    nameJa := "柴結び", nameEn := "Brushwood Collector", minPlayers := 3 },
  { id := 295, deck := .K, kind := .occupation
    nameJa := "牛飼い", nameEn := "Cattle Breeder", minPlayers := 4 },
  { id := 296, deck := .K, kind := .occupation
    nameJa := "種屋", nameEn := "Seed Seller", minPlayers := 3 },
  { id := 297, deck := .K, kind := .occupation
    nameJa := "羊農", nameEn := "Sheep Farmer", minPlayers := 3 },
  { id := 298, deck := .K, kind := .occupation
    nameJa := "羊番", nameEn := "Shepherd Boy", minPlayers := 4 },
  { id := 299, deck := .K, kind := .occupation
    nameJa := "畜殺人", nameEn := "Slaughterman", minPlayers := 3 },
  { id := 300, deck := .K, kind := .occupation
    nameJa := "火酒作り", nameEn := "Schnaps Distiller", minPlayers := 1 },
  { id := 301, deck := .K, kind := .occupation
    nameJa := "彫刻家", nameEn := "Wood Carver", minPlayers := 1 },
  { id := 302, deck := .K, kind := .occupation
    nameJa := "猪使い", nameEn := "Pig Whisperer", minPlayers := 4 },
  { id := 303, deck := .K, kind := .occupation
    nameJa := "石打ち", nameEn := "Stone Breaker", minPlayers := 4 },
  { id := 304, deck := .K, kind := .occupation
    nameJa := "獣医", nameEn := "Veterinarian", minPlayers := 4
    initialCounters := [("white", 4), ("black", 3), ("brown", 2)] },
  { id := 305, deck := .K, kind := .occupation
    nameJa := "家畜主", nameEn := "Animal Handler", minPlayers := 4 },
  { id := 306, deck := .K, kind := .occupation
    nameJa := "調教師", nameEn := "Animal Tamer", minPlayers := 1 },
  { id := 307, deck := .K, kind := .occupation
    nameJa := "家畜飼い", nameEn := "Animal Breeder", minPlayers := 4 },
  { id := 308, deck := .K, kind := .occupation
    nameJa := "職場長", nameEn := "Foreman", minPlayers := 4 },
  { id := 309, deck := .K, kind := .occupation
    nameJa := "織工", nameEn := "Weaver", minPlayers := 4 },
  { id := 310, deck := .K, kind := .occupation
    nameJa := "資材商人", nameEn := "Resource Seller", minPlayers := 1
    initialResourceStack := [.wood, .clay, .reed, .clay, .stone, .clay, .stone] },
  { id := 311, deck := .K, kind := .occupation
    nameJa := "魔術使い", nameEn := "Magician", minPlayers := 4 },
  { id := 312, deck := .K, kind := .occupation
    nameJa := "柵見張り", nameEn := "Fence Overseer", minPlayers := 1 },
  { id := 342, deck := .K, kind := .occupation
    nameJa := "猛獣使い", nameEn := "Animal Trainer", minPlayers := 4 }
]

end Agricola
