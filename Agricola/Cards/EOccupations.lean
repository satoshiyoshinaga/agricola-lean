import Agricola.Card

namespace Agricola

/-- Eデッキ 職業（順次追加）の構造仕様定義 -/
def eOccupationCards : List CardSpec := [
  { id := 147, deck := .E, kind := .occupation
    nameJa := "畑商人", nameEn := "Land Agent"
    minPlayers := 3 },
  { id := 148, deck := .E, kind := .occupation
    nameJa := "大学者", nameEn := "Academic"
    minPlayers := 3 },
  { id := 149, deck := .E, kind := .occupation
    nameJa := "パン焼き長老", nameEn := "Master Baker"
    minPlayers := 4 },
  { id := 150, deck := .E, kind := .occupation
    nameJa := "パン職人", nameEn := "Baker"
    minPlayers := 1 },
  { id := 151, deck := .E, kind := .occupation
    nameJa := "建築士", nameEn := "Master Builder"
    minPlayers := 1 },
  { id := 152, deck := .E, kind := .occupation
    nameJa := "イチゴ集め", nameEn := "Berry Picker"
    minPlayers := 3 },
  { id := 153, deck := .E, kind := .occupation
    nameJa := "托鉢僧", nameEn := "Mendicant"
    minPlayers := 1 },
  { id := 154, deck := .E, kind := .occupation
    nameJa := "醸造師", nameEn := "Master Brewer"
    minPlayers := 1 },
  { id := 155, deck := .E, kind := .occupation
    nameJa := "パン屋", nameEn := "Bread Seller"
    minPlayers := 3 },
  { id := 156, deck := .E, kind := .occupation
    nameJa := "ブラシ作り", nameEn := "Brush Maker"
    minPlayers := 3
    initialCounters := [("boarCount", 0)] },
  { id := 157, deck := .E, kind := .occupation
    nameJa := "屋根がけ", nameEn := "Thatcher"
    minPlayers := 3 },
  { id := 158, deck := .E, kind := .occupation
    nameJa := "旋盤職人", nameEn := "Turner"
    minPlayers := 3 },
  { id := 159, deck := .E, kind := .occupation
    nameJa := "家長", nameEn := "Head of the Family"
    minPlayers := 4 },
  { id := 160, deck := .E, kind := .occupation
    nameJa := "農場主", nameEn := "Farmer"
    minPlayers := 4
    initialCounters := [("fencedOnce", 0)] },
  { id := 161, deck := .E, kind := .occupation
    nameJa := "漁師", nameEn := "Fisherman"
    minPlayers := 3 },
  { id := 162, deck := .E, kind := .occupation
    nameJa := "肉屋", nameEn := "Meat-seller"
    minPlayers := 1 },
  { id := 163, deck := .E, kind := .occupation
    nameJa := "畑守", nameEn := "Field Warden"
    minPlayers := 4 },
  { id := 164, deck := .E, kind := .occupation
    nameJa := "営林士", nameEn := "Master Forester"
    minPlayers := 4
    createsActionSpace := true },
  { id := 165, deck := .E, kind := .occupation
    nameJa := "自由農夫", nameEn := "Yeoman Farmer"
    minPlayers := 3 },
  { id := 166, deck := .E, kind := .occupation
    nameJa := "庭職人", nameEn := "Undergardener"
    minPlayers := 4 },
  { id := 167, deck := .E, kind := .occupation
    nameJa := "奇術師", nameEn := "Conjurer"
    minPlayers := 4 },
  { id := 168, deck := .E, kind := .occupation
    nameJa := "八百屋", nameEn := "Greengrocer"
    minPlayers := 3 },
  { id := 169, deck := .E, kind := .occupation
    nameJa := "昔語り", nameEn := "Storyteller"
    minPlayers := 4 },
  { id := 170, deck := .E, kind := .occupation
    nameJa := "大農場管理人", nameEn := "Estate Manager"
    minPlayers := 3 },
  { id := 171, deck := .E, kind := .occupation
    nameJa := "港湾労働者", nameEn := "Dock Worker"
    minPlayers := 1 },
  { id := 172, deck := .E, kind := .occupation
    nameJa := "族長", nameEn := "Chief"
    minPlayers := 1
    cost := .supply { food := 2 } },
  { id := 173, deck := .E, kind := .occupation
    nameJa := "族長の娘", nameEn := "Chief's Daughter"
    minPlayers := 1 },
  { id := 174, deck := .E, kind := .occupation
    nameJa := "家庭教師", nameEn := "Tutor"
    minPlayers := 1 },
  { id := 175, deck := .E, kind := .occupation
    nameJa := "柵管理人", nameEn := "Hedge Keeper"
    minPlayers := 1 },
  { id := 176, deck := .E, kind := .occupation
    nameJa := "木こり", nameEn := "Woodcutter"
    minPlayers := 1 },
  { id := 177, deck := .E, kind := .occupation
    nameJa := "木大工", nameEn := "Wooden Hut Builder"
    minPlayers := 3 },
  { id := 178, deck := .E, kind := .occupation
    nameJa := "小屋大工", nameEn := "Hut Builder"
    minPlayers := 4 },
  { id := 179, deck := .E, kind := .occupation
    nameJa := "販売人", nameEn := "Merchant"
    minPlayers := 1 },
  { id := 180, deck := .E, kind := .occupation
    nameJa := "小さい庭師", nameEn := "Hobby Farmer"
    minPlayers := 4 },
  { id := 181, deck := .E, kind := .occupation
    nameJa := "コック", nameEn := "Cook"
    minPlayers := 4 },
  { id := 182, deck := .E, kind := .occupation
    nameJa := "炭焼き", nameEn := "Charcoal Burner"
    minPlayers := 3 },
  { id := 183, deck := .E, kind := .occupation
    nameJa := "かご編み", nameEn := "Basketmaker"
    minPlayers := 4 },
  { id := 184, deck := .E, kind := .occupation
    nameJa := "小売人", nameEn := "Grocer"
    minPlayers := 1
    initialResourceStack := [.reed, .grain, .stone, .vegetable, .wood, .clay, .reed, .vegetable] },
  { id := 185, deck := .E, kind := .occupation
    nameJa := "レンガ焼き", nameEn := "Clay Firer"
    minPlayers := 4 },
  { id := 186, deck := .E, kind := .occupation
    nameJa := "レンガ屋", nameEn := "Clay Seller"
    minPlayers := 4 },
  { id := 187, deck := .E, kind := .occupation
    nameJa := "レンガ運び", nameEn := "Clay Deliveryman"
    minPlayers := 1 },
  { id := 188, deck := .E, kind := .occupation
    nameJa := "レンガ混ぜ", nameEn := "Clay Mixer"
    minPlayers := 1 },
  { id := 189, deck := .E, kind := .occupation
    nameJa := "君主", nameEn := "Lord of the Manor"
    minPlayers := 1 },
  { id := 190, deck := .E, kind := .occupation
    nameJa := "メイド", nameEn := "Maid"
    minPlayers := 1 },
  { id := 191, deck := .E, kind := .occupation
    nameJa := "左官屋", nameEn := "Mason"
    minPlayers := 1 },
  { id := 192, deck := .E, kind := .occupation
    nameJa := "パトロン", nameEn := "Patron"
    minPlayers := 4 },
  { id := 193, deck := .E, kind := .occupation
    nameJa := "牧師", nameEn := "Pastor"
    minPlayers := 4 },
  { id := 194, deck := .E, kind := .occupation
    nameJa := "鋤職人", nameEn := "Plough Driver"
    minPlayers := 1 },
  { id := 195, deck := .E, kind := .occupation
    nameJa := "鋤鍛冶", nameEn := "Plough Maker"
    minPlayers := 1 },
  { id := 196, deck := .E, kind := .occupation
    nameJa := "キノコ探し", nameEn := "Mushroom Collector"
    minPlayers := 1 },
  { id := 197, deck := .E, kind := .occupation
    nameJa := "ほら吹き", nameEn := "Braggart"
    minPlayers := 3 },
  { id := 198, deck := .E, kind := .occupation
    nameJa := "ネズミ捕り", nameEn := "Ratcatcher"
    minPlayers := 3
    prereq := .maxRound 9 },
  { id := 199, deck := .E, kind := .occupation
    nameJa := "改築屋", nameEn := "Renovator"
    minPlayers := 1 },
  { id := 200, deck := .E, kind := .occupation
    nameJa := "修理屋", nameEn := "Conservator"
    minPlayers := 1 },
  { id := 201, deck := .E, kind := .occupation
    nameJa := "牛使い", nameEn := "Cattle Whisperer"
    minPlayers := 4 },
  { id := 202, deck := .E, kind := .occupation
    nameJa := "季節労働者", nameEn := "Seasonal Worker"
    minPlayers := 1 },
  { id := 203, deck := .E, kind := .occupation
    nameJa := "羊飼い", nameEn := "Shepherd"
    minPlayers := 4 },
  { id := 204, deck := .E, kind := .occupation
    nameJa := "羊飼い親方", nameEn := "Master Shepherd"
    minPlayers := 4 },
  { id := 205, deck := .E, kind := .occupation
    nameJa := "葦集め", nameEn := "Reed Collector"
    minPlayers := 3 },
  { id := 206, deck := .E, kind := .occupation
    nameJa := "ブタ飼い", nameEn := "Swineherd"
    minPlayers := 4 },
  { id := 207, deck := .E, kind := .occupation
    nameJa := "厩番", nameEn := "Stablehand"
    minPlayers := 1 },
  { id := 208, deck := .E, kind := .occupation
    nameJa := "厩作り", nameEn := "Stablemaster"
    minPlayers := 1 },
  { id := 209, deck := .E, kind := .occupation
    nameJa := "石持ち", nameEn := "Quarryman"
    minPlayers := 3 },
  { id := 210, deck := .E, kind := .occupation
    nameJa := "石運び", nameEn := "Stone Carrier"
    minPlayers := 1 },
  { id := 211, deck := .E, kind := .occupation
    nameJa := "石切り", nameEn := "Stonecutter"
    minPlayers := 3 },
  { id := 212, deck := .E, kind := .occupation
    nameJa := "踊り手", nameEn := "Dancer"
    minPlayers := 4 },
  { id := 213, deck := .E, kind := .occupation
    nameJa := "家畜の世話人", nameEn := "Stockman"
    minPlayers := 4 },
  { id := 214, deck := .E, kind := .occupation
    nameJa := "陶工", nameEn := "Potter"
    minPlayers := 3 },
  { id := 215, deck := .E, kind := .occupation
    nameJa := "家畜小作人", nameEn := "Tenant Farmer"
    minPlayers := 4 },
  { id := 216, deck := .E, kind := .occupation
    nameJa := "家畜守", nameEn := "Animal Keeper"
    minPlayers := 4 },
  { id := 217, deck := .E, kind := .occupation
    nameJa := "代官", nameEn := "Reeve"
    minPlayers := 3 },
  { id := 218, deck := .E, kind := .occupation
    nameJa := "大工", nameEn := "Carpenter"
    minPlayers := 1 },
  { id := 341, deck := .E, kind := .occupation
    nameJa := "ギルド長", nameEn := "Guildmaster"
    minPlayers := 3 }
]

end Agricola
