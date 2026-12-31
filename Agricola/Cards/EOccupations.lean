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
    minPlayers := 4 }
]

end Agricola
