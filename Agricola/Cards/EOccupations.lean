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
    minPlayers := 3 }
]

end Agricola
