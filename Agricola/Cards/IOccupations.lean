import Agricola.Card

namespace Agricola

/-- Iデッキ 職業（順次追加、Batch 4: 219–250）の構造仕様定義 -/
def iOccupationCards : List CardSpec := [
  { id := 219, deck := .I, kind := .occupation
    nameJa := "畑農", nameEn := "Fieldsman"
    minPlayers := 1 },
  { id := 220, deck := .I, kind := .occupation
    nameJa := "井戸掘り", nameEn := "Well Builder"
    minPlayers := 1 },
  { id := 221, deck := .I, kind := .occupation
    nameJa := "村の長老", nameEn := "Village Elder"
    minPlayers := 3 },
  { id := 222, deck := .I, kind := .occupation
    nameJa := "成り上がり", nameEn := "Social Climber"
    minPlayers := 4 },
  { id := 223, deck := .I, kind := .occupation
    nameJa := "収穫手伝い", nameEn := "Harvest Helper"
    minPlayers := 3 },
  { id := 224, deck := .I, kind := .occupation
    nameJa := "畑作人", nameEn := "Field Worker"
    minPlayers := 3 },
  { id := 225, deck := .I, kind := .occupation
    nameJa := "畑番", nameEn := "Field Watchman"
    minPlayers := 1 },
  { id := 226, deck := .I, kind := .occupation
    nameJa := "庭師", nameEn := "Gardener"
    minPlayers := 1 },
  { id := 227, deck := .I, kind := .occupation
    nameJa := "共同体長", nameEn := "Church Warden"
    minPlayers := 1 },
  { id := 228, deck := .I, kind := .occupation
    nameJa := "商人", nameEn := "Businessman"
    minPlayers := 3 },
  { id := 229, deck := .I, kind := .occupation
    nameJa := "ごますり", nameEn := "Sycophant"
    minPlayers := 4 },
  { id := 230, deck := .I, kind := .occupation
    nameJa := "穴掘り", nameEn := "Clay Digger"
    minPlayers := 4
    createsActionSpace := true },
  { id := 231, deck := .I, kind := .occupation
    nameJa := "召使", nameEn := "Manservant"
    minPlayers := 1 },
  { id := 232, deck := .I, kind := .occupation
    nameJa := "産婆", nameEn := "Midwife"
    minPlayers := 4 },
  { id := 233, deck := .I, kind := .occupation
    nameJa := "農場管理", nameEn := "Farm Steward"
    minPlayers := 1 },
  { id := 234, deck := .I, kind := .occupation
    nameJa := "材木買い付け人", nameEn := "Wood Buyer"
    minPlayers := 3 },
  { id := 235, deck := .I, kind := .occupation
    nameJa := "木材集め", nameEn := "Wood Collector"
    minPlayers := 1 },
  { id := 236, deck := .I, kind := .occupation
    nameJa := "小作人", nameEn := "Hide Farmer"
    minPlayers := 3 },
  { id := 237, deck := .I, kind := .occupation
    nameJa := "旅芸人", nameEn := "Juggler"
    minPlayers := 4 },
  { id := 238, deck := .I, kind := .occupation
    nameJa := "収入役", nameEn := "Chamberlain"
    minPlayers := 1 },
  { id := 239, deck := .I, kind := .occupation
    nameJa := "脱穀職人", nameEn := "Corn Profiteer"
    minPlayers := 4 },
  { id := 240, deck := .I, kind := .occupation
    nameJa := "牛の飼育士", nameEn := "Cowherd"
    minPlayers := 3 },
  { id := 241, deck := .I, kind := .occupation
    nameJa := "レンガ積み", nameEn := "Clay Plasterer"
    minPlayers := 1 },
  { id := 242, deck := .I, kind := .occupation
    nameJa := "レンガ大工", nameEn := "Clay Hut Builder"
    minPlayers := 1 },
  { id := 243, deck := .I, kind := .occupation
    nameJa := "レンガ貼り", nameEn := "Bricklayer"
    minPlayers := 1 },
  { id := 244, deck := .I, kind := .occupation
    nameJa := "居候", nameEn := "Layabout"
    minPlayers := 1 },
  { id := 245, deck := .I, kind := .occupation
    nameJa := "てき屋", nameEn := "Market Crier"
    minPlayers := 3 },
  { id := 246, deck := .I, kind := .occupation
    nameJa := "乳搾り", nameEn := "Milking Hand"
    minPlayers := 4 },
  { id := 247, deck := .I, kind := .occupation
    nameJa := "精肉屋", nameEn := "Butcher"
    minPlayers := 1 },
  { id := 248, deck := .I, kind := .occupation
    nameJa := "網漁師", nameEn := "Net Fisherman"
    minPlayers := 1 },
  { id := 249, deck := .I, kind := .occupation
    nameJa := "人形使い", nameEn := "Puppeteer"
    minPlayers := 4 },
  { id := 250, deck := .I, kind := .occupation
    nameJa := "羊使い", nameEn := "Sheep Whisperer"
    minPlayers := 4 }
]

end Agricola
