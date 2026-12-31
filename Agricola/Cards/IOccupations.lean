import Agricola.Card

namespace Agricola

/-- Iデッキ 職業（順次追加、最終48枚: No.219–265, 340）の構造仕様定義 -/
def iOccupationCards : List CardSpec := [
  { id := 249, deck := .I, kind := .occupation
    nameJa := "人形使い", nameEn := "Puppeteer"
    minPlayers := 4 }
]

end Agricola
