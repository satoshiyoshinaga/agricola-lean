import Agricola.Card

namespace Agricola

/-- Iデッキ 小さい進歩（順次追加、最終43枚: No.63–104, 337）の構造仕様定義 -/
def iMinorCards : List CardSpec := [
  { id := 337, deck := .I, kind := .minorImprovement
    nameJa := "レンガ置き場", nameEn := "Clay Deposit"
    prereq := .occupationsAtLeast 3
    cost := .free
    createsActionSpace := true }
]

end Agricola
