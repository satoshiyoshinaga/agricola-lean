import Agricola.Basic

namespace Agricola

open Lean (ToJson FromJson)

/-- 累積スペースか即時スペースかの区分 -/
inductive SpaceKind where
  | accumulative (res : Resource) (perRound : Nat)
  | accumulativeAnimal (animal : Animal) (perRound : Nat)
  | action
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 旧版アグリコラ 5人戦のアクションスペースID（Milestone 1 骨格） -/
inductive ActionSpaceId where
  -- 基本スペース（全人数共通の10箇所）
  | buildRoomsOrStables
  | startingPlayerAndMinor
  | take1Grain
  | plow1Field
  | occupationBasic
  | dayLaborer
  | wood3
  | clay1
  | reed1
  | fishing
  -- 5人戦用追加スペース（詳細効果はルールブック照合の上で実装）
  | wood4
  | clay3
  | reedStoneWood
  | occupation5p
  | familyGrowthOrAnimalMarket
  | travelingPlayers
  -- ラウンドカード（14枚・ステージ1〜6）
  | roundSheep         -- Stage 1
  | roundFences        -- Stage 1
  | roundMajorOrMinor  -- Stage 1
  | roundSowAndBake    -- Stage 1
  | roundFamilyGrowth  -- Stage 2
  | roundStone1        -- Stage 2
  | roundRenovation1   -- Stage 2
  | roundVegetable     -- Stage 3
  | roundBoar          -- Stage 3
  | roundStone2        -- Stage 4
  | roundCattle        -- Stage 4
  | roundPlowAndSow    -- Stage 5
  | roundFamilyNoRoom  -- Stage 5
  | roundRenovation2   -- Stage 6
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- ステージ番号（1〜6）から対応するラウンドカード群を返す -/
def stageCards (stage : Fin 6) : List ActionSpaceId :=
  match stage.val with
  | 0 => [.roundSheep, .roundFences, .roundMajorOrMinor, .roundSowAndBake]
  | 1 => [.roundFamilyGrowth, .roundStone1, .roundRenovation1]
  | 2 => [.roundVegetable, .roundBoar]
  | 3 => [.roundStone2, .roundCattle]
  | 4 => [.roundPlowAndSow, .roundFamilyNoRoom]
  | _ => [.roundRenovation2]

end Agricola
