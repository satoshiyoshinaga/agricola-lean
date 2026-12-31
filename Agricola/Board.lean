import Agricola.Basic

namespace Agricola

open Lean (ToJson FromJson)

/-- 累積スペースか即時スペースかの区分 -/
inductive SpaceKind where
  | accumulative (res : Resource) (perRound : Nat)
  | accumulativeAnimal (animal : Animal) (perRound : Nat)
  | action
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 毎ラウンドの累積補充仕様 -/
inductive AccumSpec where
  | none
  | resource (res : Resource) (amount : Nat)
  | animal (anim : Animal) (amount : Nat)
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 旧版アグリコラ（2007年版）5人戦のアクションスペースID -/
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
  -- 5人戦用追加スペース（旧版2007年ルールの6箇所）
  | wood4                        -- 毎ラウンド 木+4 累積
  | clay3                        -- 毎ラウンド レンガ+3 累積
  | reedStoneWood                -- 毎ラウンド 葦+1 累積（累積葦＋石1＋木1）
  | build1RoomOrTravelingPlayers -- 毎ラウンド 食料+1 累積（部屋1増築 or 小劇場の累積食料獲得）
  | occupationOrFamilyFromR5     -- 職業1枚（1-2枚目1食料、3枚目以降2食料）or R5以降空き部屋あり家族成長
  | animalMarket5p               -- 非累積：羊1+食料1 / 猪1 / 食料1払って牛1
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
  -- カード効果で動的に場へ追加されるアクションスペース（例：酒場 No.100、レンガ置き場 No.337）
  | cardSpace (cardId : Nat) (owner : PlayerId)
  deriving Repr, BEq, DecidableEq, Inhabited, ToJson, FromJson

/-- 各アクションスペースの毎ラウンド累積補充仕様 -/
def ActionSpaceId.accumSpec : ActionSpaceId → AccumSpec
  | .wood3                        => .resource .wood 3
  | .clay1                        => .resource .clay 1
  | .reed1                        => .resource .reed 1
  | .fishing                      => .resource .food 1
  | .wood4                        => .resource .wood 4
  | .clay3                        => .resource .clay 3
  | .reedStoneWood                => .resource .reed 1
  | .build1RoomOrTravelingPlayers => .resource .food 1
  | .roundSheep                   => .animal .sheep 1
  | .roundStone1                  => .resource .stone 1
  | .roundBoar                    => .animal .boar 1
  | .roundStone2                  => .resource .stone 1
  | .roundCattle                  => .animal .cattle 1
  | .cardSpace 164 _              => .resource .wood 2
  | .cardSpace 230 _              => .resource .clay 1
  | _                             => .none

/-- 5人戦でラウンド1から公開されている基本16マス（共通10＋5人戦追加6） -/
def baseSpaces5p : List ActionSpaceId := [
  .buildRoomsOrStables,
  .startingPlayerAndMinor,
  .take1Grain,
  .plow1Field,
  .occupationBasic,
  .dayLaborer,
  .wood3,
  .clay1,
  .reed1,
  .fishing,
  .wood4,
  .clay3,
  .reedStoneWood,
  .build1RoomOrTravelingPlayers,
  .occupationOrFamilyFromR5,
  .animalMarket5p
]

/-- ステージ番号（1〜6）から対応するラウンドカード群を返す -/
def stageCards (stage : Fin 6) : List ActionSpaceId :=
  match stage.val with
  | 0 => [.roundSheep, .roundFences, .roundMajorOrMinor, .roundSowAndBake]
  | 1 => [.roundFamilyGrowth, .roundStone1, .roundRenovation1]
  | 2 => [.roundVegetable, .roundBoar]
  | 3 => [.roundStone2, .roundCattle]
  | 4 => [.roundPlowAndSow, .roundFamilyNoRoom]
  | _ => [.roundRenovation2]

/-- デフォルトのラウンドカード山（ステージ1〜6、計14枚） -/
def defaultRoundDeck : Array ActionSpaceId := #[
  -- Stage 1 (Rounds 1-4)
  .roundSheep, .roundFences, .roundMajorOrMinor, .roundSowAndBake,
  -- Stage 2 (Rounds 5-7)
  .roundFamilyGrowth, .roundStone1, .roundRenovation1,
  -- Stage 3 (Rounds 8-9)
  .roundVegetable, .roundBoar,
  -- Stage 4 (Rounds 10-11)
  .roundStone2, .roundCattle,
  -- Stage 5 (Rounds 12-13)
  .roundPlowAndSow, .roundFamilyNoRoom,
  -- Stage 6 (Round 14)
  .roundRenovation2
]

def nextRand (state : Nat) : Nat :=
  (state * 6364136223846793005 + 1442695040888963407) % (2 ^ 64)

def shuffleList {α : Type} : List α → Nat → List α × Nat
  | [], s => ([], s)
  | [x], s => ([x], s)
  | x :: xs, s =>
    let (rest, s1) := shuffleList xs s
    let s2 := nextRand s1
    let idx := s2 % (rest.length + 1)
    ((rest.take idx) ++ [x] ++ (rest.drop idx), s2)

/-- ステージ1〜6の各ステージ内でラウンドカードをシャッフルし、14枚の山札を生成する -/
def shuffleRoundDeck (seed : Nat) : Array ActionSpaceId :=
  let stages : List (Fin 6) := [
    ⟨0, by decide⟩, ⟨1, by decide⟩, ⟨2, by decide⟩,
    ⟨3, by decide⟩, ⟨4, by decide⟩, ⟨5, by decide⟩
  ]
  let initRand := nextRand (seed + 1)
  let (deck, _) := stages.foldl
    (fun (acc, rng) stg =>
      let (shuffled, rng') := shuffleList (stageCards stg) rng
      (acc ++ shuffled, rng'))
    ([], initRand)
  deck.toArray

end Agricola
