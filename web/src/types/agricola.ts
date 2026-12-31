export type Resource = "wood" | "clay" | "reed" | "stone" | "food" | "grain" | "vegetable";
export type Animal = "sheep" | "boar" | "cattle";
export type HouseType = "wood" | "clay" | "stone";
export type CropKind = "grain" | "vegetable";
export type CookItem = "vegetable" | "sheep" | "boar" | "cattle";
export type DeckId = "E" | "I" | "K";
export type CardKind = "occupation" | "minorImprovement";

export type MajorImprovementId =
  | "fireplace2"
  | "fireplace3"
  | "cookingHearth4"
  | "cookingHearth5"
  | "clayOven"
  | "stoneOven"
  | "joinery"
  | "pottery"
  | "basketmakersWorkshop"
  | "well";

export type StandardSpaceId =
  | "buildRoomsOrStables"
  | "startingPlayerAndMinor"
  | "take1Grain"
  | "plow1Field"
  | "occupationBasic"
  | "dayLaborer"
  | "wood3"
  | "clay1"
  | "reed1"
  | "fishing"
  | "wood4"
  | "clay3"
  | "reedStoneWood"
  | "build1RoomOrTravelingPlayers"
  | "occupationOrFamilyFromR5"
  | "animalMarket5p"
  | "roundSheep"
  | "roundFences"
  | "roundMajorOrMinor"
  | "roundSowAndBake"
  | "roundFamilyGrowth"
  | "roundStone1"
  | "roundRenovation1"
  | "roundVegetable"
  | "roundBoar"
  | "roundStone2"
  | "roundCattle"
  | "roundPlowAndSow"
  | "roundFamilyNoRoom"
  | "roundRenovation2";

export type ActionSpaceId = StandardSpaceId | { cardSpace: { cardId: number; owner: number } };

export interface Coord {
  row: number;
  col: number;
}

export type Tile =
  | "empty"
  | "room"
  | "pasture"
  | { field: { crop: [CropKind, number] | null } };

export interface Cell {
  tile: Tile;
  hasStable: boolean;
}

export type FenceEdge =
  | { horiz: { row: number; col: number } }
  | { vert: { row: number; col: number } };

export interface Farm {
  houseType: HouseType;
  cells: Cell[];
  fences: FenceEdge[];
}

export interface Supply {
  wood: number;
  clay: number;
  reed: number;
  stone: number;
  food: number;
  grain: number;
  vegetable: number;
}

export interface Livestock {
  sheep: number;
  boar: number;
  cattle: number;
}

export interface PastureInfo {
  cells: Coord[];
  stables: number;
  capacity: number;
}

export interface ScoreSummary {
  fields: number;
  pastures: number;
  grain: number;
  vegetable: number;
  sheep: number;
  boar: number;
  cattle: number;
  unusedSpaces: number;
  fencedStables: number;
  houseType: HouseType;
  rooms: number;
  familyMembers: number;
  beggingCards: number;
  cardPoints: number;
  bonusPoints: number;
}

export interface SpaceState {
  id: ActionSpaceId;
  accumulated: number;
  occupants: number[];
  bonusFood: number;
  bonusWood: number;
}

export interface VirtualFieldSlot {
  seed: Resource;
  yieldAmount: number;
  remaining: number;
}

export interface CardRuntimeState {
  cardId: number;
  resourceStack: Resource[];
  counters: [string, number][];
  virtualFields: VirtualFieldSlot[];
  usedOnce: boolean;
}

export interface CardCatalogEntry {
  id: number;
  deck: DeckId;
  kind: CardKind;
  nameJa: string;
  nameEn: string;
  minPlayers: number;
  basePoints: number;
  passLeft: boolean;
  hasBreadIcon: boolean;
  hasPanIcon: boolean;
  isOven: boolean;
  bakeSpec?: [number | null, number] | null;
  cookRates?: [CookItem, number][];
  hasEitherCost?: boolean;
  returnMajorKind?: string | null;
  sacrificeCount?: number;
  prerequisite?: string | null;
  cost?: string | null;
  description?: string | null;
  isOfficialJa?: boolean;
  specialVictoryPoint?: string | null;
}

export interface PendingPrompt {
  id: string;
  player: number;
  sourceCard: number;
  description: string;
  options: ChoiceOption[];
}

export interface PublicPlayerView {
  id: number;
  supply: Supply;
  livestock: Livestock;
  farm: Farm;
  familyMembers: number;
  availableWorkers: number;
  newborns: number;
  stablesInStock: number;
  fencesInStock: number;
  beggingCards: number;
  occupationsCount: number;
  majors: MajorImprovementId[];
  scheduledFood: [number, number][];
  scheduledResources: [number, Resource, number][];
  scheduledAnimals: [number, Animal, number][];
  usedWorkshops: MajorImprovementId[];
  usedHarvestCards: number[];
  playedOccupations: number[];
  playedMinors: number[];
  cardStates: CardRuntimeState[];
  bonusPointsEarned: number;
  handOccupationCount: number;
  handMinorCount: number;
  draftOccCount: number;
  draftMinorCount: number;
  draftPicked: boolean;
  pastures: PastureInfo[];
  requiredFood: number;
  scoreSummary: ScoreSummary;
  totalScore: number;
}

export interface PublicGameView {
  round: number;
  phase: unknown;
  startPlayer: number;
  spaces: SpaceState[];
  roundDeck: ActionSpaceId[];
  availableMajors: MajorImprovementId[];
  seatOrder: number[];
  playerViews: PublicPlayerView[];
}

export interface PrivateHandView {
  player: number;
  handOccupations: number[];
  handMinors: number[];
  draftOccPack: number[];
  draftMinorPack: number[];
  draftPicked: boolean;
  activePrompt: PendingPrompt | null;
}

export interface ClockSnapshot {
  initialSec: number;
  incrementSec: number;
  remainingMs: number;
  deadlineMs: number | null;
  running: boolean;
}

export type PhaseKind = "waiting" | "draft" | "work" | "awaitingChoice" | "harvestFeeding" | "gameOver";
export type RoomStatus = "waiting" | "playing" | "finished";

export interface LobbySlot {
  slot: number;
  name: string;
  uid: string | null;
  isHost: boolean;
  joinedAtMs: number | null;
}

export interface RuntimeConfig {
  ok: boolean;
  authMode: "dev" | "firebase";
  storageMode: "memory" | "firestore";
  firebaseConfig: Record<string, string> | null;
}

export interface RoomPayload {
  ok: boolean;
  roomId: string;
  status: RoomStatus;
  seed?: number | null;
  version: number;
  hostUid: string;
  isHost: boolean;
  mySlot: number | null;
  lobbySlots: LobbySlot[];
  withCards: boolean;
  useDraft: boolean;
  clockMode: "realtime" | "async";
  asyncTurnHours: number;
  demoMode: boolean;
  timeEnabled: boolean;
  phaseKind: PhaseKind;
  phaseValue: number | PendingPrompt | null;
  seatOrder: number[];
  seatNames: string[];
  uidBySeat?: (string | null)[];
  seat: number;
  clocks: ClockSnapshot[];
  publicView: PublicGameView | null;
  privateHand: PrivateHandView | null;
  shareUrls: string[];
  inviteUrl?: string | null;
  seatTokens?: string[];
  event?: string;
  serverTimeMs: number;
  message?: string;
}

export type PlayingRoomPayload = RoomPayload & {
  publicView: PublicGameView;
  privateHand: PrivateHandView;
};

export type EquipmentRef = { major: { id: MajorImprovementId } } | { card: { id: number } };

export interface CostPayment {
  branchChoices: boolean[];
  returnedMajor: MajorImprovementId | null;
  sacrificed: EquipmentRef[];
  discountRes: Resource | null;
  usePerpetualStudent: boolean;
}

export interface MinorPlay {
  cardId: number;
  payment: CostPayment;
}

export interface MajorPurchase {
  id: MajorImprovementId;
  upgradeFrom: MajorImprovementId | null;
  immediateBake: [MajorImprovementId, number][];
  discountRes: Resource | null;
  discountRes2: Resource[];
}

export type PlacementOption =
  | "none"
  | { plowField: { coord: Coord; extraCoords: Coord[] } }
  | { buildRoomsAndStables: { rooms: Coord[]; stables: Coord[]; clayForReed: number; useClaySupports: boolean } }
  | { build1RoomOrFood: { room: Coord | null; clayForReed: number; useClaySupports: boolean } }
  | { buildFences: { edges: FenceEdge[] } }
  | { animalMarket: { choice: Animal } }
  | "familyGrowth"
  | { familyAndMinor: { minor: MinorPlay | null; majorAsMinor: MajorPurchase | null } }
  | { playOccupation: { cardId: number; payment: CostPayment } }
  | { playMinor: { play: MinorPlay } }
  | { startingPlayer: { minor: MinorPlay | null; majorAsMinor: MajorPurchase | null } }
  | { buyMajor: { purchase: MajorPurchase } }
  | { sowAndBake: { sows: [Coord, CropKind][]; bakes: [MajorImprovementId, number][]; sowCards: number[]; cardBakes: [number, number][]; serfTradeToVeg: boolean } }
  | { plowAndSow: { plow: Coord | null; sows: [Coord, CropKind][]; sowCards: number[]; extraPlows: Coord[] } }
  | { renovateAndMajor: { purchase: MajorPurchase | null; clayForReed: number; skipToStone: boolean } }
  | { renovateAndMinor: { play: MinorPlay; clayForReed: number; skipToStone: boolean } }
  | { renovateAndFences: { fences: FenceEdge[]; clayForReed: number; skipToStone: boolean } };

export type ChoiceOption =
  | "pass"
  | "confirm"
  | { chooseResource: { res: Resource } }
  | { plowCoord: { coord: Coord } }
  | { buildFreeStableCoord: { coord: Coord } }
  | { buildFreeRoomCoord: { coord: Coord } }
  | { buildMiniPasture: { coord: Coord } }
  | { bakeBread: { bakes: [EquipmentRef, number][] } }
  | { leaveWoodOnSpace: { space: ActionSpaceId; amount: number } }
  | { leaveFoodOnSpace: { space: ActionSpaceId } }
  | { fishermanDouble: { extraFood: number } }
  | { jugglerDouble: { extraFood: number } }
  | { bidCornProfiteer: { seller: number } }
  | { leaveWoodForBoar: { space: ActionSpaceId; amount: number } }
  | { buyExtraAnimal: { anim: Animal } }
  | { markSpace: { space: ActionSpaceId } }
  | { buildFencesChoice: { edges: FenceEdge[] } }
  | { sowFieldsChoice: { sows: [Coord, CropKind][]; sowCards: number[] } }
  | { playOccupation: { cardId: number; payment: CostPayment } }
  | { playMinorChoice: { play: MinorPlay } }
  | { buyMajorChoice: { purchase: MajorPurchase } }
  | { sowVegCoord: { coord: Coord } }
  | { sowVirtualCard: { cardId: number } }
  | { takeClayOrPoints: { takePoints: boolean } }
  | { takeFoodOrPoints: { takePoints: boolean } }
  | { buyResourceFrom: { seller: number; res: Resource; amount: number; foodCost: number } }
  | { pieceworkerBuy: { res: Resource } }
  | { wetNurseGrow: { count: number } }
  | { acrobatMove: { space: ActionSpaceId; opt: PlacementOption } }
  | { distributeWood: { eachAmt: number } }
  | { countrymanMove: { space: ActionSpaceId; opt: PlacementOption } }
  | { buyAnimalPair: { anim: Animal } }
  | { placeBonusFood: { space: ActionSpaceId } }
  | { animalTrainerBuy: { anim: Animal } };

export type FoodConversion =
  | "rawGrain"
  | "rawVegetable"
  | "windmillGrain"
  | { cook: { imp: MajorImprovementId; item: CookItem } }
  | { cookCard: { cardId: number; item: CookItem } }
  | "turnerWood"
  | { meatSeller: { item: CookItem } }
  | "quarrymanStone"
  | { butcher: { item: CookItem } }
  | { tinsmithClay: { wellPair: boolean } };

export type CardAbilityArg =
  | { trowelRenovate: { clayForReed: number } }
  | { freeBuildRoom: { coord: Coord } }
  | { dockWorkerTrade: { fromRes: Resource; toRes: Resource } }
  | "grocerBuy"
  | { clayFirer: { bulk: boolean } }
  | { claySellerRes: { res: Resource } }
  | { claySellerAnimal: { anim: Animal } }
  | "activateLasso"
  | "cornProfiteer"
  | { placePeltsFood: { count: number } }
  | { placeBasinWood: { count: number } }
  | "sheepFarmerTrade"
  | { stoneBreakerRenovate: { clayForReed: number } };

export type HarvestCardArg =
  | "none"
  | { feedPellets: { anim: Animal } }
  | { bakerBake: { bakes: [EquipmentRef, number][] } }
  | { handMill: { grainCount: number } }
  | { cornStorehouse: { coords: Coord[] } }
  | { harvestHelper: { target: number; coord: Coord } }
  | { cabinetmaker: { planeExtraWood: boolean } }
  | { sawmill: { planeExtraWood: boolean } };

export type GameAction =
  | { draftPick: { player: number; occupation: number; minor: number } }
  | { placeWorker: { player: number; space: ActionSpaceId; opt: PlacementOption } }
  | { resolveChoice: { player: number; choice: ChoiceOption } }
  | { convertToFood: { player: number; conv: FoodConversion; count: number } }
  | { releaseAnimal: { player: number; anim: Animal; count: number } }
  | { useCardAbility: { player: number; cardId: number; arg: CardAbilityArg } }
  | { useHarvestCard: { player: number; cardId: number; arg: HarvestCardArg } }
  | { useWorkshopHarvest: { player: number; workshop: MajorImprovementId; planeExtraWood: boolean } }
  | { confirmFeeding: { player: number } };

export function mkCostPayment(patch?: Partial<CostPayment>): CostPayment {
  return {
    branchChoices: [],
    returnedMajor: null,
    sacrificed: [],
    discountRes: null,
    usePerpetualStudent: false,
    ...patch,
  };
}

export function mkMajorPurchase(id: MajorImprovementId, patch?: Partial<MajorPurchase>): MajorPurchase {
  return {
    id,
    upgradeFrom: null,
    immediateBake: [],
    discountRes: null,
    discountRes2: [],
    ...patch,
  };
}

export function mkMinorPlay(cardId: number, patch?: Partial<CostPayment>): MinorPlay {
  return { cardId, payment: mkCostPayment(patch) };
}

export function fenceKey(e: FenceEdge): string {
  if ("horiz" in e) return `h-${e.horiz.row}-${e.horiz.col}`;
  return `v-${e.vert.row}-${e.vert.col}`;
}

export function keyToFence(key: string): FenceEdge {
  const [kind, rStr, cStr] = key.split("-");
  const row = Number(rStr);
  const col = Number(cStr);
  return kind === "h" ? { horiz: { row, col } } : { vert: { row, col } };
}

export function spaceKey(id: ActionSpaceId): string {
  if (typeof id === "string") return id;
  return `card:${id.cardSpace.cardId}:${id.cardSpace.owner}`;
}

export function shortSeatLabel(name: string): string {
  const m = name.match(/^プレイヤー(\d+)$/);
  return m ? `P${m[1]}` : name;
}

export const HARVEST_ROUNDS = new Set([4, 7, 9, 11, 13, 14]);

export const RESOURCE_JA: Record<Resource, string> = {
  wood: "木材",
  clay: "レンガ",
  reed: "葦",
  stone: "石材",
  food: "食料",
  grain: "小麦",
  vegetable: "野菜",
};

export const ANIMAL_JA: Record<Animal, string> = {
  sheep: "羊",
  boar: "猪",
  cattle: "牛",
};

export const HOUSE_JA: Record<HouseType, string> = {
  wood: "木",
  clay: "煉",
  stone: "石",
};

export interface MajorMeta {
  id: MajorImprovementId;
  nameJa: string;
  costLabel: string;
  vp: number;
  isFireplace?: boolean;
  isHearth?: boolean;
  isOven?: boolean;
  bakeMax?: number | null;
  bakeFood?: number;
  workshopRes?: Resource;
  workshopFood?: number;
  cookRates?: Partial<Record<CookItem, number>>;
}

export const ALL_MAJORS: MajorImprovementId[] = [
  "fireplace2",
  "fireplace3",
  "cookingHearth4",
  "cookingHearth5",
  "clayOven",
  "stoneOven",
  "joinery",
  "pottery",
  "basketmakersWorkshop",
  "well",
];

export const MAJOR_META: Record<MajorImprovementId, MajorMeta> = {
  fireplace2: {
    id: "fireplace2",
    nameJa: "かまど(2)",
    costLabel: "煉2",
    vp: 1,
    isFireplace: true,
    bakeMax: null,
    bakeFood: 2,
    cookRates: { vegetable: 2, sheep: 2, boar: 2, cattle: 3 },
  },
  fireplace3: {
    id: "fireplace3",
    nameJa: "かまど(3)",
    costLabel: "煉3",
    vp: 1,
    isFireplace: true,
    bakeMax: null,
    bakeFood: 2,
    cookRates: { vegetable: 2, sheep: 2, boar: 2, cattle: 3 },
  },
  cookingHearth4: {
    id: "cookingHearth4",
    nameJa: "調理場(4)",
    costLabel: "煉4 or かまど返却",
    vp: 1,
    isHearth: true,
    bakeMax: null,
    bakeFood: 3,
    cookRates: { vegetable: 3, sheep: 2, boar: 3, cattle: 4 },
  },
  cookingHearth5: {
    id: "cookingHearth5",
    nameJa: "調理場(5)",
    costLabel: "煉5 or かまど返却",
    vp: 1,
    isHearth: true,
    bakeMax: null,
    bakeFood: 3,
    cookRates: { vegetable: 3, sheep: 2, boar: 3, cattle: 4 },
  },
  clayOven: {
    id: "clayOven",
    nameJa: "レンガ暖炉",
    costLabel: "煉3 石1",
    vp: 2,
    isOven: true,
    bakeMax: 1,
    bakeFood: 5,
  },
  stoneOven: {
    id: "stoneOven",
    nameJa: "石の暖炉",
    costLabel: "煉1 石3",
    vp: 3,
    isOven: true,
    bakeMax: 2,
    bakeFood: 4,
  },
  joinery: {
    id: "joinery",
    nameJa: "家具製作所",
    costLabel: "木2 石2",
    vp: 2,
    workshopRes: "wood",
    workshopFood: 2,
  },
  pottery: {
    id: "pottery",
    nameJa: "製陶所",
    costLabel: "煉2 石2",
    vp: 2,
    workshopRes: "clay",
    workshopFood: 2,
  },
  basketmakersWorkshop: {
    id: "basketmakersWorkshop",
    nameJa: "かご製作所",
    costLabel: "葦2 石2",
    vp: 2,
    workshopRes: "reed",
    workshopFood: 3,
  },
  well: {
    id: "well",
    nameJa: "井戸",
    costLabel: "木1 石3",
    vp: 4,
  },
};

export interface SpaceMeta {
  nameJa: string;
  desc: string;
  group: "base" | "fiveP" | "round" | "card";
  accumLabel?: string;
}

export const SPACE_META: Record<StandardSpaceId, SpaceMeta> = {
  buildRoomsOrStables: { nameJa: "増築・厩", desc: "部屋を増築 or 厩を建設", group: "base" },
  startingPlayerAndMinor: { nameJa: "スタP＋小進歩", desc: "スタP獲得＋任意で小進歩1", group: "base" },
  take1Grain: { nameJa: "小麦1", desc: "小麦1を獲得", group: "base" },
  plow1Field: { nameJa: "畑1を耕す", desc: "空地に畑1を配置", group: "base" },
  occupationBasic: { nameJa: "職業", desc: "職業1（初回0・以後飯1）", group: "base" },
  dayLaborer: { nameJa: "日雇い", desc: "食料2を獲得", group: "base" },
  wood3: { nameJa: "木3", desc: "累積中の木材を獲得", group: "base", accumLabel: "木" },
  clay1: { nameJa: "煉1", desc: "累積中のレンガを獲得", group: "base", accumLabel: "煉" },
  reed1: { nameJa: "葦1", desc: "累積中の葦を獲得", group: "base", accumLabel: "葦" },
  fishing: { nameJa: "漁", desc: "累積中の食料を獲得", group: "base", accumLabel: "飯" },
  wood4: { nameJa: "木4 (5人)", desc: "累積中の木材を獲得", group: "fiveP", accumLabel: "木" },
  clay3: { nameJa: "煉3 (5人)", desc: "累積中のレンガを獲得", group: "fiveP", accumLabel: "煉" },
  reedStoneWood: { nameJa: "葦石木 (5人)", desc: "累積葦＋石1＋木1", group: "fiveP", accumLabel: "葦" },
  build1RoomOrTravelingPlayers: { nameJa: "部屋1 or 小劇場", desc: "増築1 or 累積食料", group: "fiveP", accumLabel: "飯" },
  occupationOrFamilyFromR5: { nameJa: "職業 or 家族(R5〜)", desc: "職業(飯1/2) or 家族+1", group: "fiveP" },
  animalMarket5p: { nameJa: "家畜市場 (5人)", desc: "羊1+飯1 / 猪1 / 飯1→牛1", group: "fiveP" },
  roundSheep: { nameJa: "羊市場", desc: "累積中の羊を獲得", group: "round", accumLabel: "羊" },
  roundFences: { nameJa: "柵建設", desc: "木1/本で牧場を作成", group: "round" },
  roundMajorOrMinor: { nameJa: "大/小進歩", desc: "大進歩または小進歩1", group: "round" },
  roundSowAndBake: { nameJa: "種まき＋パン", desc: "種まき／パン焼き", group: "round" },
  roundFamilyGrowth: { nameJa: "家族成長＋小", desc: "空き部屋ありで家族+1＋小進歩", group: "round" },
  roundStone1: { nameJa: "石1 (Stage2)", desc: "累積中の石材を獲得", group: "round", accumLabel: "石" },
  roundRenovation1: { nameJa: "改築＋進歩", desc: "改築＋任意で大/小進歩", group: "round" },
  roundVegetable: { nameJa: "野菜1", desc: "野菜1を獲得", group: "round" },
  roundBoar: { nameJa: "猪市場", desc: "累積中の猪を獲得", group: "round", accumLabel: "猪" },
  roundStone2: { nameJa: "石1 (Stage4)", desc: "累積中の石材を獲得", group: "round", accumLabel: "石" },
  roundCattle: { nameJa: "牛市場", desc: "累積中の牛を獲得", group: "round", accumLabel: "牛" },
  roundPlowAndSow: { nameJa: "耕して種まき", desc: "畑1耕作＋種まき", group: "round" },
  roundFamilyNoRoom: { nameJa: "急ぎ家族成長", desc: "部屋不要で家族+1＋小進歩", group: "round" },
  roundRenovation2: { nameJa: "改築＋柵", desc: "改築＋任意で柵建設", group: "round" },
};

export function getSpaceMeta(id: ActionSpaceId): SpaceMeta {
  if (typeof id === "string") return SPACE_META[id];
  const cid = id.cardSpace.cardId;
  return {
    nameJa: `カード #${cid}`,
    desc: `P${id.cardSpace.owner + 1} 所有スペース`,
    group: "card",
    accumLabel: cid === 164 ? "木" : cid === 230 ? "煉" : undefined,
  };
}

export function formatScoreItem(n: number, fn: (v: number) => number): string {
  const s = fn(n);
  return `${s >= 0 ? "+" : ""}${s}`;
}

export const scoreFields = (n: number) => (n <= 1 ? -1 : n === 2 ? 1 : n === 3 ? 2 : n === 4 ? 3 : 4);
export const scorePastures = (n: number) => (n === 0 ? -1 : n === 1 ? 1 : n === 2 ? 2 : n === 3 ? 3 : 4);
export const scoreGrainOrSheep = (n: number) => (n === 0 ? -1 : n <= 3 ? 1 : n <= 5 ? 2 : n <= 7 ? 3 : 4);
export const scoreVeg = (n: number) => (n === 0 ? -1 : n === 1 ? 1 : n === 2 ? 2 : n === 3 ? 3 : 4);
export const scoreBoar = (n: number) => (n === 0 ? -1 : n <= 2 ? 1 : n <= 4 ? 2 : n <= 6 ? 3 : 4);
export const scoreCattle = (n: number) => (n === 0 ? -1 : n === 1 ? 1 : n <= 3 ? 2 : n <= 5 ? 3 : 4);
export const scoreRoom = (ht: HouseType, rooms: number) =>
  ht === "wood" ? 0 : ht === "clay" ? rooms : rooms * 2;

export function hasCard(p: PublicPlayerView, cid: number): boolean {
  return p.playedOccupations.includes(cid) || p.playedMinors.includes(cid);
}

export function getCardRuntime(p: PublicPlayerView, cid: number): CardRuntimeState | undefined {
  return (p.cardStates ?? []).find((cs) => cs.cardId === cid);
}

export function getCardCounter(p: PublicPlayerView, cid: number, key: string): number {
  const cs = getCardRuntime(p, cid);
  if (!cs) return 0;
  const hit = cs.counters.find(([k]) => k === key);
  return hit ? hit[1] : 0;
}

export function isWellBuilt(pub: PublicGameView): boolean {
  return (
    !pub.availableMajors.includes("well") ||
    pub.playerViews.some((pl) => pl.majors.includes("well") || hasCard(pl, 66))
  );
}

export function ownsOven(p: PublicPlayerView, cardsById: Map<number, CardCatalogEntry>): boolean {
  return (
    p.majors.some((m) => !!MAJOR_META[m].isOven) ||
    p.playedMinors.some((cid) => !!cardsById.get(cid)?.isOven)
  );
}

export const PLOW_CARD_IDS = [61, 62, 63, 68, 115, 119, 195];

export const COUNTER_LABEL_JA: Record<string, string> = {
  boarCount: "猪調理数",
  boarSlots: "置ける木枠",
  woodStored: "積んだ木",
  tannerBoar: "鞣した猪",
  tannerCattle: "鞣した牛",
  peltsAvailable: "毛皮枠",
  peltsFood: "積んだ飯",
  white: "白(羊)",
  black: "黒(猪)",
  brown: "茶(牛)",
  lettuceReady: "レタス可",
  freePastureStable: "無料厩枠",
  acrobatReady: "曲芸移動可",
  countrymanReady: "営農移動可",
  netFishReady: "網漁待機",
  triggerR11: "R11増築",
  skipNextHarvest: "次収穫休",
  skippingThisHarvest: "収穫休中",
  fencedOnce: "初回柵済",
};
