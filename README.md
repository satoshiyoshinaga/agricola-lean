# agricola-lean

[![CI](https://github.com/satoshiyoshinaga/agricola-lean/actions/workflows/ci.yml/badge.svg)](https://github.com/satoshiyoshinaga/agricola-lean/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](./LICENSE)
[![Lean 4](https://img.shields.io/badge/Lean%204-v4.37.1-informational.svg)](https://lean-lang.org/)

A pure functional, formally checked **5-player classic Agricola (2007 edition) rule engine and state machine** written in **Lean 4**, designed with a JSON CLI/RPC boundary for serverless web backends.

> **Disclaimer**: This is an unofficial personal learning and formal verification project. It is not affiliated with, endorsed by, or sponsored by Lookout Games, Z-Man Games, Asmodee, or Hobby Japan. No copyrighted card text, rulebook prose, or artwork is included in this repository.

---

## Features

- **Pure functional state machine (`step : GameState -> Action -> Except GameError GameState`)**
  - Complete 5-player base board (10 common + 6 five-player action spaces), stage-shuffled 14-round deck, and all 10 major improvements (including Fireplace → Cooking Hearth free upgrades, Well scheduled food, oven immediate baking, and harvest workshops).
  - Three-stage harvest phase (`harvestFields` → interactive `harvestFeeding` → `breedLivestock`).
  - Typed `GameError` rejection for out-of-turn moves, occupied spaces, unmet prerequisites, insufficient resources, and invalid targets.
- **Total fence & pasture geometry engine (`Agricola/Pasture.lean`)**
  - 3×5 farm grid modeled with all 38 boundary edges (`FenceEdge`) and completely terminating (non-`partial`) fixed-point BFS to extract enclosed pastures.
  - Rejects unclosed fences, dangling edges, rooms/fields inside pastures, internal dead-end fences, and disconnected pasture groups.
  - Exact livestock allocation across pastures (one species per pasture, stable doubling), pet slot, unfenced stables, and card capacity modifiers (`CapacityModifiers`).
- **Compile-time formal proofs (15 `theorem`s verified by `lake build`)**
  - Scoring bounds & monotonicity (`scoreFields_bounds`, `scoreFields_mono`, `fencedStables_capped`).
  - Pasture capacity positivity & stable doubling (`pastureCapacity_pos`, `pastureCapacity_double_of_add_stable`) plus decidable initial-farm checks (`by decide`).
  - Major improvement count, bonus bounds, and monotonicity (`allMajorImprovements_count`, `bonusPoints_bounds`, `joinery_bonus_mono`).
  - State-machine & card invariants (`cook_requiredFood_le`, `feedPlayer_no_begging_of_enough_food`, `feedPlayer_preserves_family`, `step_gameOver`).
- **Card effect DSL & interrupt framework (`Agricola/Card.lean`, `Agricola/Cards.lean`)**
  - Declarative prerequisites (`CardPrereq`), composite/choice costs (`CardCost`, `CostPayment`), card-local runtime state (`CardRuntimeState`, virtual fields, resource stacks), left-pass cards (`passLeft`), dynamic card action spaces (`.cardSpace`), shared-space occupancy exceptions, drafting with left rotation, and queued `PendingPrompt` interrupts (`awaitingChoice`).
  - Currently includes a 9-card representative verification pool covering every major structural exception pattern; full E/I/K deck coverage is planned in subsequent milestones.
- **Privacy-separated JSON CLI/RPC (`Agricola/Cli.lean`, `Main.lean`)**
  - Exposes `init [seed]`, `rpc`, and `stdio` modes using Lean's built-in `Lean.Data.Json`.
  - Separates public board state (`publicView` — masking hand cards, draft packs, and `awaitingChoice` prompt options) from per-player private payloads (`privateHands`) so web backends can safely sync via Firestore/realtime databases without leaking hidden information.

---

## Requirements

- [elan](https://github.com/leanprover/elan) / Lean 4 (`v4.37.1`, pinned in `lean-toolchain`)
- No external Lean package dependencies (uses only Lean 4 standard library & `Lean.Data.Json`).

---

## Quick Start

```bash
# Build library, CLI binary, and verify all Lean 4 proofs
lake build

# Run the automated test suite (state machine, geometry, cards, JSON RPC, privacy, 14-round run)
lake test

# Generate initial 5-player GameState JSON (optional stage-shuffle seed)
.lake/build/bin/agricola init 42

# Single-shot JSON RPC (reads stdin, prints one JSON response line)
printf '{"cmd":"init","seed":99}\n' | .lake/build/bin/agricola rpc

# Long-running JSONL loop (one request per line, flushed response per line)
printf '{"cmd":"init","seed":7}\n' | .lake/build/bin/agricola stdio
```

### Enable Local Git Hooks (recommended for contributors)

```bash
git config core.hooksPath .githooks
```

---

## Project Layout

```text
agricola-lean/
├── Agricola/
│   ├── Basic.lean            # Core types (Resource, Animal, HouseType, Supply, Livestock, Fin JSON)
│   ├── Farm.lean             # 3x5 farm grid, FenceEdge (38 edges), tile/neighbor helpers
│   ├── Pasture.lean          # Enclosed pasture BFS, fence validation, livestock allocation, proofs
│   ├── Scoring.lean          # Final scoring functions, mkScoreSummary, proofs
│   ├── MajorImprovement.lean # 10 classic major improvements, bake/cook/workshop specs, proofs
│   ├── Board.lean            # 5-player action spaces, accumulation specs, stage deck shuffle
│   ├── Card.lean             # Card DSL types (CardPrereq, CardCost, VirtualFieldSlot, CardSpec)
│   ├── Cards.lean            # Representative card specification registry (9 structural patterns)
│   ├── Game.lean             # State machine (step), hooks, PendingChoice, draft, invariants
│   └── Cli.lean              # JSON RPC handler, GameView, PublicGameView, PrivateHandView
├── Main.lean                 # Production CLI entrypoint (init / rpc / stdio / --help)
├── Tests.lean                # Automated assertion suite executed by `lake test`
├── Agricola.lean             # Library root
├── lakefile.toml             # Lake package & testDriver configuration
├── lean-toolchain            # Pinned Lean 4 version (v4.37.1)
├── .githooks/                # Local pre-commit / pre-push leak & test guards
└── .github/workflows/ci.yml  # GitHub Actions CI (leak check, build, test, CLI smoke tests)
```

---

## Acknowledgments

- Card numbering and rules-edge cross-checking referenced [AgricolaDB](https://db.agricolajp.dev/) (by [AgricolaDevJP](https://github.com/AgricolaDevJP)).
- This repository contains only clean-room Lean 4 logic and structural identifiers; any local card text archives are intentionally excluded via `.gitignore` and Git hooks.

---

## License

MIT License — see [LICENSE](./LICENSE).
