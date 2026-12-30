# Elm Minesweeper Workspace Instructions

> **Note**: `CLAUDE.md`, `GEMINI.md`, and `.github/copilot-instructions.md` are symlinks pointing to this file. Always edit `AGENTS.md` directly.

## Quick Start

**Language**: Elm `0.19.3` (functional programming; see [elm.json](elm.json) and [elm-tooling.json](elm-tooling.json))  
**UI & Bundler**: `elm-ui` `1.1.8`, Parcel `2.16.4`  
**Build tool**: npm  
**Node Version**: `v26` (defined in [.nvmrc](.nvmrc) as the single source of truth — run `nvm use`)

### Initial Setup

1. Install [nvm](https://github.com/nvm-sh/nvm) (macOS/Linux) or [nvm-windows](https://github.com/coreybutler/nvm-windows) (Windows)
2. Run `nvm use` to activate Node `v26` from [.nvmrc](.nvmrc)
3. Run `npm install` (the `postinstall` hook runs `elm-tooling install` automatically)

Or open the repository in a **Dev Container**: [.devcontainer/devcontainer.json](.devcontainer/devcontainer.json) uses `mcr.microsoft.com/devcontainers/javascript-node:26`, runs `npm ci` on creation, forwards port `1234`, and installs the `Elmtooling.elm-ls-vscode` extension.

> **Peer-dependency note**: `@parcel/transformer-elm@2.16.4` declares `peerDependencies.elm: "^0.19.1-5"`, which rejects Elm `0.19.3-0`. To keep plain `npm install` and `npm ci` working without `--legacy-peer-deps` (matching [README.md](README.md), the Dev Container, and CI), [package.json](package.json) defines a scoped `overrides` entry (`"@parcel/transformer-elm": { "elm": "$elm" }`). This override can be removed once Parcel updates its Elm peer range upstream or the project migrates off Parcel. In CI, `NO_ELM_TOOLING_INSTALL=true` is scoped inline to `npm ci --prefer-offline`, followed by an explicit `npx --no-install elm-tooling install`.

### Essential Commands

| Command | Purpose |
|---------|---------|
| `nvm use` | Activate the Node version specified in [.nvmrc](.nvmrc) |
| `npm run start` | Start local Parcel dev server with hot reload on `localhost:1234` |
| `npm run test` | Run `elm-test` suite |
| `npm run format` | Auto-format `./src` and `./tests` with `elm-format` |
| `npm run format-validate` | Validate formatting without modifying files |
| `npm run build` | Build production static bundle to `build/` |

**Elm tooling**: [elm-tooling.json](elm-tooling.json) manages `elm` (`0.19.3`), `elm-format` (`0.8.8`), and `elm-json` (`0.2.13`).

---

## Architecture & Code Organization

The project follows **Elm best practices** from [Structuring Web Apps](https://guide.elm-lang.org/webapps/structure.html) and [The Life of a File](https://youtu.be/XpDsk374LDE).

### Core Modules

1. **[src/Types.elm](src/Types.elm)** — Type-only module
   - Contains all shared types and type aliases (`Msg`, `Flags`, `GameMsg`, `GameHistoryMsg`, `Model`, `GameModel`, `View`, `GameBoardStatus`, `Coordinate`, etc.)
   - **NEVER** includes functions, helpers, or transformations
   - Imports `Theme` and standard/UI packages (`Browser`, `Browser.Navigation`, `Element`, `Grid`, `Time`) — do not add imports from app logic modules

2. **[src/Theme.elm](src/Theme.elm)** — Theme type definition
   - Exposes `Theme(..)` (`Light | Dark`)
   - Extracted specifically to prevent circular dependencies between `Types`, `Styles`, and `Colors`

3. **[src/Colors.elm](src/Colors.elm)** — Centralized color palette
   - Defines theme-aware colors (`background`, `surface`, `textMain`, `textDim`, `cellBorderColor`, `primary`, `danger`, `warning`, `mine1`–`mine8`, etc.)
   - Depends on `Element` and `Theme` only

4. **[src/Styles.elm](src/Styles.elm)** — Reusable UI styles and components
   - Icons, cell rendering helpers, buttons, toggles, and shared layout attributes
   - Imports `Colors` and `Theme`
   - **ZERO dependencies** on `Types.elm` or model code

5. **[src/Routing.elm](src/Routing.elm)** — Routing constants
   - Exposes `githubPagePathPrefix` (`"elm-minesweeper"`) for GitHub Pages subpath routing

6. **[src/Ports.elm](src/Ports.elm)** — Elm-to-JS port interface
   - Exposes `storeFinishedGameHistory`, `storeRunningGame`, `clearRunningGame`, and `storeTheme`

7. **[src/Main.elm](src/Main.elm)** — Application coordinator
   - Entry point (`main : Program Flags Model Msg`)
   - URL routing via `Url.Parser` using `Routing.githubPagePathPrefix`
   - Delegates views and updates to `Game.Selection`, `Game.Game`, `Game.History`, `Help`, and `ErrorPage404`
   - Manages the `Maybe GameModel` lifecycle (`game` and `savedGame`), screen size classification (`Element.classifyDevice`), and light/dark theme toggling

### Feature & View Modules

- **[src/Game/Selection.elm](src/Game/Selection.elm)** — Difficulty & resume selection view
  - Exposes: `view`
  - Lets the player choose a difficulty/board size (`CreateNewGame`) or resume an in-progress game (`ResumeSavedGame`) via `Game.resumableGame`

- **[src/Game/Game.elm](src/Game/Game.elm)** — Core minesweeper game logic
  - Exposes: `createPlayGameGrid`, `decodeStoredFinishedGameHistory`, `decodeStoredRunningGame`, `generatePlayGameGrid`, `initModel`, `resumableGame`, `resumeGame`, `sanitizePlaygroundDefinition`, `subscriptions`, `toKeyEventMsg`, `update`, `view`
  - Uses `GameMsg` for internal messages
  - `update` accepts an extensible record (`{ a | game : Maybe GameModel, playedGameHistory : List FinishedGameHistoryEntry, currentView : View, runningGameSalt : String }`) rather than the full `Model`
  - Drives the `GameBoardStatus` state machine (`WaitOnStart`, `RunningGame`, `FinishedGame`)

- **[src/Game/Confetti.elm](src/Game/Confetti.elm)** — Decorative confetti shown once after a win
  - Exposes: `Particle`, `overlay`, `particles`
  - Decides where and when particles fall; the motion lives in [src/main.css](src/main.css)

- **[src/Game/History.elm](src/Game/History.elm)** — Game history tracker
  - Exposes: `GameHistoryQuery`, `formatDate`, `formatDuration`, `nextOrderDirection`, `queryParser`, `sortAndFilterListByQueryParameter`, `update`, `view`
  - `update` accepts an extensible record (`{ a | playedGameHistory : List FinishedGameHistoryEntry, currentView : View }`) rather than the full `Model`
  - Filterable (All/Won/Lost) and sortable history of finished games
  - Uses `GameHistoryMsg` for internal messages

- **[src/Game/Internal.elm](src/Game/Internal.elm)** — Shared game logic, codecs, and helpers
  - Shared grid generation helper (`generateListOfPossibleIndices`), reveal/chording helpers, time formatting, JSON encoders/decoders, and running-game checksum/obfuscation logic
  - Reused by `Game.Game`, `Game.History`, `Game.Selection`, and tests while avoiding circular imports

- **[src/Help.elm](src/Help.elm)** — "How to Play Minesweeper" view
  - Exposes: `view`
  - Renders cell illustrations using the same `Styles` functions as the live board

- **[src/ErrorPage404.elm](src/ErrorPage404.elm)** — 404 error view
  - Exposes: `view`

### Browser Bootstrap & Assets

- **[src/index.js](src/index.js)** — JS bootstrap, `Elm.Main.init` flags (`history`, `height`, `width`, `initPath`, `theme`, `runningGame`, `runningGameSalt`), `localStorage` bridge, and port subscriptions
- **[src/main.css](src/main.css)** — Base page styles, the game animations (including their `prefers-reduced-motion` rule), and the `[data-elm-hot="true"]` HMR wrapper height fix
- **[src/serviceWorker.js](src/serviceWorker.js)** — Optional service worker registration helper (currently unregistered by default via `serviceWorker.unregister()`)
- `public/` — Static HTML, manifest, icons, and background assets bundled by Parcel

---

## Code Style & Conventions

### Naming
- **Type names**: PascalCase (`GameMsg`, `PlayGameGrid`, `Coordinate`)
- **Function names**: camelCase (`initModel`, `decodeStoredFinishedGameHistory`)
- **Module names**: PascalCase, matching filename exactly

### Message Routing
- `Main.Msg` dispatches to feature modules via wrapper constructors:
  - `GameView GameMsg` → handled in `Main.elm` (lifecycle actions) or routed to `Game.Game.update`
  - `GameHistory GameHistoryMsg` → routed to `Game.History.update`

### Module Documentation
- Use Elm module docstrings (`{-| ... -}`) to explain purpose where helpful

### File Headers
- New source and test files should include the AGPL-3.0-or-later license header for compliance (existing exceptions: `src/Theme.elm` and the CRA-derived `src/serviceWorker.js`).

---

## Key Dependencies

### Direct Elm Dependencies ([elm.json](elm.json))
- **elm/browser** (`1.0.2`) — Elm browser runtime & navigation
- **elm/core** (`1.0.5`) — Standard library
- **elm/html** (`1.0.1`) — HTML attributes/interop
- **elm/json** (`1.1.4`) — JSON encoding/decoding
- **elm/random** (`1.0.0`) — Mine placement generator
- **elm/time** (`1.0.0`) — Game clock & timestamps
- **elm/url** (`1.0.0`) — URL parsing & routing
- **LesleyLai/elm-grid** (`1.0.1`) — 2D grid structure for the board
- **mdgriffith/elm-ui** (`1.1.8`) — Declarative UI & layout

### Indirect Elm Dependencies ([elm.json](elm.json))
- **elm/svg** (`1.0.1`)
- **elm/virtual-dom** (`1.0.6`)

### Test Elm Dependencies ([elm.json](elm.json))
- **elm-explorations/test** (`2.2.1`) — Unit and fuzz testing (indirect: **elm/bytes** `1.0.8`)

### Dev Dependencies ([package.json](package.json) & [elm-tooling.json](elm-tooling.json))
- **parcel** (`^2.16.4`) — Bundler with hot reloading (with `@parcel/config-webextension`, `@parcel/packager-raw-url`, `@parcel/transformer-elm`, `@parcel/transformer-webmanifest`)
- **elm** (`^0.19.3-0`) — Elm compiler npm wrapper
- **elm-test** (`^0.19.3-0`) — Elm test runner
- **elm-tooling** (`^1.21.0`) — Manages Elm CLI binaries
- **elm-hot** (`^1.1.6`) & **node-elm-compiler** (`^5.0.6`) — HMR and compiler integration
- **svgo** (`^4.1.0`) — SVG optimization (used by Parcel)
- **elm-format** (`0.8.8`) & **elm-json** (`0.2.13`) — Managed via [elm-tooling.json](elm-tooling.json)

---

## Common Development Tasks

### Add a New Feature
1. **Define types** in [src/Types.elm](src/Types.elm) (or `src/Theme.elm` / module-local types when appropriate to avoid cycles)
2. **Create message** (add to `Msg` or a feature-specific `*Msg` type)
3. **Implement update logic** in the appropriate module (`Main`, `Game.Game`, or `Game.History`)
4. **Add view** using reusable styling from [src/Styles.elm](src/Styles.elm) and colors from [src/Colors.elm](src/Colors.elm)
5. **Add/update tests** in `tests/` and run `npm run test`
6. **Format** with `npm run format` before opening a PR

### Refactor Code
- Changes to [src/Types.elm](src/Types.elm) can cascade across modules — plan carefully and let the compiler guide updates
- Keep `src/Styles.elm` free of `Types.elm` imports and `src/Theme.elm` dependency-free
- Run `npm run format-validate`, `npm run test`, and `npm run build`

### Debug Game Logic
- State flows: `Main.elm` → `Game.Game.update` → `GameModel`
- Check [src/Game/Game.elm](src/Game/Game.elm) for the `gameBoardStatus` state machine
- Check [src/Game/Internal.elm](src/Game/Internal.elm) for persistence encoding, checksum, and grid helpers
- Use `Debug.log` sparingly (compiles to `console.log` in JS; disallowed in `--optimize` production builds)

### Tests
- Place test suites in `tests/` (naming convention: `<Area>Tests.elm`)
- Existing test suites:
  - [tests/GameTests.elm](tests/GameTests.elm) — Grid generation, finished-game history codecs, game logic, chording, win/loss predicates, helpers, state machine, and keyboard shortcuts
  - [tests/HistoryTests.elm](tests/HistoryTests.elm) — `queryParser`, sorting/filtering, formatting, direction helpers, and `Game.History.update`
  - [tests/ResumeSelectionTests.elm](tests/ResumeSelectionTests.elm) — Regression tests for the selection screen "Resume game" tile (`Game.resumableGame`)
  - [tests/RoutingAndStylesTests.elm](tests/RoutingAndStylesTests.elm) — Route parsing (`Main.viewRouteParser`), GitHub prefix detection, and `Styles.cellPixelSize`
  - [tests/RunningGamePersistenceTests.elm](tests/RunningGamePersistenceTests.elm) — Running-game snapshot codec, checksum, and obfuscation tests
- **`Browser.Navigation.Key` testing pattern**: Because `Model` holds an opaque `key : Browser.Navigation.Key`, `Game.Game.update` and `Game.History.update` accept extensible records so `elm-test` can unit-test them directly without constructing a `Navigation.Key`.
- Run: `npm run test`

---

## Git & PR Workflow

Check current workspace context with `git status`, `git log -n 10 --oneline`, and open PRs rather than assuming a fixed branch.

### Before Committing
```bash
npm run format          # Auto-format Elm code
npm run format-validate # Verify formatting
npm run test            # Run all tests
npm run build           # Verify production build
```

### CI, Dependency Updates & Deployment
- **PR & branch CI**: [.github/workflows/defaultbranches.yml](.github/workflows/defaultbranches.yml) runs on pushes to `feature/*`, `hotfix/*`, and `release/*`, and on pull requests targeting any branch (including stacked PRs).
- **Deploy workflow**: [.github/workflows/main.yml](.github/workflows/main.yml) builds and deploys pushes to `main` to https://swissbite.github.io/elm-minesweeper/.
- **Shared composite action**: [.github/actions/setup-lint-test-build/action.yml](.github/actions/setup-lint-test-build/action.yml) sets up Node from [.nvmrc](.nvmrc), caches `~/.elm`, runs `NO_ELM_TOOLING_INSTALL=true npm ci --prefer-offline` followed by `npx --no-install elm-tooling install`, then executes `format-validate`, `test`, and `build`.
- **Dependabot**: [.github/dependabot.yml](.github/dependabot.yml) schedules daily updates for `npm` and `elm`, and weekly updates for `github-actions` (covering both `/` and `/.github/actions/setup-lint-test-build`).
- `githubPagePathPrefix = "elm-minesweeper"` in [src/Routing.elm](src/Routing.elm) handles GitHub Pages subpath routing (paired with `targets.frontend.publicUrl` in [package.json](package.json)).

---

## Troubleshooting

| Issue | Solution |
|-------|----------|
| `npm install` peer-dependency error | Verify the scoped `overrides` entry (`"@parcel/transformer-elm": { "elm": "$elm" }`) in [package.json](package.json) is intact (see note above) |
| Hot reload not working | Restart `npm run start` |
| Elm compiler errors | Check [elm.json](elm.json) and ensure binaries are installed via `npx elm-tooling install` |
| Test file not found | Run `npm run test` — it auto-compiles |
| Formatting conflicts | Run `npm run format` to auto-fix |
| Node version mismatch | Run `nvm use` in the repo root to match [.nvmrc](.nvmrc) |

---

## Document References

- **Elm Guide**: https://guide.elm-lang.org/
- **elm-ui Docs**: https://github.com/mdgriffith/elm-ui
- **Project README**: [README.md](README.md) — Goals, feature checklist, and setup
- **Technical Specification**: [SPEC.md](SPEC.md) — Game mechanics, UI/UX requirements, and `localStorage` persistence schema
- **Changelog**: [CHANGELOG.md](CHANGELOG.md) — Release history and unreleased changes
- **License**: [LICENSE](LICENSE) — AGPL-3.0-or-later

---

## Notes for AI Agents

- **Elm is pure-functional**: No side effects in functions. Use `Cmd` and [src/Ports.elm](src/Ports.elm) for effects.
- **Immutability**: All values are immutable. Use record updates for state changes: `{ model | gameRunningTimes = newTimes }`.
- **Type safety**: Elm catches most bugs at compile time. Trust the compiler.
- **Module exports**: Check the module docstring and top-level `exposing` clause before assuming a symbol is public.
- **Keep AGENTS.md in sync**: Do not hardcode transient branch names or active PR numbers.

### AI Code Review Gotchas
- **Elm-UI `rgb255`**: The function `rgb255` takes exactly 3 arguments (`Int -> Int -> Int -> Color`). Do not hallucinate that `rgb255 255 255 255` has four arguments. The first `255` is part of the function name `rgb255`.
