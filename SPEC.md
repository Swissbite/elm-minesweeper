# Project Specification: Elm Minesweeper

## 1. Goal and Core Philosophy
The goal of this project is to provide a fully functional, visually polished Minesweeper web application that replicates the feel of classic implementations (Gnome Mines) while incorporating modern touch-friendly elements (inspired by "Minesweeper - The Clean One").

### Key Mandate: Zero Server Logic
**The application must run entirely in the browser.**
- **No Backend:** All logic, state management, and persistence must happen on the client side.
- **Static Hosting:** The build output consists of static assets (HTML, JS, CSS, images) suitable for hosting on GitHub Pages or any static file server.
- **Persistence:** User history and settings are stored locally in the browser's `localStorage` (with graceful degradation if unavailable).

## 2. Technical Stack
- **Language:** Elm 0.19.3
- **UI & Layout:** `elm-ui` (Typed UI composition, replacing manual CSS)
- **Data Structures:** `elm-grid` for 2D board representation.
- **Build System:** Parcel 2.x
- **Testing:** `elm-test` (Unit and Fuzz testing)

## 3. Game Mechanics

### 3.1. Grid Generation
- **Safe First Click:** The first cell clicked is guaranteed to be an `EmptyCell` (no mines in the immediate 3x3 area). The grid is generated *after* the first click.
- **Difficulty Levels:**
  - **Small:** 8x8, 10 mines
  - **Medium:** 16x16, 40 mines
  - **Advanced:** 30x16, 99 mines
  - **XXL:** 30x30, 200 mines

### 3.2. Interactions
- **Reveal:** Left-click/Tap to open a cell.
- **Flag:** Right-click or toggle "Flag Mode" to mark suspected mines.
- **Chording:** Clicking an already opened number cell, when the required number of flags are placed around it, will automatically open all remaining adjacent cells.
- **Recursive Opening:** Opening an `EmptyCell` automatically reveals all adjacent non-mine cells recursively.

### 3.3. Win/Loss Conditions
- **Win:** All non-mine cells are opened.
- **Loss:** Any mine cell is opened.
- **End State:** The full board is revealed, highlighting the cause of loss (exploded mine) or celebrating the win.

## 4. UI/UX Requirements
- **Responsive Design:** Adapts between Mobile (Phone/Tablet) and Desktop layouts using `Element.classifyDevice`.
- **Accessibility & Touch:** Minimum touch targets enforced to 44px for touch interfaces.
- **Theming:** Dynamic dark/light theme switch support.
- **Game History:** A dedicated view to browse past games, filterable by result (Won/Lost) and sortable by duration, date, or difficulty.
- **Visual Feedback:** Interactive feedback for cell hovering, clicking, and state changes (Reveal vs. Flag mode).
- **Animations:** Confetti once on a win, a short board shake on a loss, a fading overlay with a turning hourglass while paused. The overlay never reveals the board. Animations must not block input, must not replay when returning to a finished game or when the layout changes, and are disabled for `prefers-reduced-motion: reduce`.
- **Resume:** An interrupted running game survives reloads and navigation. It is offered as a resume tile at the top of the selection view; until resumed the game counts as paused.

## 5. Persistence Schema
Data is persisted as JSON strings in `localStorage` under two keys: `finishedGameHistory` (completed games) and `runningGame` (the in-progress game, saved on every clock tick).

### Finished Game History (`finishedGameHistory`)
- **Version 1 (Current):** Includes `grid`, `result` ("won"/"lost"), `duration` (ms), and `posix` (timestamp).
- **Migration:** The application includes decoders to transparently upgrade Version 0 (legacy) data to the current schema.

### Running Game (`runningGame`)
- **Version 1 (Current):** Envelope `{ "version": 1, "checksum": <int>, "game": { "grid": [...], "runningTimes": [{"start": <ms>, "end": <ms>}, ...], "lastClockTick": <ms>, "interactionMode": "reveal"|"flag" } }`.
- **Integrity:** `checksum` is a salted djb2 (32-bit) hash over the compact JSON encoding of `game`, covering the board and the elapsed time segments. The salt combines a static application salt with a random per-browser salt (`runningGameSalt` key, generated on first start), so a valid checksum cannot be derived from the source code alone and saves are not portable between browsers. This protects against casual manual editing of `localStorage`, not against determined tampering — without a server, cryptographic integrity is out of reach by design. On load the game is decoded, canonically re-encoded and re-hashed; any mismatch, unknown version, or decode failure discards the save and removes the key.
- **Obfuscation:** The envelope is not stored as plain JSON — otherwise pausing a game and reading the mine positions out of the dev tools would be a trivial cheat. Before storage every character is xor'd with a keystream (MINSTD LCG seeded from the combined salts) and written as two hex digits; on load the blob is deobfuscated before decoding. Like the checksum this is deliberately obfuscation, not cryptography: salt and algorithm live on the client. Plain JSON saves written before this scheme (detected by a leading `{`) are still accepted for migration.
- **Lifecycle:** Written on game start, every clock tick, cell interactions, and pause transitions; removed when the game finishes, is given up, or a new game is created. A restored game always starts paused; the player resumes it from the selection view. With multiple open tabs the last writer wins.

## 6. File Map

### Core Application
- `src/Main.elm`: Application entry, routing, and top-level update loop.
- `src/index.js`: JS bootstrap, `localStorage` bridge, and port subscriptions.
- `src/Types.elm`: Global type definitions (Model, Msg, GameState).
- `src/Theme.elm`: Theming types and definitions (dark/light mode).
- `src/Styles.elm`: UI component definitions and reusable styling attributes.
- `src/Colors.elm`: Standardized color palette.

### Game Logic
- `src/Game/Selection.elm`: Game selection view — lets the player choose a difficulty/board size.
- `src/Game/Game.elm`: Active game view and update logic (waiting, running, and finished states).
- `src/Game/Internal.elm`: Grid generation, JSON encoding/decoding, and time formatting.
- `src/Game/History.elm`: History view and filtering/sorting logic.

### Infrastructure
- `src/Ports.elm`: Elm-to-JS communication for persistence.
- `public/`: Static assets (index.html, manifest, icons, background images).
- `tests/GameTests.elm`: Test suite for grid logic and decoders.
- `tests/RunningGamePersistenceTests.elm`: Test suite for the running game snapshot codec and checksum.
