# Persona - Fictional Character Generator

A private, offline-first tool for writers and actors to build fictional characters with psychological depth.

## Features

- **Character Management** - Create, edit, reorder, and delete characters with detailed profiles
- **Psychological Profile & Arc** - Score Self Esteem (SE) and Social Reputation (SR) from **0 to 5** across three acts; the Psychological Arc / Index is `SE − SR` on a **−5 to +5** scale
- **Visual Arc Charts** - See character psychological journeys as smooth parabolic curves
- **Relationship Networks** - Add typed, described links between characters (saved in both directions) and visualize them in an interactive graph
- **Timeline Events & Notes** - Track character milestones and notes with stable per-item IDs
- **Character Bible Export** - Generate printable Character Bible PDFs, JSON, and CSV
- **Multi-Project Support** - Manage multiple projects in one app; project settings persist per project
- **Dark/Light Themes** - Catppuccin-inspired color palette
- **Import/Export & Versioned Backups** - Canonical `schemaVersion: 1` JSON backups plus CSV import/export
- **Built-in Hamlet Sample** - One-click sample project or importable `demo-hamlet.json`
- **Mobile Responsive** - Works on phones and tablets

## How to Use

1. Open `index.html` in any modern web browser (no server, build step, or internet connection needed).
2. Register an account (this is a local profile stored in your browser's `localStorage`, not a remote account or encryption).
3. Start creating characters — or click **Load Hamlet Sample** on the empty state to explore a ready-made cast in a new project.

No installation is required to run the app. Project data lives under `rolecall-project-<id>` keys in `localStorage` for the current browser profile.

## Backups, Import, and Export

### Canonical JSON backup (`schemaVersion: 1`)

Both **Export → Export Backup (JSON)** and **Manage Projects → Export** download the same lossless backup format as `<project-slug>-backup.json`:

```json
{
  "schemaVersion": 1,
  "app": "persona",
  "exportedAt": "2026-12-30T12:00:00.000Z",
  "project": {
    "name": "My Play",
    "author": "Writer Name",
    "characters": [ /* canonical character objects */ ]
  }
}
```

Each canonical character object has exactly these fields:

| Field | Type | Notes |
| --- | --- | --- |
| `id` | string | Character identifier |
| `name` | string | Display name (used for duplicate detection on import) |
| `backstory` | string | Free text |
| `selfEsteem` | number[3] | SE per act, clamped to `0..5` |
| `socialReputation` | number[3] | SR per act, clamped to `0..5` |
| `arcPoints` | number[3] | Always `selfEsteem[i] - socialReputation[i]` (`-5..+5`); input `arcPoints` are recomputed when SE/SR are present |
| `relationships` | `{targetId, type, desc}[]` | `desc` is the relationship description note |
| `timeline` | `{id, title, date, desc}[]` | Per-character unique `id` |
| `notes` | `{id, content, createdAt}[]` | Legacy string notes are converted to objects with unique IDs |
| `order` | number | Sidebar ordering |
| `createdAt`, `updatedAt` | number | Millisecond timestamps |

### How import works (merge, never overwrite)

Import (`Import` in the More menu) merges into the **current project** and accepts:

- Canonical backups (`{schemaVersion: 1, project: {characters: [...]}}`). Backups with a `schemaVersion` newer than this app supports are rejected with a clear error.
- Legacy backups (`{version: '1.0', project: {characters: [...]}}`), `{characters: [...]}`, and bare character arrays (`[...]`, including older `demo-hamlet.json` exports with `se1`/`sr1` fields).
- Character Bible **JSON** exports (`{project: {...}, characters: [...]}`), resolving `relationships` of the form `{character: "Name", type: "..."}` by character name.
- Persona CSV exports (`.csv`), including legacy 6-column CSVs (`name,backstory,psychIndex,arcPoints,relationships,notes`).

Import rules:

- **Existing data is never overwritten.** Characters whose names already exist in the project (or earlier in the same file) are skipped and reported (`X existing skipped`).
- **Fresh IDs, remapped links.** Imported characters receive fresh IDs so an import can never collide with existing IDs. Internal links between imported characters and links to skipped-but-existing characters are remapped to the surviving IDs; links to missing characters, self-links, and duplicate links are dropped.
- **Errors are explicit and non-destructive.** Malformed JSON, unsupported JSON shapes, empty character lists, unreadable files, and Character Bible CSV files show an error toast (`Import failed: ...`) and leave your characters unchanged.
- **Same-file re-import works.** The file input is cleared after every attempt, so selecting the same file again immediately triggers an import.

### Scales, CSV limits, and Character Bible exports

- **SE and SR are `0–5`; Psychological Arc/Index is `SE − SR` (`−5` to `+5`).** Legacy exports that only carried `arcPoints` (or a `psychIndex` column) have SE/SR derived from `arcPoints` to preserve the arc difference, and `0` is always preserved (never replaced with a default like `50`).
- **CSV (`<project-slug>-characters.csv`)** uses these headers:
  ```
  name,backstory,se1,se2,se3,sr1,sr2,sr3,psychIndex,arcPoints,relationships,notes
  ```
  Here `psychIndex` is the numeric sum of `arcPoints` (a spreadsheet summary column; SE/SR columns are authoritative on import). `arcPoints` is `SE-SR` separated by `;` (e.g. `0;-2;3`). `relationships` is `TargetName:Type; Other:Type` (descriptions are not carried in CSV). Text fields starting with `=`, `+`, `-`, or `@` are prefixed with `'` to guard against spreadsheet formula injection and unescaped on import. CSV is **lossy**: relationship descriptions, timeline events, and timestamps are not part of the CSV round-trip. Use JSON backup for lossless saves.
- **Character Bible exports** are for sharing, printing, and reference, not full backups:
  - `<project-slug>-character-bible.json` — can be imported (links matched by name), but omits original IDs.
  - `<project-slug>-character-bible.csv` — **rejected on import** with a clear message because it has a report layout, not a restorable table.
  - `demo-hamlet.json` in this repository is a canonical `schemaVersion: 1` backup of *Hamlet (Sample)* and can be imported directly. Its characters are also embedded in `index.html` for the offline **Load Hamlet Sample** button.

## `persona.el` (Emacs package) — EXPERIMENTAL

`persona.el` is included in this repository as an **experimental early prototype** and is **not recommended for regular use**. It is not compatible with the web app's `localStorage` data or JSON backup format and has known blocking issues:

- Pressing `q` runs `persona-quit`, which is not defined (should call `quit-window` or similar).
- `persona-selected-character-id` is never set by the list UI, so `e` (edit) and `d` (delete) silently do nothing.
- SQL statements are built with `format` string interpolation without escaping single quotes, so apostrophes in names or notes break queries and risk corrupting SQL.
- Rows are never inserted into the `project` table, so project metadata is lost on reload.
- Requires Emacs 29+ compiled with SQLite support, and writes `persona.db` into `default-directory`.

Use the web app (`index.html`) for reliable data storage and backups. `persona.db` and SQLite files are gitignored.

## Repository Layout

- `index.html` — Self-contained web application (HTML, CSS, and a single classic `<script>`; works over `file://`). Canonical JSON data for the sample lives in `<script type="application/json" id="hamletSampleData">`.
- `demo-hamlet.json` — Canonical `schemaVersion: 1` Hamlet backup, kept identical to the embedded sample data by unit tests.
- `persona.el` — Experimental Emacs package (see status above).
- `ProjectScope.html` — Early static UI prototype from when the project was named *RoleCall* (reference only).
- `tests/` — Unit tests (`tests/unit/`) and Playwright end-to-end tests (`tests/e2e/`).
- `package.json`, `package-lock.json`, `playwright.config.js` — Dev-only test tooling (`@playwright/test` is the sole dev dependency; `npm ci` installs exactly the locked version).
- `.github/workflows/tests.yml` — CI running unit tests and Playwright on every PR and push to `master`.

## Development & Tests

The web app itself has **zero runtime dependencies**. Node/npm and `@playwright/test` are dev-only tooling for tests.

```bash
# Install dev dependencies (uses committed package-lock.json)
npm ci

# Run unit tests (Node's built-in node:test + vm executing index.html's script)
npm test
# (equivalent: npm run test:unit)

# Install Playwright's Chromium once (downloads browser + system libs)
npx playwright install --with-deps chromium

# Run Playwright E2E tests (loads index.html via file://)
npm run test:e2e
```

To use an already-installed system Chromium instead of Playwright's download, set:

```bash
PLAYWRIGHT_CHROMIUM_EXECUTABLE_PATH=/usr/bin/chromium npm run test:e2e
```

Unit tests extract the inline `<script>` block from `index.html` and run it in a Node `vm` context, so `index.html` remains a single self-contained file that works offline on `file://`. E2E tests exercise real browser flows over `file://` and fail on any uncaught page error.

## Privacy

All data is stored locally in your browser using `localStorage`. Nothing is sent to any server. Your character data never leaves your device unless you export it. Because `localStorage` is tied to one browser and device (and clearing site data erases it), export JSON backups regularly. The login screen is a local convenience profile, not cryptographic protection against someone with access to your browser profile.

## License

This project is licensed under the MIT License - see the [LICENSE](LICENSE) file for details.

## Credits

Made with ❤️ in Sri Lanka by [Theena Kumaragurunathan](https://theena.net/) using [OpenCode](https://opencode.ai).

---

**Note:** This is an offline-first application. For best experience, keep your data backed up by using **Export Backup (JSON)** regularly.
