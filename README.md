# GNUCobol Samples

Sample and utility programs for **[GnuCOBOL](https://gnucobol.sourceforge.io/)** (formerly OpenCOBOL), a free COBOL compiler that translates COBOL to C and builds native executables.

This repository is a hands-on collection for learning and experimenting with GnuCOBOL on Windows (MinGW builds), covering:

- Screen / TUI programming  
- User-defined functions  
- Interactive compile front-ends and source listings  
- Indexed-file CRUD (create, read, update, delete)  

Several classic samples originate from **Gary L. Cutler**’s GnuCOBOL sample programs (GPL). Newer pieces (for example the people master CRUD app and Windows launch helpers) are maintained with this repo.

---

## Prerequisites

### Compiler

You need a working **GnuCOBOL** install (`cobc` + runtime libraries such as `libcob`).

On Windows, a common approach is Arnold Trembley’s prebuilt MinGW packages:

- <https://www.arnoldtrembley.com/GnuCOBOL.htm>

After install, put the compiler `bin` directory on your `PATH`, or run the package’s environment script (for example `set_env.cmd`) in each new command window.

### Runtime DLLs (Windows)

Executables need the runtime DLLs (especially `libcob-4.dll`). If you see:

> The code execution cannot proceed because libcob-4.dll was not found

then the GnuCOBOL `bin` folder is not on `PATH` for that console session. Use `set_env.cmd`, open a **new** terminal after updating PATH, or use the launchers below.

This repo’s `bin/` folder holds a set of MinGW runtime DLLs that can be useful when redistributing programs; Windows still resolves DLLs from the executable directory and `PATH`, not automatically from a `bin` subfolder unless you add it to `PATH`.

### Console / terminal

Screen programs (`Colors`, `GCic`, `PEOPLE`) need a real console (Command Prompt, Windows Terminal, etc.), not a double-clicked GUI context without a console.

---

## Quick start (Windows)

```bat
REM 1. Load GnuCOBOL (adjust path to your install)
C:\Users\user\GnuCOBOL\set_env.cmd

REM 2. Go to this repo
cd path\to\GNUCobol-Samples

REM 3. Build samples
cobc -x -o Colors.exe Colors.cbl
cobc -m -o DAY-FROM-DATE.dll DAY-FROM-DATE.cbl
cobc -x -o GCic.exe GCic.cbl CHECKSRC.cbl LISTING.cbl
cobc -x -free -o PEOPLE.exe PEOPLE.cbl

REM 4. Run
Colors.exe
GCic.exe Colors.cbl
run-people.cmd
```

Convenience launchers:

| Script | Purpose |
|--------|---------|
| `run-gcic.cmd` | Puts GnuCOBOL on `PATH` and runs `GCic.exe` |
| `run-people.cmd` | Puts GnuCOBOL on `PATH`, builds `PEOPLE.exe` if needed, then runs it |

---

## Sample programs

### `Colors.cbl` — screen colours and attributes

**What it is:** A demonstration screen that paints a large matrix of colour and attribute combinations.

**What it demonstrates:**

- `SCREEN SECTION` layout  
- `BACKGROUND-COLOR` / `FOREGROUND-COLOR`  
- Attributes such as `HIGHLIGHT`, `LOWLIGHT`, `REVERSE-VIDEO`, `BLINK`  
- Simple `DISPLAY` of a full screen then exit  

**How to build / run:**

```bat
cobc -x -o Colors.exe Colors.cbl
Colors.exe
```

**Good for:** Checking that extended screen I/O (PDCurses on MinGW Windows builds) works and learning how colour values map on your terminal.

---

### `DAY-FROM-DATE.cbl` — user-defined function

**What it is:** A **FUNCTION-ID** module that returns the day of week for a calendar date.

**What it demonstrates:**

- User-defined functions (`FUNCTION-ID` / `END FUNCTION`)  
- Linkage with `PIC X ANY LENGTH` and `C$PARAMSIZE`  
- Intrinsic date functions (`TEST-DATE-YYYYMMDD`, `TEST-DAY-YYYYDDD`, `INTEGER-OF-DAY`, `DATE-OF-INTEGER`, `NUMVAL`)  
- Gregorian (`yyyymmdd`, 8 digits) and Julian (`yyyyddd`, 7 digits) inputs  
- Result: `0` = invalid, `1`–`7` = Sunday–Saturday  

**How to build:**

```bat
cobc -m -o DAY-FROM-DATE.dll DAY-FROM-DATE.cbl
```

**How to use:** Call it from another program that declares the function in `REPOSITORY`, for example:

```cobol
REPOSITORY.
    FUNCTION DAY-FROM-DATE
    FUNCTION ALL INTRINSIC.
...
MOVE DAY-FROM-DATE(WS-DATE) TO WS-DAY-NUM
```

Compile the caller together with the function source, or ensure the module is on `COB_LIBRARY_PATH`.

**Good for:** Learning modular COBOL, functions vs programs, and date handling without reinventing calendar math from scratch.

---

### `GCic.cbl` (+ `CHECKSRC`, `LISTING`) — interactive compiler front-end

**What it is:** **GCic** (GnuCOBOL Interactive Compiler) is a full-screen TUI around `cobc`. You pick compile options with function keys, optionally run the program, and can generate source + cross-reference listings.

Originally written by **Gary L. Cutler** (later updates by others in the broader sample lineage).

**What it demonstrates:**

- Large `SCREEN SECTION` applications  
- CDF conditional compilation (`>>DEFINE`, `>>IF` …) via `const-set-1.cpy`  
- Calling the OS / compiler with `SYSTEM`  
- Multi-program compilation units (`GCic`, `CHECKSRC`, `LISTING`)  
- File status handling and `DECLARATIVES`  
- Optional auto-open of listing output (`.gclst`)  

**Related modules:**

| File | Role |
|------|------|
| `const-set-1.cpy` | Platform and default switch defines (`OS`, `LINEDRAW`, F-key defaults, lines-per-page) |
| `CHECKSRC.cbl` | Classifies source lines (e.g. `IDENTIFICATION DIVISION`, `LINKAGE SECTION`) when deciding “main vs library” |
| `LISTING.cbl` | Builds source listing + cross-reference into a `.gclst` file (needs `cobc -save-temps` expanded `.i` source) |
| `FileStat-Msgs.cpy` | Maps two-digit `FILE STATUS` codes to messages |
| `screenio.cpy` | Standard screen colour / key constants (`COB-SCR-F1`, etc.) |

**How to build / run:**

```bat
cobc -x -o GCic.exe GCic.cbl CHECKSRC.cbl LISTING.cbl
GCic.exe Colors.cbl
REM or:
run-gcic.cmd Colors.cbl
```

**Typical workflow:**

1. Start GCic with a source file path.  
2. Toggle options with **F1–F9** / **F12** (config dialect).  
3. Press **Enter** to compile.  
4. Enable listing (**F5**) for source + xref into `program.gclst`.  
5. On Windows, listings open in **Notepad** when no file association exists for `.gclst`.

**Configuration:** Edit `const-set-1.cpy` before compiling GCic. This tree defaults to **MinGW** Windows (`OS` = `'MINGW'`).

**Good for:** Day-to-day compile UX, teaching advanced TUI and multi-module COBOL, and producing readable listings/xrefs.

---

### `PEOPLE.cbl` — people master CRUD

**What it is:** A menu-driven application that maintains a **people / contacts** database in an **indexed sequential** file (`PEOPLE.DAT`, VBISAM on typical MinGW builds).

**What it demonstrates:**

- Full **CRUD**: create, read (view), update, soft-delete, list, search  
- `ORGANIZATION IS INDEXED` with dynamic access and record key  
- File status checking and creating the file on first run  
- `SCREEN SECTION` data-entry forms and menus  
- Copybooks for record layout (`person-rec.cpy`) and screen constants  
- Free-format source (`>>SOURCE FREE`)  
- Soft delete (status `D`) instead of physical erase  

**Person data stored:**

- ID (auto-assigned), status (A/I/D)  
- Title, first / middle / last / preferred names  
- Date of birth, gender  
- Email, phone, mobile  
- Physical address (lines, city, state/province, postal code, country)  
- Postal address (or “same as physical”)  
- Notes, created/updated dates  

**How to build / run:**

```bat
cobc -x -free -o PEOPLE.exe PEOPLE.cbl
PEOPLE.exe
REM or:
run-people.cmd
```

Data files appear in the working directory (for VBISAM often `PEOPLE.DAT.dat` / `PEOPLE.DAT.idx`).

**Menu:**

1. Add person  
2. View by ID  
3. Update by ID  
4. Soft-delete by ID (status `D`; hidden from list/search/export)  
5. Hard-delete by ID (permanent `DELETE` from indexed file)  
6. List all active people  
7. Search by last name (substring)  
8. Search by email (substring)  
9. Search by physical city (substring)  
E. Export active people to `PEOPLE.CSV` (quoted CSV, all person fields)  
0. Exit  

**Good for:** A realistic small business-style master-file app—closer to traditional COBOL production patterns than hello-world samples.

---

## Copybooks and shared assets

| File | Used by | Purpose |
|------|---------|---------|
| `screenio.cpy` | GCic, PEOPLE | Screen colour and CRT status constants |
| `const-set-1.cpy` | GCic | Compile-time configuration for GCic |
| `FileStat-Msgs.cpy` | GCic | Human-readable file status messages |
| `person-rec.cpy` | PEOPLE | Person master record fields |
| `bin/` | Runtime | Optional redistributable MinGW DLLs |

---

## What each sample is *for* (cheat sheet)

| Sample | Level | Focus |
|--------|-------|--------|
| **Colors** | Beginner | Screen colours and attributes |
| **DAY-FROM-DATE** | Intermediate | Functions, dates, linkage |
| **GCic** + helpers | Advanced | TUI tools, multi-module apps, listings |
| **PEOPLE** | Intermediate–advanced | Indexed files, CRUD, forms |

Suggested order if you are learning:

1. `Colors` — confirm screen I/O  
2. `DAY-FROM-DATE` — functions and modules  
3. `PEOPLE` — files and interactive maintenance  
4. `GCic` — larger utility and listing toolchain  

---

## Project layout (source-focused)

```text
GNUCobol-Samples/
├── Colors.cbl              Screen colour demo
├── DAY-FROM-DATE.cbl       Day-of-week user function
├── GCic.cbl                Interactive cobc front-end
├── CHECKSRC.cbl            GCic helper: classify source lines
├── LISTING.cbl             GCic helper: source + xref listing
├── PEOPLE.cbl              People master CRUD
├── person-rec.cpy          Person record layout
├── const-set-1.cpy         GCic configuration
├── screenio.cpy            Screen constants
├── FileStat-Msgs.cpy       File status text
├── run-gcic.cmd            Windows launcher for GCic
├── run-people.cmd          Windows launcher for PEOPLE
├── bin/                    Optional runtime DLLs
├── LICENSE                 GPL
└── README.md               This file
```

Built artefacts (`*.exe`, `*.dll`, `*.gclst`, `PEOPLE.DAT*`) may appear locally after you compile or run programs; they are not required to understand the sources.

---

## Troubleshooting

| Symptom | Likely cause | What to try |
|---------|----------------|-------------|
| `libcob-4.dll was not found` | Runtime not on `PATH` | Run `set_env.cmd`, use `run-*.cmd`, or open a new terminal after PATH changes |
| Blank / broken screens | Wrong terminal or no curses | Use Windows Terminal / cmd; ensure PDCurses-backed GnuCOBOL build |
| GCic: “LISTING module is not available” | `LISTING` not linked or not on module path | Build with `LISTING.cbl` or place `LISTING.dll` on `COB_LIBRARY_PATH` |
| GCic: “CHECKSRC” missing | Helper not linked | Build with `CHECKSRC.cbl` |
| `.gclst` “no app associated” | No file association | Open with Notepad, or use a GCic build that launches Notepad |
| PEOPLE won’t create file | Permissions / wrong directory | Run from a writable folder; check file status messages |

---

## Licence

See [LICENSE](LICENSE). Classic Cutler samples and this collection are intended for use under the **GNU General Public License** as indicated in the sources.

GnuCOBOL itself is free software; see the [GnuCOBOL project](https://gnucobol.sourceforge.io/) for compiler licensing and documentation.

---

## References

- [GnuCOBOL home](https://gnucobol.sourceforge.io/)  
- [GnuCOBOL on SourceForge](https://sourceforge.net/projects/gnucobol/)  
- [Windows MinGW binaries (Arnold Trembley)](https://www.arnoldtrembley.com/GnuCOBOL.htm)  
- GnuCOBOL sample / programmer guides on the project site (including historical GCic documentation)

---

## Contributing

Improvements that keep samples **compilable on current GnuCOBOL** (3.x), portable where practical, and well commented are welcome—especially fixes for new compiler warnings, clearer demos, and small real-world patterns (validation, reporting, multi-key files, etc.).
