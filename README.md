# ICL - Interactive Common Lisp

[![CI](https://github.com/atgreen/icl/actions/workflows/ci.yaml/badge.svg)](https://github.com/atgreen/icl/actions/workflows/ci.yaml)
[![Release](https://img.shields.io/github/v/release/atgreen/icl)](https://github.com/atgreen/icl/releases/latest)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)
[![Platform](https://img.shields.io/badge/platform-Linux%20%7C%20macOS%20%7C%20Windows-lightgrey)](https://github.com/atgreen/icl/releases)

ICL is an enhanced REPL for Common Lisp. It provides a modern interactive experience with readline-style editing, persistent history, tab completion, and an extensible command system. ICL works in your terminal, in a web browser with package browsing and data visualization, or integrated with Emacs via SLY/SLIME.

## Terminal REPL

<p align="center">
  <img src="assets/terminal-demo.gif" alt="ICL Terminal Demo">
</p>

*Syntax highlighting, paren matching, tab completion, paredit mode, and interactive inspector*

## Browser REPL

<p align="center">
  <img src="assets/browser-demo.gif" alt="ICL Browser Demo">
</p>

*Package browser, symbol inspector, data visualization, and class hierarchy graphs*

## Notebooks

<p align="center">
  <img src="assets/notebook-demo.gif" alt="ICL Notebook Demo">
</p>

*Jupyter-style notebooks with the full ICL editor per cell, rich outputs, interactive pivot tables, and reactive widgets*

ICL includes a Jupyter-style notebook that runs in the browser interface. Open one with the `,notebook` command or the `--notebook` flag:

```sh
icl --notebook                    # new, empty notebook
icl --notebook analysis.iclnb     # open an existing notebook
icl --notebook data.csv           # scaffold a notebook that loads the data file
```
```
,notebook                 ; new notebook (browser starts if needed)
,notebook analysis.iclnb  ; open a saved notebook (Tab completes filenames)
,notebook data.csv        ; new notebook that loads a data file
,notebook https://example.com/demo.iclnb  ; read-only preview from the web
```

In the browser, the notebook toolbar has **New**, **Open…** (a path, a URL, or a
list of your notebooks and data files) and **Upload…**; you can also drop a
`.iclnb` or a data file onto the notebook. Uploads are copied into the notebook
folder (never overwriting a file) and opened.

**Saving.** Notebooks save themselves about 2 seconds after each change, together
with their cell outputs, so a notebook reopens exactly as you left it, with no
need to re-run it. A new notebook starts with a name such as
`untitled-20261228-153012.iclnb` in the notebook folder
(`$XDG_DATA_HOME/icl/notebooks/`, usually `~/.local/share/icl/notebooks/`). The
toolbar shows the file and its state (*Saved*, *Saving…*, *● Unsaved*). A save
counts only once ICL confirms it; a failed save says so and retries. The browser
warns you before you close a tab with unsaved changes. A single output larger than
1 MB is left out of the file, with a note to re-run the cell. Set these in
`~/.iclrc`:

```lisp
(setf icl:*notebook-directory* #p"~/notebooks/")        ; where new notebooks and uploads go
(setf icl:*notebook-max-saved-output-bytes* (* 4 1024 1024)) ; or NIL for no limit
```

**Notebooks from the web.** Opening a URL shows a read-only preview: no cell runs,
and HTML, SVG and chart outputs stay hidden, until you click **Trust** (or
**Trust & Run all**). Trusting or saving it makes it a normal local notebook.

**Data-file templates.** Pointing `--notebook` (or `-b`) at a *data* file scaffolds
a fresh notebook wired to load it, chosen by the file's extension, and saves it as a
sibling `.iclnb` (your data file is never touched). `csv` and `tsv` ship built-in:
they read the file into `*df*` through the `,sql` read adaptor, so it becomes a
[Lisp-Stat](https://lisp-stat.dev/) `data-frame` when Lisp-Stat can be loaded, and
plain plists otherwise, and they end with a starter chart cell,
`(icl-sql:quick-chart *df*)`, which plots the first numeric columns. Give it
options to choose the chart yourself, for example
`(icl-sql:quick-chart *df* :x :flipper_length_mm :y :body_mass_g :color :species)`;
`:mark`, `:size`, `:tooltip`, `:bin`, `:log-x`, `:order` and `:title` are also
accepted. Neither
Lisp-Stat nor DuckDB is required: without DuckDB, ICL reads the file with its
own CSV reader (headers, quoted fields, numbers). Register your own template for
any extension in `~/.iclrc`:

```lisp
(icl:register-notebook-template "json"
  ;; A template is a function of the data file's pathname returning a list of
  ;; cell specs, each a plist (:kind :code|:markdown :source STRING).
  (lambda (path)
    (list (list :kind :code
                :source (format nil "(defparameter *data* (load-json ~S))"
                                (namestring path))))))
```

Notebooks can also be run **headlessly** (papermill-style) — parameterize and
execute without a browser, then save the result:

```sh
icl --notebook report.iclnb --execute --param region=West -o report-west.iclnb
```

`--param NAME=VALUE` (repeatable) overrides bindings before the run, so
parameters declared with `defvar` pick up the override.

Highlights:

- **The real ICL editor in every code cell** - paredit, auto-indent, syntax highlighting, completion, inline hints, and click-to-inspect symbols, not a plain text box.
- **Multi-form cells** - a cell may hold several forms; all are evaluated and the last is the cell's value.
- **Rich output** - a returned hash-table renders as a table, a Vega-Lite spec as a chart, a Mermaid string as a diagram, plus SVG/HTML/JSON/images. `(display obj)` emits several rich outputs from one cell; diagrams fit to width with scroll-to-zoom and drag-to-pan; each code cell shows its execution time.
- **Interactive tables** - a list of plists/alists (or a Lisp-Stat `data-frame`) renders as a sortable, filterable, **pivotable** grid, powered by Apache Arrow and Perspective (bundled, so it works fully offline). Drag columns into *Group By* to pivot and aggregate, or switch the same data to a bar / line / scatter / **heatmap** / **treemap** chart from the viewer settings — no chart spec needed. Column types are preserved, the layout is saved with the notebook, and any output can be maximized to fill the window (`Esc` restores).
- **Interactive widgets** - `(slider 'n :min 0 :max 100)`, `(dropdown 'r choices)`, `(checkbox 'b)`, `(text-input 's)`, `(button 'go)` bind a control to a symbol; changing it re-runs the cells that reference the symbol (reactive, no callbacks).
- **Markdown cells** with GitHub-flavored tables, **KaTeX math** (`$…$`, `$$…$$`), and `> [!NOTE]`/`WARNING`/`TIP` admonitions.
- **Run keys** - `Shift-Enter` runs and advances, `Alt-Enter` runs and inserts a cell below, `Ctrl-Enter` runs in place; plain `Enter` inserts a newline. Toolbar adds Run-above / Run-below and Restart-&-run-below.
- **Command mode** - press `Esc`, then `j`/`k` to move the selection, `a`/`b` to insert, `dd` to delete, `m`/`y` to switch markdown/code.
- **Cell tags & collapse** - tag cells (`parameters`, `hide-input`, `slide`, …); collapse a cell's input to show only its output.
- **Navigate & inspect** - table of contents from markdown headings, find & replace across cells (`Ctrl-F`), a variable inspector of everything the notebook has defined, and `(out N)` to reuse an earlier cell's value.
- **Manage the kernel** - interrupt a running cell, restart the backend image, or Restart & Run All.
- **Save & export** - notebooks autosave, outputs included, as plain-text `.iclnb` s-expressions; download any output (grid → CSV, chart → SVG), and export to a self-contained HTML file, a **reveal.js slide deck** (driven by slide tags), or a loadable jupytext-style `.lisp`. Grids/charts are snapshotted so they render in the exported files.

### Interactive data views (Perspective)

Tabular values — a list of plists/alists, or a Lisp-Stat `data-frame` — are
encoded as typed Apache **Arrow** and handed to an embedded
[Perspective](https://perspective.finos.org/) view. Perspective and its WebAssembly
engine are **bundled** (Apache-2.0), so everything works fully offline. All of the
following is point-and-click in the view's settings panel — no chart spec, and the
same configuration drives whichever visualization you pick:

- **Visualizations** — pivot **Datagrid** (with tree row/column groups and expand/collapse),
  **Y/X Bar** (grouped & stacked), **Column**, **Y Line**, **Y Area**,
  **Y/XY Scatter** (with color & size encodings), **Heatmap**, **Treemap**,
  **Sunburst**, and financial **Candlestick** / **OHLC**.
- **Pivot** — *Group By* (row pivots) and *Split By* (column pivots), nested to any depth.
- **Aggregate** — sum, mean, count, count-distinct, min, max, median, first/last, and more, per value column.
- **Filter & sort** — multiple per-column filter predicates and multi-column sorting.
- **Computed columns** — derive new columns with Perspective's expression language.
- **Column control** — show/hide and reorder columns; column types are preserved (numbers stay numeric, so aggregation is exact).
- **Themes** — light/dark, following the notebook.
- **Persisted & resizable** — the view configuration is saved with the notebook, and any output can be maximized to fill the window (`Esc` restores).

See [`examples/notebook-tour.iclnb`](examples/notebook-tour.iclnb) for a guided tour, and
[`examples/arrow-tables.iclnb`](examples/arrow-tables.iclnb) for table/pivot examples.

A notebook has two views, switched with the **Report** / **Edit** button at the
left of its toolbar. The edit view shows every cell with its code and controls.
The report view shows the notebook as a document: text, widgets, tables and
charts in a reading column, with each cell's code behind a **Show code** link
that appears on hover. The view is saved with the notebook. A notebook saved in
the report view without results runs itself when opened.

Four well-known Jupyter demos are ported as notebooks and open in the report
view. Start each from the root of the source tree, for example
`icl --notebook examples/lorenz.iclnb`:

- [`lorenz.iclnb`](examples/lorenz.iclnb) - the Lorenz attractor, with sliders for its three parameters.
- [`penguins.iclnb`](examples/penguins.iclnb) - Palmer Penguins: scatter plots by species and group summaries.
- [`titanic.iclnb`](examples/titanic.iclnb) - Titanic survival rates by sex, class and age.
- [`gapminder.iclnb`](examples/gapminder.iclnb) - life expectancy against income, with a year slider.

## Flame Graph Profiling

<p align="center">
  <img src="assets/flamegraph-demo.png" alt="ICL Flame Graph Demo">
</p>

*Interactive Speedscope flame graphs for performance profiling (SBCL only)*

Profile any expression with `,flame` and explore the results in an interactive [Speedscope](https://www.speedscope.app/) visualization. Switch between Time Order, Left Heavy, and Sandwich views to identify performance bottlenecks.

## Emacs Integration

<p align="center">
  <img src="assets/emacs-demo.gif" alt="ICL Emacs Demo">
</p>

*Synchronized browser visualization with SLY/SLIME - updates on C-x C-e, C-c C-c, and REPL input*

## Features

- **Syntax highlighting** - Colorized input with distinct colors for keywords, strings, comments, numbers, and symbols
- **Parenthesis matching** - Real-time highlighting of matching parentheses as you type
- **Paredit mode** - Structural editing with auto-close parens, safe deletion, and sexp navigation
- **Multi-line input** - Automatically detects incomplete expressions with smart indentation
- **Persistent history** - Command history saved across sessions
- **Tab completion** - Complete symbols, package-qualified names, and keywords
- **Command system** - Built-in commands prefixed with comma (e.g., `,help`)
- **Multiple Lisp support** - Works with SBCL, CCL, ECL, CLISP, ABCL, Clasp, Miser, EGCL, and Roswell
- **Error backtraces** - Automatic backtrace capture with `,bt` command to view stack traces
- **Thread inspection** - List and inspect threads in the inferior Lisp
- **Documentation lookup** - Quick access to function docs and apropos search
- **Interactive object inspector** - TUI for exploring objects with keyboard navigation
- **Tracing** - Enable/disable function tracing
- **Source location** - Find where functions are defined
- **Terminal-aware colors** - Automatically detects light/dark terminal background
- **AI integration** - Use `,explain` to get AI-powered explanations of code, errors, and results
- **Browser interface** - Web UI with package browser, symbol list, inspector, and xterm.js terminal
- **Notebooks** - Browser notebooks with the full ICL editor per cell, multi-form evaluation, rich outputs (charts, interactive pivot tables, diagrams), markdown with KaTeX math, `display()`, command-mode shortcuts, and export to HTML / `.lisp`
- **Data visualization** - Visualize hash tables, classes, sets, SVG, HTML, JSON, Vega-Lite charts, Mermaid diagrams, regex railroad diagrams, and function disassembly
- **Custom visualizations** - Define `icl-runtime:visualize` methods for your own classes
- **Flame graph profiling** - Interactive Speedscope visualizations for performance analysis (SBCL)
- **Code coverage** - HTML coverage reports via sb-cover (SBCL)
- **Emacs integration** - Works with SLY/SLIME for synchronized browser visualization

## Installation

### Fedora / RPM-based Systems

Add the ICL repository and install:
```sh
sudo dnf config-manager addrepo --from-repofile=https://atgreen.github.io/icl/rpm-repo/icl.repo
sudo dnf install icl
```

The RPM packages are GPG-signed. The signing key is imported automatically by dnf on first install.

### Debian / Ubuntu

Add the ICL repository and install:
```sh
curl -fsSL https://atgreen.github.io/icl/deb-repo/icl-archive-keyring.gpg | sudo tee /usr/share/keyrings/icl-archive-keyring.asc > /dev/null
echo "deb [signed-by=/usr/share/keyrings/icl-archive-keyring.asc] https://atgreen.github.io/icl/deb-repo stable main" | sudo tee /etc/apt/sources.list.d/icl.list
sudo apt update
sudo apt install icl
```

The DEB packages are GPG-signed. The signing key is imported in the first step above.

### Pre-built Binaries

Download from [GitHub Releases](https://github.com/atgreen/icl/releases):

| Platform | Formats |
|----------|---------|
| Linux | RPM, DEB, tarball |
| macOS | tarball (Apple silicon, arm64) |
| Windows | ZIP, EXE installer, MSI installer, Chocolatey |

[Roswell](https://roswell.github.io/) users can install with:

```sh
ros install atgreen/icl
cd ~/.roswell/local-projects/atgreen/icl
ocicl install
```

ICL depends on libraries that aren't published to Quicklisp/Ultralisp, so the
[ocicl](https://github.com/ocicl/ocicl) step is required to fetch them — `ros install` alone
will not produce a working `icl`.

### Building from Source

```sh
git clone https://github.com/atgreen/icl.git
cd icl
ocicl install
make
```

Requires SBCL, [ocicl](https://github.com/ocicl/ocicl), and libfixposix-devel.

## Usage

Start ICL (auto-detects available Lisp):
```sh
icl
```

Specify a Lisp implementation:
```sh
icl --lisp ccl
icl --lisp ecl
icl --lisp miser    # Miser
icl --lisp egcl     # Evergreen Common Lisp
icl --lisp roswell  # Use Roswell's managed environment
```

Evaluate an expression and exit:
```sh
icl -e '(+ 1 2 3)'
```

Load a file before starting the REPL:
```sh
icl -l init.lisp
```

Connect to an existing Slynk server:
```sh
icl --connect localhost:4005
```

Skip loading config file:
```sh
icl --no-config
```

Start with browser interface (opens IDE alongside terminal REPL):
```sh
icl -b
```

Open a browser notebook (a new one, an existing `.iclnb` file, or a data file
scaffolded from its extension template):
```sh
icl --notebook
icl --notebook analysis.iclnb
icl --notebook data.csv
```

## Emacs Integration

ICL ships an Emacs helper for SLY or SLIME that launches the browser REPL and
syncs visualizations with evals.

Minimal setup (adjust the path for your install):
```elisp
(add-to-list 'load-path "/path/to/icl/emacs")
(require 'icl)
```

Commands:
- `M-x icl` — start ICL browser connected to the current SLY/SLIME session
- `M-x icl-stop` — stop the ICL process
- `M-x icl-restart` — restart ICL

If you have both SLY and SLIME installed, ICL prefers SLY by default.
You can override this:
```elisp
(setq icl-backend 'slime)  ;; or 'sly or 'auto
```

If you install the package via RPM/DEB/Windows installer, the Emacs
files are placed in a standard site-lisp directory and you can just
`(require 'icl)`.

### Packaging Notes (RPM/DEB/Windows)

Suggested install locations for Emacs files:
- RPM: `%{_datadir}/emacs/site-lisp/icl/icl.el` and `icl-autoloads.el`
- DEB: `/usr/share/emacs/site-lisp/icl/icl.el` and `icl-autoloads.el`
- Windows: `<INSTALL>/share/emacs/site-lisp/icl/icl.el` and `icl-autoloads.el`

For packaging, include `icl-autoloads.el` and add the site-lisp path to
Emacs’ `load-path` (via site-start.d or the installer), then users can:
```elisp
(require 'icl)
```

## Commands

Commands are prefixed with a comma. Type `,help` for a full list.

### Navigation

| Command | Description |
|---------|-------------|
| `,cd <package>` | Change current package |
| `,pwd` | Show current package |
| `,ls [filter]` | List symbols (filters: functions, macros, variables, classes) |

### Documentation

| Command | Description |
|---------|-------------|
| `,doc <symbol>` | Show documentation |
| `,describe <symbol>` | Full description of symbol |
| `,apropos <pattern>` | Search for matching symbols |
| `,arglist <function>` | Show function arguments |
| `,source <symbol>` | View source in Monaco editor panel |
| `,edit <symbol>` | Open source in `$EDITOR` (alias: `,ed`) |

### Cross-Reference (Xref)

| Command | Description |
|---------|-------------|
| `,callers <symbol>` | Show functions that call symbol (alias: `,xc`) |
| `,callees <symbol>` | Show functions called by symbol (alias: `,xe`) |
| `,references <symbol>` | Show code that references variable (alias: `,xr`) |

### Inspection

| Command | Description |
|---------|-------------|
| `,inspect <expr>` | Interactive object inspector (alias: `,i`) |
| `,i` | Inspect last result (`*`) |
| `,inspect-static <expr>` | Non-interactive inspection output |
| `,slots <expr>` | Show slots of a class instance |

The interactive inspector (`,i` or `,inspect`) provides a TUI for exploring objects:

| Key | Action |
|-----|--------|
| `↑`/`↓` or `j`/`k` | Navigate entries |
| `Enter` | Drill into selected entry |
| `b` or `Backspace` | Go back to parent object |
| `q` or `Escape` | Quit inspector |

### Macros

| Command | Description |
|---------|-------------|
| `,macroexpand <form>` | Expand macro once |
| `,macroexpand-all <form>` | Fully expand all macros |

### Development

| Command | Description |
|---------|-------------|
| `,load-system <name>` | Load system via ocicl/Quicklisp/ASDF (alias: `,ql`) |
| `,libyear` | Show dependency freshness metric (requires ocicl) |
| `,changes [system]` | Show LLM-generated changelogs (requires ocicl) |
| `,time <form>` | Time expression evaluation |
| `,load <file>` | Load a Lisp file |
| `,compile-file <file>` | Compile a file |
| `,disassemble <fn>` | Disassemble a function |

### Data / SQL

| Command | Description |
|---------|-------------|
| `,sql <query>` | Query data with **DuckDB** — CSV/Parquet/JSON files, session data frames, and attached databases. Runs in the backend: prints a table and leaves the result in `*`, usable by your next form (`-o NAME` also binds `*NAME*`). `--adaptor NAME` chooses the result type — `auto` (default) yields a [Lisp-Stat](https://lisp-stat.dev/) `data-frame` or [vellum](https://github.com/sirherrbatka/vellum) table if either is loaded, else plists; or `df` / `vellum` / `plist`, or one you register (see below). In a notebook cell the result renders as an interactive grid regardless. |
| `,attach NAME TYPE CONNINFO` | Attach a **SQLite / Postgres / DuckDB** database so `,sql` can query it as `NAME.table` (joinable with files and data frames). No args lists attachments. |

`,sql` needs the [`duckdb`](https://duckdb.org/) CLI on `PATH`; the `sqlite`/`postgres`
extensions auto-install on first use. Attach databases in three scopes:

```lisp
;; Global, in ~/.iclrc:
(icl:register-sql-source "cache" :sqlite "/var/tmp/cache.db")
(icl:register-sql-source "pg" :postgres "host=localhost dbname=app user=me")
```
```
;; Terminal, for this session:
,attach cache sqlite /var/tmp/cache.db

;; Notebook-local: an ,attach CELL, saved with the .iclnb and scoped to it:
,attach pg postgres host=localhost dbname=app user=me
,sql SELECT u.name, o.total
     FROM pg.public.users u JOIN cache.orders o USING (user_id)
```

Conninfo may use `${ENV_VARS}`; passwords come from the environment (`PGPASSWORD`)
or `~/.pgpass`, never the notebook file.

**Parameterize with Lisp values.** `${LISP-FORM}` inside a query is evaluated in
the backend and spliced as a SQL literal — numbers inline, strings quoted, lists
as `(a, b)` for `IN` (always a literal, so a string value can't inject SQL):

```lisp
(defparameter *min-age* 40)
,sql SELECT * FROM 'people.csv' WHERE age > ${*min-age*}
,sql SELECT * FROM 'people.csv' WHERE city IN ${(list "London" "NYC")}
```

**Custom adaptors.** The result types (`df`, `vellum`, `plist`, `auto`) are a
small CLOS protocol — `icl-sql:build-result` / `result->rows` / `read-source` —
that ICL injects into the backend. Register your own with
`icl:register-sql-adaptor`, giving the backend source that defines it (simplest
via `icl-sql:define-simple-adaptor`), then select it with `--adaptor NAME`:

```lisp
(icl:register-sql-adaptor "names"
  "(icl-sql:define-simple-adaptor \"names\" (rows)
     (mapcar (lambda (r) (getf r :name)) rows))")
;; then:  ,sql --adaptor names SELECT * FROM 'people.csv'
```

### Debugging

| Command | Description |
|---------|-------------|
| `,bt` | Show backtrace from last error |
| `,step <form>` | Show traced function calls during evaluation |
| `,threads` | List all threads in inferior Lisp |
| `,trace <function>` | Enable tracing |
| `,untrace <function>` | Disable tracing |
| `,untrace-all` | Disable all tracing |

### Profiling (SBCL only)

| Command | Description |
|---------|-------------|
| `,profile <form>` | Profile a form with the statistical profiler |
| `,profile-start` | Start ongoing profiling |
| `,profile-stop` | Stop profiling and show results |
| `,profile-reset` | Reset profiler data |
| `,flame <form>` | Profile and show interactive flame graph in browser |
| `,cover-ql <system>` | Load system with code coverage instrumentation |
| `,cover-load <path>` | Load file with code coverage instrumentation |
| `,cover-report` | Generate and display HTML coverage report |
| `,cover-reset` | Clear all coverage data |

The `,flame` command (aliases: `,flamegraph`, `,fg`) profiles the expression and opens an interactive [Speedscope](https://www.speedscope.app/) flame graph in the browser. Requires browser mode (`,browser` or `icl -b`).

The `,cover-*` commands use SBCL's [sb-cover](https://www.sbcl.org/manual/#sb_002dcover) for code coverage analysis. Load code with `,cover-ql` or `,cover-load`, run your tests, then `,cover-report` to view coverage in a Monaco editor panel with expression-level highlighting:
- **Green** - Executed code
- **Red** - Not executed
- **Yellow** - Partial branch coverage (only one branch taken)

Aliases: `,cql` for `,cover-ql`, `,cl` for `,cover-load`.

### Source Viewer

The `,source` command opens a Monaco editor panel in the browser with:
- **Common Lisp syntax highlighting** - Keywords, special variables, constants, and lambda list markers
- **Hover documentation** - Hold mouse over any symbol to see its arglist and docstring
- **Multiple definitions** - Dropdown selector when a symbol has multiple definitions (e.g., function and compiler-macro)
- **Send to REPL** - Right-click → "Send Top-Level Form to REPL" or press Ctrl+Enter
- **Search** - Right-click → "Find..." or Ctrl+F when editor has focus

The Symbol Info panel also includes a **[Source]** link next to [Inspect] for functions, providing quick access to source code.

### Browser Visualization

| Command | Description |
|---------|-------------|
| `,browser` | Start browser-based IDE interface |
| `,notebook [file\|url]` | Open a browser notebook: new, an `.iclnb` file, a data file (via its template), or a read-only preview of a URL |
| `,viz <expr>` | Visualize data in browser (class hierarchies, hash-tables, images, JSON, and more) |

The `,viz` command automatically detects the type and displays an appropriate visualization:
- **Class names**: `'standard-object` → interactive class hierarchy graph with slots
- **Hash-tables**: `*my-ht*` → key-value table
- **FSet collections**: sets, maps, and bags with appropriate displays
- **JSON strings**: `"{\"key\": \"value\"}"` → syntax-highlighted, pretty-printed JSON
- **Image byte arrays**: PNG, JPEG, GIF, WebP data → displayed inline
- **SVG strings**: `"<svg>...</svg>"` → rendered SVG graphics
- **HTML strings**: `"<!DOCTYPE html>..."` → rendered in sandboxed iframe
- **Functions**: `#'mapcar` → disassembly output with theme-aware styling

#### Venn Diagrams for FSet Sets

Visualize one or more [FSet](https://github.com/slburson/fset) sets as Venn diagrams:

```lisp
,viz *fruits*                    ; Single set as circle with members
,viz *fruits* *red-things*       ; Two-set Venn diagram showing overlap
,viz *set-a* *set-b* *set-c*     ; Three-set Venn diagram
```

- **Single set**: Circle displaying members inside
- **Two sets**: Classic Venn diagram with left-only, intersection, and right-only regions
- **Three sets**: Triangle arrangement showing all 7 regions with counts

Venn diagrams automatically refresh after each REPL evaluation to reflect data changes.

#### Class Hierarchy Graph

The class hierarchy graph supports interactive exploration:
- **Click a node** to see available subclasses and add them one at a time
- **Hover over a node** to highlight all ancestor classes up to the root
- **Drag to pan**, scroll to zoom the graph

#### Images

Visualize image data stored in byte arrays:

```lisp
;; Load an image file into a byte vector
(defvar *img* (alexandria:read-file-into-byte-vector #P"photo.png"))
,viz *img*
```

Supported formats (detected by magic bytes): PNG, JPEG, GIF, WebP.

#### JSON and Code

JSON strings are automatically pretty-printed with syntax highlighting:

```lisp
(defvar *data* "{\"name\": \"Alice\", \"scores\": [95, 87, 92]}")
,viz *data*
```

All visualization panels auto-refresh after REPL evaluations.

#### Custom Visualizations

Define methods on `icl-runtime:visualize` to create custom visualizations for your own classes:

```lisp
;; Visualize a game board as HTML
(defmethod icl-runtime:visualize ((obj my-game-state))
  (list :html (render-board-html obj)))

;; Visualize data as SVG chart
(defmethod icl-runtime:visualize ((obj my-data-series))
  (list :svg (generate-chart-svg obj)))

;; Visualize config as JSON
(defmethod icl-runtime:visualize ((obj my-config))
  (list :json (serialize-to-json obj)))

;; Visualize metrics as Vega-Lite bar chart
(defmethod icl-runtime:visualize ((obj my-metrics))
  (list :vega-lite
        (format nil "{\"$schema\":\"https://vega.github.io/schema/vega-lite/v6.json\",
                      \"data\":{\"values\":~A},
                      \"mark\":\"bar\",
                      \"encoding\":{\"x\":{\"field\":\"name\",\"type\":\"nominal\"},
                                    \"y\":{\"field\":\"value\",\"type\":\"quantitative\"}}}"
                (metrics-to-json obj))))
```

Supported visualization types:
- `(:html string)` - Render HTML in sandboxed iframe
- `(:svg string)` - Render SVG graphics
- `(:json string)` - Syntax-highlighted JSON
- `(:vega-lite spec-string)` - Render [Vega-Lite](https://vega.github.io/vega-lite/) chart
- `(:mermaid definition-string)` - Render [Mermaid](https://mermaid.js.org/) diagram
- `(:regexp pattern-string)` - Render regex railroad diagram via [Regulex](https://jex.im/regulex/)
- `(:image-base64 mime-type base64-string)` - Image from base64 data

Return `NIL` from your method to fall back to ICL's built-in type detection.

See `examples/vega.lisp` for Vega-Lite, `examples/mermaid.lisp` for Mermaid diagrams, and `examples/regexp.lisp` for regex visualization.

#### Library Integration

Libraries can provide visualizations that work even when loaded before ICL connects (e.g., when attaching ICL to a running Lisp from Emacs). Define a `REGISTER-ICL-VIZ` function in your package:

```lisp
(in-package :my-library)

(defun register-icl-viz ()
  "Called by ICL to register visualizations for this library."
  (defmethod icl-runtime:visualize ((obj my-data-structure))
    (list :mermaid (my-struct-to-mermaid obj)))
  (defmethod icl-runtime:visualize ((obj my-config))
    (list :json (config-to-json obj))))
```

ICL automatically discovers and calls `REGISTER-ICL-VIZ` in all packages when `,viz` is invoked. The `icl-runtime` package is guaranteed to exist when your function is called. Each package is only processed once per session.

#### Security

Custom visualizations are protected with multiple layers of security:

| Type | Security Measures |
|------|-------------------|
| **HTML** | Sanitized server-side (scripts and event handlers removed), rendered in sandboxed iframe |
| **Mermaid** | Rendered in strict mode (click handlers and JavaScript disabled) |
| **Vega-Lite** | Expression functions disabled, AST-based evaluation only |
| **SVG** | Protected by CSP (inline scripts and event handlers blocked) |

The browser interface also enforces:
- **Content Security Policy (CSP)** - Blocks inline scripts and restricts resource loading
- **WebSocket origin validation** - Only accepts connections from localhost
- **X-Frame-Options: DENY** - Prevents clickjacking

These protections ensure that loading untrusted Lisp libraries with custom `visualize` methods cannot execute arbitrary JavaScript in your browser.

To disable these restrictions (for trusted code that requires JavaScript in visualizations), use:
```bash
icl -b --unsafe-visualizations
```

### Configuration

| Command | Description |
|---------|-------------|
| `,show-config` | Show config file location and customization options |
| `,reload-config` | Reload config file |
| `,paredit [on/off]` | Toggle paredit structural editing mode |

### Session

| Command | Description |
|---------|-------------|
| `,help` | Show all commands |
| `,info` | Show session information |
| `,history` | Show value history variables |
| `,lisp [name]` | Show or switch Lisp backend |
| `,clear` | Clear terminal |
| `,quit` | Exit ICL |

### AI Integration

| Command | Description |
|---------|-------------|
| `,explain` | Explain last result or error using AI |
| `,explain <code>` | Explain specific code |
| `,ai-cli [name]` | Show or set AI backend (gemini, claude, codex) |

The `,explain` command uses an AI CLI (auto-detected from PATH) to provide explanations of Lisp code, errors, and results. When using Gemini or Claude CLI, ICL provides an MCP server that gives the AI **read-only** access to the live Lisp environment - it can query documentation, describe symbols, and search for functions, but **cannot execute any code**.

Requires one of: [Gemini CLI](https://github.com/google-gemini/gemini-cli), [Claude CLI](https://github.com/anthropics/claude-code), or [Codex CLI](https://github.com/openai/codex)

## History Variables

ICL maintains history of recent values and inputs:

| Variable | Description |
|----------|-------------|
| `icl:_` / `icl:icl-*` | Last result |
| `icl:__` / `icl:icl-**` | Second-to-last result |
| `icl:___` / `icl:icl-***` | Third-to-last result |
| `icl:icl-+` | Last input form |
| `icl:icl-/` | Last returned values (all values) |

## Configuration

ICL loads a config file on startup (unless `--no-config` is specified). This file can contain any Common Lisp code.

**Config file locations:**
- **Linux/macOS:** `$XDG_CONFIG_HOME/icl/config.lisp` (default: `~/.config/icl/config.lisp`)
- **Windows:** `%APPDATA%\icl\config.lisp`

**History file locations:**
- **Linux/macOS:** `$XDG_STATE_HOME/icl/history` (default: `~/.local/state/icl/history`)
- **Windows:** `%LOCALAPPDATA%\icl\history`

Use `,show-config` to see the actual paths on your system.

### Configuration Variables

| Variable | Description |
|----------|-------------|
| `*default-lisp*` | Lisp implementation to use (`:sbcl`, `:ccl`, `:ecl`, `:clisp`, `:abcl`, `:clasp`, `:miser`, `:egcl`, `:roswell`) |
| `*prompt-string*` | Prompt format string (default: `"~A> "`) |
| `*result-prefix*` | Prefix for results (default: `"=> "`) |
| `*colors-enabled*` | Enable syntax coloring (default: `t`) |
| `*history-size*` | Maximum history entries (default: `1000`) |
| `*paredit-mode*` | Enable structural editing (default: `nil`) |
| `*ai-cli*` | AI CLI for `,explain` (`:gemini`, `:claude`, `:codex`, or `:auto`) |

### Customizing Lisp Invocation

Use `configure-lisp` to customize how ICL invokes a Lisp implementation:

```lisp
(icl:configure-lisp impl &key program args eval-arg)
```

- **`:program`** - Path to the executable
- **`:args`** - List of command-line arguments
- **`:eval-arg`** - The eval flag (e.g., `"--eval"`)

### Example Config File

```lisp
;; Use CCL instead of SBCL
(setf icl:*default-lisp* :ccl)

;; Custom SBCL with more memory
(icl:configure-lisp :sbcl
  :program "/opt/sbcl/bin/sbcl"
  :args '("--dynamic-space-size" "8192"))

;; Enable paredit mode
(setf icl:*paredit-mode* t)

;; Custom prompt
(setf icl:*prompt-string* "λ ~A> ")

;; Load commonly used systems
(asdf:load-system :alexandria)

;; Define custom utilities
(defun reload ()
  (asdf:load-system :my-project :force t))
```

## Keyboard Shortcuts

| Key | Description |
|-----|-------------|
| `Enter` | Submit a complete form only at the end of the buffer; otherwise insert newline |
| `Alt+Enter` | Always insert newline (works in most terminals) |
| `Shift+Enter` | Always insert newline (requires kitty keyboard protocol) |
| `Tab` | Complete symbol or show completion menu |
| `Ctrl+A` / `Home` | Move to beginning of line |
| `Ctrl+E` / `End` | Move to end of line |
| `Ctrl+F` | Forward character |
| `Ctrl+B` | Backward character |
| `Ctrl+N` | Next line (in multi-line input) |
| `Ctrl+P` | Previous line (in multi-line input) |
| `Ctrl+K` | Kill to end of line |
| `Ctrl+O` | Open line (insert newline, cursor stays) |
| `Ctrl+T` | Transpose characters |
| `Ctrl+U` | Clear entire line |
| `Alt+D` | Kill word forward |
| `Alt+Backspace` | Kill word backward |
| `Ctrl+L` | Clear screen |
| `Ctrl+D` | Delete character at cursor, or EOF if line empty (Emacs-style) |
| `Ctrl+Z` | Undo |
| `Ctrl+Y` | Redo |
| `Ctrl+C` | Cancel current input |
| `Ctrl+\` | Suspend process |
| `Ctrl+R` | Reverse history search (substring match) |
| `Ctrl+G` | Cancel search |
| `Up/Down` | Navigate history (on first/last line) or move cursor |
| `Alt+P` | History search backward (prefix match) |
| `Alt+N` | History search forward (prefix match) |
| `Alt+Q` | Reindent current form |
| `Alt+F` | Forward sexp (paredit mode only) |
| `Alt+B` | Backward sexp (paredit mode only) |
| `Ctrl+X` | Cut the selection to the clipboard |
| Mouse drag | Select text; releasing copies the selection to the clipboard |

**Notes:**
- Enter only submits a complete form when the cursor is at the end of the buffer; otherwise it inserts a newline, including in paredit mode
- With an active selection, Enter cancels the selection without changing the text, then applies the same rule
- Drag with the left mouse button to select; on release the selection is copied to the clipboard (via OSC 52 and, when available, `wl-copy`/`xclip`/`pbcopy`) and stays highlighted until the next edit or cursor move. Typing, paste, or Backspace/Delete replaces the selection; `Ctrl+X` cuts it.
- Because ICL tracks the mouse for selection, use your terminal's modifier (usually hold `Shift`) for its own native selection and scrollback.
- Use Alt+Enter in gnome-terminal and most other terminals. Shift+Enter only works in terminals with kitty keyboard protocol support (kitty, WezTerm, Alacritty, etc.).

## Environment Variables

| Variable | Description |
|----------|-------------|
| `ICL_SLYNK_PATH` | Override path to Slynk directory |
| `ICL_ASDF_PATH` | Override path to bundled ASDF (for backends without ASDF) |
| `ICL_BACKGROUND` | Override terminal background detection (`dark` or `light`) |
| `NO_COLOR` | When set to any non-empty value, disables colored output (see [no-color.org](https://no-color.org/)) |

## Supported Lisp Implementations

ICL aims to support multiple Common Lisp implementations. SBCL is the primary development and testing platform.

| Implementation | Status |
|---------------|--------|
| SBCL | Tested |
| CCL | Tested |
| ECL | Tested |
| ABCL | Tested |
| Roswell | Tested |
| Miser | Tested (see below) |
| EGCL | Tested (see below) |
| Clasp | Untested |
| CLISP | Experimental |

### Cached images

For implementations that can dump a world, ICL builds an image with Slynk
already loaded the first time you use them, and starts from that image after
that — a backend then comes up in a fraction of a second instead of loading
Slynk on every start.

| Implementation | Image | Started as |
|---------------|-------|------------|
| SBCL | `save-lisp-and-die` core | `sbcl --core <image> <port>` |
| EGCL | `save-lisp-and-die` core | `egcl --image <image> -- <port>` |
| Miser | `save-the-world` world | `miser <image> <port>` |

Images live in `~/.cache/icl/` (or `$XDG_CACHE_HOME/icl/`), named for the ICL
version, the implementation version and a hash of your init file (`~/.sbclrc`,
`~/.egclrc`), so any of those changing builds a fresh one. Your init file is
loaded into the image, so a session started from it has the same setup an
ordinary one would. Pass `--no-cache` to skip images entirely and load Slynk on
every start.

### Miser

[Miser](https://github.com/coalton-lang/miser) works as a backend. It is
multithreaded and ships ASDF, so it starts the same way the conventional
implementations do, and from a cached image after the first run. Evaluation,
completion, documentation, `,describe`, `,trace`, `,threads`, `,slots`,
`,callers`/`,callees`, `,disassemble` and the browser interface all work. The
limits:

- No interactive debugger (ICL drives SBCL's).
- No statistical profiler or flame graphs — `,profile` and `,flame` say so
  rather than failing.
- No `,references`: Miser records who calls a function, not who reads a
  variable.

### EGCL (Evergreen Common Lisp)

[EGCL](https://github.com/atgreen/evergreen) works as a backend, with the
limits its own documentation describes for an experimental implementation:

- No interactive debugger (ICL drives SBCL's).
- No statistical profiler or flame graphs — `,profile` and `,flame` say so
  rather than failing.
- No MOP, so the class browser shows no slots or class relationships.

EGCL's Slynk connection is single-threaded, so ICL does not redirect worker
thread input for it, and one evaluation runs at a time.

## Architecture

ICL operates as a frontend that communicates with a backend Lisp process via the Slynk protocol (from SLY). This architecture allows ICL to work with any Common Lisp implementation, provide consistent features regardless of backend, and connect to remote Lisp processes.

```mermaid
flowchart LR
    subgraph Clients
        Terminal
        Browser
        Emacs["Emacs"]
        AI["AI CLIs"]
    end

    subgraph ICL
        direction TB
        Web["Web Server"]
        MCP["MCP Server"]
        Client["Slynk Client"]
    end

    subgraph Lisp ["Lisp Image"]
        Server["Slynk Server"]
    end

    Terminal ---|stdin/stdout| ICL
    Browser ---|HTTP/WS| Web
    AI ---|HTTP| MCP
    Client & Emacs ---|Slynk| Server
```

All connections use randomly-assigned ports on localhost. When ICL starts an inferior Lisp, it finds an available port and configures Slynk to listen there. The browser interface (started with `,browser` or `icl -b`) serves a Dockview-based IDE with package browser, symbol list, inspector panels, and class hierarchy visualization. The browser automatically closes when ICL terminates. The MCP server (started on-demand by `,explain`) provides read-only AI tool integration.

## License

MIT License. See LICENSE file for details.

## Author

Anthony Green <green@moxielogic.com>
