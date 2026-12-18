<img src="assets/tambour.svg" alt="" width="96" align="right">

# Tambour

A desktop application for measured data, built on [Marey](https://github.com/Axym-Labs/marey): a
table whose columns carry units, a figure window, and F# scripting underneath both. Every action
taken in the interface is written down as script, so a figure is always reproducible from its
source, and the source runs unchanged in plain `dotnet fsi`.

> Named for the **Marey tambour**, the air capsule Étienne-Jules Marey used to turn a pulse, a
> breath or a muscle twitch into the movement of a recording stylus.

## Status

0.4.1 is the current release, on Marey 1.2.0, for Linux and Windows. It needs no .NET
installed, and its packages are on the Releases page.

## What it does

**Script and figure.** An F# script sits on the left and its figure on the right. Shift+F10 runs
the script in front in a worker process of its own, and the figure zooms, pans, reads out under the
pointer and shows a live figure's controls. File → Export figure… writes PNG, PDF or SVG, the
format the save dialog's file type, through Marey's own backends, never through a capture of the
window.

**The window** is laid out as PyCharm's: the menus behind ☰ at the left of the toolbar (Alt and a
menu's letter opens it; View → Main menu as a bar puts them back in a bar), and at its right the
script that runs with Run and Stop, Find action and the preferences. The status bar begins with
where you are: the workspace, the script, the figure on screen. Stripes of tool window buttons
along the edges open the files (Alt+1), the output (Alt+4), the problems (Alt+6), the variables,
the figure and the figure list, each closing again on a second press. The figure's side collapses
to its stripe, giving the editor the width, or goes into a window of its own (View → Figure in a
window, or the arrow in its header) with its list and actions, for a second screen; the commands'
keys work there too. It comes back with Dock in its header, by closing its window, or by dragging
its header onto the main window's right side. Where it was is kept for the next start.

**The figure list** beside the figure shows the figures the script in front drew on its last run,
as PyCharm's Plots window does. Its history (the clock in its header) keeps every figure of every
run and script, newest first; an earlier one shows as the picture it drew, fitted to the pane or at
its own size. Up and Down move through the list, Delete takes one off,
and a figure's image saves or copies from the list or the Figure menu. A run that draws a figure
exactly as before replaces its last picture rather than adding another.

**The editor** checks the script as it is typed, with completion, tooltips, the call's overloads
and renaming. A column plotted under the wrong unit is a compile error, underlined where it
happens. Where Marey can tell what a call is missing, such as `Chart.lineIn t x` without the
witnesses of its units, Alt+Enter or the right button on the call offers the fix. Alt+Enter,
Ctrl+Space (completion) and Shift+F6 (renaming) are Edit menu commands like any other, so their keys
can be changed in Preferences → Keyboard shortcuts. Ctrl+click or Ctrl+B on a name goes to its
definition. A definition in Marey or FSharp.Core opens read-only in a tab above the script, from the
source the app carries at the commit it was built from. Ctrl+Alt+Left goes back. Ctrl+/ comments
lines out and back in.

**Keys** are PyCharm's by default: Shift+F10 runs, Ctrl+F2 stops, Ctrl+F4 closes a tab, Ctrl+Alt+S
opens the preferences, Alt+1, Alt+4 and Alt+6 show the files, the output and the problems, and
Ctrl+Shift+F12 gives the figure the window. A key PyCharm spends on something Tambour does not have
yet (Ctrl+W, Ctrl+E, Ctrl+Y) does nothing rather than something else. **Find action** (Ctrl+Shift+A, or
Shift twice; F1 in Tambour's keymap) finds any command by its name, or by PyCharm's name for it,
with its menu and keys, and does it on Enter. Tambour's own
keymap (F5 runs, Ctrl+W closes, F2, F12, Ctrl+.) is one choice away in Preferences → Keyboard
shortcuts, with PyCharm's free keys as second keys in it.

**GUI actions** (title, labels, a log, logit or asinh y axis, time on the x axis, domain, theme,
legend, colour, the colour axis's log and colorbar, facet, fit, a layer, rasterised layers)
edit the script rather than the figure. They are in the row above the figure, its ⋯ menu, the
Figure menu and Find action. An action, a fix and typed text share one history, so
Ctrl+Z takes back each in turn.

**Variables.** After a run, the Variables tab below the script lists the values it binds: each
name, its type with its units (`float<m/s ^ 2>`), and its value on one line. A click goes to the
`let` that binds it.

**Other libraries' values.** A value from a library that describes its own display through
[RichDisplay](https://github.com/Axym-Labs/richdisplay) (a matrix, a fit result) gets an eye
button in the Variables tab, which shows it on the figure's side as its library draws it: SVG,
PNG or text, fitted or at its own size, until Escape or *Live figure*. Tambour's own tables show
this way in a notebook. HTML displays wait for RichDisplay's first published release.

**Tables.** A table is a grid of typed columns, each with a name and a unit, imported from CSV or
Arrow or typed in. A drag selects a block of cells and Ctrl+drag adds more, which Delete empties
at once; on whole rows already empty, Delete removes them. The right button offers what applies
where it is pressed: a column's header its name, its readings' uncertainty and how it is shown, a
row's header the rows' commands, and a cell the cells'; the Table menu has them all. Selecting two columns and pressing
Ctrl+Shift+P writes a `plot { }` block for them into the script, and a point picked in the figure
marks its row in the grid. Edits to a table run the figure again and are undone like the
script's.

**Uncertainties.** *Uncertainty…* in a float column's header menu says, in the lab's words, how
uncertain each reading is on its own (a resolution, a ± per reading, a standard uncertainty, a
certificate's U and k) and what every reading shares (a calibration, a zero offset). Typing
`1.234 ± 0.005` or `1.234(5)` in a cell keeps that row's uncertainty in a column `u(name)` beside
it, so the CSV reads anywhere. *Combine as readings* turns repeated readings into their means with
s/√n. The script sees such a column as `Uncertain<m>` (Marey.Uncertainty) and plots it with its
error bars. A value a script binds with its uncertainty is not a figure, so working one out in
steps leaves the figure list alone: its row in the Variables tab has a button that shows its budget,
each input's share of the variance, on the figure's side until Escape.

**Workspaces.** A workspace holds an experiment's scripts and tables, and each window tab is one
workspace; nothing is shared between tabs. Its scripts and tables open as tabs of the editor
area, the files panel lists them, and Ctrl+N makes another script in it. Every script reads every
table, keeps its own history and runs in its own worker. A new workspace saves as a single
`.tambour` file: a zip holding the scripts, the tables, the workspace's settings, the prelude
generated from the tables and the figure last shown, which serves as its thumbnail. File → Export
as folder writes the same contents out as plain files, but the thumbnail. A folder of scripts opens
as a workspace too.

## Using it

```bash
tambour                        # the tabs open at the last quit, or the start view
tambour paper.tambour          # a workspace file
tambour figure.fsx             # a script
tambour analysis/              # a folder, as a workspace
```

A script may take `open Marey` and the SI unit symbols for granted. An axis has a unit where the
script gives one (`x U.second (fun r -> r.Time)`) and none where it does not
(`x (fun r -> r.Index)`). A script that wants every axis to have one opens `Marey.UnitsOfMeasure`,
as does one that passes arrays in units to `Chart.lineIn` and its kin, which only that mode has.
A workspace's tables reach its scripts as typed records through a generated `prelude.fsx`. Inside
Tambour it binds the columns in the grid, and outside it reads the table files, so a script that
loads `prelude.fsx` and references Marey runs as it is in `dotnet fsi`. Each table is a binding in
the module `Tables`, by its name: the table `trials` is `Tables.trials`, and a row of it a
`Trial`. A script's own `let trials = …` is its own and leaves the table alone, and a script and
its prelude joined into one file still compile.
`#r "nuget: …"` works where a .NET SDK is installed, and says what to install where none is.

A workspace on disk, unpacked or exported:

```text
paper/
  figure.fsx
  analysis.fsx
  tables/trials.csv
  workspace.json               # the scripts open and the one in front, the Marey last run on, export DPI and fonts, the layout
  prelude.fsx                  # written by Tambour from the tables, again at every open
  thumbnail.png                # the figure last shown; in a .tambour, not exported
```

A `.tambour` unzipped is such a folder, and runs in `dotnet fsi` as it is. It is a copy: what is
changed in it reaches the `.tambour` only when the folder is opened in Tambour (`tambour paper/`)
and saved over the file with Save as.

Settings are kept in `~/.config/tambour` (`$XDG_CONFIG_HOME`) on Linux and `%APPDATA%\Tambour` on
Windows. An open `.tambour` is unpacked into the cache (`~/.cache/tambour`,
`%LOCALAPPDATA%\Tambour`) and written back to its file on every save, through a temporary file
beside it, so a save cut short leaves the file as it was.

A workspace's script also runs without the window, for figures and numbers to regenerate:

```bash
tambour --run paper.tambour                                   # the script in front; figures to .
tambour --run paper.tambour --script analysis.fsx --out figs  # another script, figures to figs/
tambour --run paper.tambour --format png,pdf,svg --size 1200x750
```

The tables are read with the same prelude, column types and units as in the app. What the script
prints goes to stdout, and every figure it binds, as the figure list shows them, is written to
`<out>/<binding>.png` (and `.pdf`, `.svg` as asked) with the workspace's export DPI and fonts.
Diagnostics go to stderr, and the exit code is 1 when the script does not compile or throws. A
`.tambour` is read into a directory of its own and never written, so a workspace open in Tambour
runs too. `--update-thumbnail` asks for the one exception: the `.tambour`'s thumbnail is made the
script's first figure and the file written as a save in the app writes it, unless a Tambour has it
open.

```bash
tambour --run paper.tambour --update-thumbnail
```

### On Linux

Tambour comes as a tarball, `tambour-<version>-linux-x64.tar.gz`, and as an AppImage. The tarball
unpacks to a directory that runs from anywhere. At each start Tambour writes its desktop entry,
icon, the `application/x-tambour` file type and a thumbnailer under `~/.local/share`
(`$XDG_DATA_HOME`), where they are missing or differ. A `.tambour` then opens in
Tambour from the file manager and shows its figure as a thumbnail, and a Wayland shell shows the
window under Tambour's icon.
Until that first start the app menu has no Tambour: `tambour --register` writes the same files
without opening a window, and says where. A version unpacked to a new directory points them at
itself at its own first start, or with its own `--register`.

On a Wayland desktop the app draws through XWayland, which reports no scaling per screen. At start
it asks the compositor and X11 for each screen and sets `AVALONIA_SCREEN_SCALE_FACTORS` from them,
unless a scaling is already set (`AVALONIA_SCREEN_SCALE_FACTORS`, `AVALONIA_GLOBAL_SCALE_FACTOR`,
`QT_SCREEN_SCALE_FACTORS`, `QT_SCALE_FACTOR`). `tambour --check-scaling` prints what both said and
the factors. A scale changed while the app runs takes effect at its next start.

### On Windows

Tambour comes as a zip, `tambour-<version>-win-x64.zip`. Unpacked anywhere, `tambour.exe` runs
from the folder; nothing is installed, and deleting the folder removes it apart from its settings.
The first start is slower while Windows scans the newly unpacked files. Preferences → Recent files
→ *Open .tambour files with Tambour* registers the file type for the current user.

`tambour.exe` is a windowed program. A check started from a terminal writes to that terminal, but
the prompt comes back before the check ends; in `cmd`, `start /wait tambour.exe --check-package`
waits for it and leaves its exit code in `%errorlevel%`.

The package is not code-signed yet, so Windows treats it as coming from an unknown publisher:

- **SmartScreen** says "Windows protected your PC" on the first start. *More info* → *Run anyway*
  starts it, and it does not ask again. Unblocking the zip before unpacking it (its *Properties* →
  *Unblock*) avoids the prompt.
- **Smart App Control**, where it is on, blocks Tambour or one of its libraries ("Smart App Control
  has blocked part of this app") and has no exception for a single app. Tambour runs only with it
  off: *Windows Security* → *App & browser control* → *Smart App Control settings* → *Off*. Recent
  Windows 11 builds let it be turned on again afterwards; older ones only through a reinstall.
  Most machines have it off already, including every machine upgraded from Windows 10.

## Shape

- **Shell:** Avalonia, in F#. Figures are painted by Marey's Skia painter, the same code that
  writes its PNG and PDF exports. A figure past Marey's canvas threshold in primitives goes
  through Marey's GPU renderer where OpenGL 3.3 is available.
- **Scripts run out of process.** A worker holds an F# interactive session and sends each
  figure's scene back in Marey's wire format. Cancelling a script ends the worker; a warm spare
  takes its place.
- **The language service runs out of process too**, on the F# compiler service bundled with the
  app, so completion and the unit error need no .NET SDK.
- **A table reaches a script as a typed record**, regenerated when the columns change, so
  plotting a column under the wrong unit is a compile error.
- **Marey is referenced from NuGet at an exact version**, and only through its public API.

## Building

Building needs the .NET 10 SDK (`global.json`). Marey comes from nuget.org, at the exact version
`Directory.Packages.props` pins.

```bash
dotnet build Tambour.slnx
dotnet test Tambour.slnx
dotnet run --project src/Tambour -- --self-check
```

`--self-check` opens a window, paints a figure in it and exits, with 0 if it painted. Some tests
check every GUI action against Marey's examples. They look for the examples in a checkout of Marey
beside this one, or in `MAREY_EXAMPLES`, at the commit `Directory.Packages.props` names, and skip
when there is none.

Three more checks run the app end to end, each exiting 0 when it holds:

- `tambour --check-pane [--scaling 2]`: the figure pane against Marey's PNG export on both of its
  paint paths, and a million points from their bytes to the screen, timed only where the GPU
  renderer runs on a GPU;
- `tambour --check-analysis-latency <script>` (once `--check-analysis`): a startup-timing check of
  the language service, cold, to the first error of a script meant to have one;
- `tambour --check-package`: a script opened, drawn, its unit error shown and taken back, an
  action applied and taken back, and a PNG exported that `renderPng` draws pixel for pixel.

## Packages

`tools/package.sh [version]` writes to `artifacts/package` a self-contained Linux tarball (and an
AppImage of it where `appimagetool` is on the path) and a Windows zip. The app writes nothing next
to its executable. Settings, caches and the workers' sockets go to the XDG directories on Linux and
to the user's application data on Windows (the sockets to its temporary directory), so the same
directory can also be wrapped as a Flatpak or an AUR package. `tools/no-dotnet.sh` runs a command
in a bubblewrap sandbox that hides every .NET installation:

```bash
tools/no-dotnet.sh path/to/tambour-<version>-linux-x64/tambour --check-package
```

CI builds the same packages on a run by hand and on a tag `v<version>`, and checks the tarball
and the AppImage end to end. A tag's run, once every job holds, opens a draft GitHub Release with
the packages and their `SHA256SUMS`; a tag with a suffix (`v1.0.0-rc.1`) makes a prerelease.

[Third-party notices](THIRD-PARTY-NOTICES.md) list what a package carries and under which licences.

## Licence

[MPL-2.0](LICENSE). Changes to Tambour's own files stay open; using it, bundling it or building
on it does not put anything else under the same terms.
