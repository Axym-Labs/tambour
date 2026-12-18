/// The window: a menu bar and a toolbar over the script on the left and its figure (or a table) on
/// the right, the problems and the output in a panel below the script, a status bar at the foot. An Elmish loop over FuncUI, whose messages include
/// everything the worker says.
module Tambour.Shell

open System
open System.IO
open System.Threading
open System.Threading.Tasks
open Elmish
open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI
open Avalonia.FuncUI.Builder
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Elmish
open Avalonia.FuncUI.Hosts
open Avalonia.FuncUI.Types
open Avalonia.Input
open Avalonia.Input.Platform
open Avalonia.Interactivity
open Avalonia.Layout
open Avalonia.Media
open Avalonia.Platform.Storage
open Avalonia.Threading
open Avalonia.VisualTree
open Tambour.Protocol

/// The figure pane in FuncUI's terms.
module Pane =

    let create (attrs: IAttr<FigurePane> list) : IView<FigurePane> = ViewBuilder.Create<FigurePane>(attrs)

    let picture (p: Picture) : IAttr<FigurePane> =
        AttrBuilder<FigurePane>.CreateProperty<Picture>(
            "Picture",
            p,
            ValueSome(fun (v: FigurePane) -> v.Picture),
            ValueSome(fun (v: FigurePane, p) -> v.Picture <- p),
            ValueSome(fun (a: obj, b: obj) -> obj.ReferenceEquals(a, b))
        )

    let readout (r: ReadoutState option) : IAttr<FigurePane> =
        AttrBuilder<FigurePane>.CreateProperty<ReadoutState option>(
            "Readout",
            r,
            ValueSome(fun (v: FigurePane) -> v.Readout),
            ValueSome(fun (v: FigurePane, r) -> v.Readout <- r),
            ValueNone
        )

    let marks (points: Point[]) : IAttr<FigurePane> =
        AttrBuilder<FigurePane>.CreateProperty<Point[]>(
            "Marks",
            points,
            ValueSome(fun (v: FigurePane) -> v.Marks),
            ValueSome(fun (v: FigurePane, p) -> v.Marks <- p),
            ValueSome(fun (a: obj, b: obj) -> obj.ReferenceEquals(a, b))
        )

    let onPicked (f: Rect -> unit) : IAttr<FigurePane> =
        let subscribe (view: AvaloniaObject, handler: Rect -> unit, token: CancellationToken) =
            let d = (view :?> FigurePane).Picked.Subscribe handler
            token.Register(fun () -> d.Dispose()) |> ignore

        AttrBuilder<FigurePane>.CreateSubscription<Rect>("Picked", subscribe, f)

    let onInput (f: LiveInput -> unit) : IAttr<FigurePane> =
        let subscribe (view: AvaloniaObject, handler: LiveInput -> unit, token: CancellationToken) =
            let d = (view :?> FigurePane).Input.Subscribe handler
            token.Register(fun () -> d.Dispose()) |> ignore

        AttrBuilder<FigurePane>.CreateSubscription<LiveInput>("Input", subscribe, f)

/// The script editor in FuncUI's terms.
module Editor =

    let create (attrs: IAttr<ScriptEditor> list) : IView<ScriptEditor> = ViewBuilder.Create<ScriptEditor>(attrs)

    let text (t: string) : IAttr<ScriptEditor> =
        AttrBuilder<ScriptEditor>.CreateProperty<string>(
            "Text",
            t,
            ValueSome(fun (v: ScriptEditor) -> v.Text),
            ValueSome(fun (v: ScriptEditor, t) -> v.Text <- t),
            ValueNone
        )

    let language (l: LanguageService) : IAttr<ScriptEditor> =
        AttrBuilder<ScriptEditor>.CreateProperty<LanguageService>(
            "Language",
            l,
            ValueSome(fun (v: ScriptEditor) -> v.Language),
            ValueSome(fun (v: ScriptEditor, l) -> v.Language <- l),
            ValueSome(fun (a: obj, b: obj) -> obj.ReferenceEquals(a, b))
        )

    /// Moves the caret when the request's serial changes.
    let goTo (request: (int * int * int) option) : IAttr<ScriptEditor> =
        AttrBuilder<ScriptEditor>.CreateProperty<(int * int * int) option>(
            "GoTo",
            request,
            ValueNone,
            ValueSome(fun (v: ScriptEditor, r) ->
                match r with
                | Some(_, line, column) -> v.GoTo(line, column)
                | None -> ()),
            ValueNone
        )

    let private subscription name (events: ScriptEditor -> IObservable<'a>) (f: 'a -> unit) : IAttr<ScriptEditor> =
        let subscribe (view: AvaloniaObject, handler: 'a -> unit, token: CancellationToken) =
            let d = (events (view :?> ScriptEditor)).Subscribe handler
            token.Register(fun () -> d.Dispose()) |> ignore

        AttrBuilder<ScriptEditor>.CreateSubscription<'a>(name, subscribe, f)

    let path (p: string) : IAttr<ScriptEditor> =
        AttrBuilder<ScriptEditor>.CreateProperty<string>(
            "Path",
            p,
            ValueSome(fun (v: ScriptEditor) -> v.Path),
            ValueSome(fun (v: ScriptEditor, p) -> v.Path <- p),
            ValueNone
        )

    let onEdited f = subscription "Edited" (fun e -> e.Edited) f
    let onProblemsChanged f = subscription "ProblemsChanged" (fun e -> e.ProblemsChanged) f
    let onCaretMoved f = subscription "CaretMoved" (fun e -> e.CaretMoved) f
    let onFixed f = subscription "Fixed" (fun e -> e.Fixed) f
    let onDefined f = subscription "Defined" (fun e -> e.Defined) f

    let readOnly (value: bool) : IAttr<ScriptEditor> =
        AttrBuilder<ScriptEditor>.CreateProperty<bool>(
            "ReadOnly",
            value,
            ValueSome(fun (v: ScriptEditor) -> v.ReadOnly),
            ValueSome(fun (v: ScriptEditor, r) -> v.ReadOnly <- r),
            ValueNone
        )

/// The table grid in FuncUI's terms.
module Sheet =

    let create (attrs: IAttr<TableGrid> list) : IView<TableGrid> = ViewBuilder.Create<TableGrid>(attrs)

    let table (t: Tambour.Data.Table) : IAttr<TableGrid> =
        AttrBuilder<TableGrid>.CreateProperty<Tambour.Data.Table option>(
            "Table",
            Some t,
            ValueSome(fun (v: TableGrid) -> v.Table),
            ValueSome(fun (v: TableGrid, t) -> v.Table <- t),
            ValueSome(fun (a: obj, b: obj) ->
                match a, b with
                | (:? (Tambour.Data.Table option) as x), (:? (Tambour.Data.Table option) as y) ->
                    match x, y with
                    | Some x, Some y -> obj.ReferenceEquals(x, y)
                    | None, None -> true
                    | _ -> false
                | _ -> false)
        )

    /// A handler for one of the grid's events. FuncUI keeps the first handler it is given unless
    /// told otherwise, and the grid is one control for whichever table is in front, so a handler
    /// that names its table (`dispatch (EditHeader(t.Name, column))`) is replaced when the table
    /// changes (`OnChangeOf t.Name`); without it, the grid kept reporting the first table it
    /// showed, and a header double-clicked on any other opened no editor.
    let private subscription name (events: TableGrid -> IObservable<'a>) (f: 'a -> unit) (options: SubPatchOptions) : IAttr<TableGrid> =
        let subscribe (view: AvaloniaObject, handler: 'a -> unit, token: CancellationToken) =
            let d = (events (view :?> TableGrid)).Subscribe handler
            token.Register(fun () -> d.Dispose()) |> ignore

        AttrBuilder<TableGrid>.CreateSubscription<'a>(name, subscribe, f, options)

    let marked (rows: Set<int>) : IAttr<TableGrid> =
        AttrBuilder<TableGrid>.CreateProperty<Set<int>>(
            "Marked",
            rows,
            ValueSome(fun (v: TableGrid) -> v.Marked),
            ValueSome(fun (v: TableGrid, r) -> v.Marked <- r),
            ValueNone
        )

    let layout (l: GridLayout) : IAttr<TableGrid> =
        AttrBuilder<TableGrid>.CreateProperty<GridLayout>("Layout", l, ValueSome(fun (v: TableGrid) -> v.Layout), ValueSome(fun (v: TableGrid, l) -> v.Layout <- l), ValueNone)

    // Those that take the table's name report on that table, and are replaced when it changes.
    let onLayoutChanged (table: string) f = subscription "LayoutChanged" (fun g -> g.LayoutChanged) f (SubPatchOptions.OnChangeOf table)
    let onEdited f = subscription "Edited" (fun g -> g.Edited) f SubPatchOptions.Never
    let onSelectionChanged (table: string) f = subscription "SelectionChanged" (fun g -> g.SelectionChanged) f (SubPatchOptions.OnChangeOf table)
    let onRefused f = subscription "Refused" (fun g -> g.Refused) f SubPatchOptions.Never
    let onHeaderActivated (table: string) f = subscription "HeaderActivated" (fun g -> g.HeaderActivated) f (SubPatchOptions.OnChangeOf table)
    let onInsertColumnAt (table: string) f = subscription "InsertColumnAt" (fun g -> g.InsertColumnAt) f (SubPatchOptions.OnChangeOf table)
    let onUncertaintyOf (table: string) f = subscription "UncertaintyOf" (fun g -> g.UncertaintyOf) f (SubPatchOptions.OnChangeOf table)

/// The script the window opens with.
let example =
    """// ▶ at the top right runs the script (Shift+F10), ■ stops it (Ctrl+F2).
open Marey.UnitsOfMeasure

let t = Array.init 100 (fun i -> float i * 0.05<s>)

let fall =
    interact {
        let! h = Control.slider U.metre "height" 10.0<m> 100.0<m> 50.0<m>
        return
            Chart.lineIn U.second U.metre t (t |> Array.map (fun t -> max 0.0<m> (h - 0.5 * 9.81<m/s^2> * t * t)))
            |> Chart.withTitle "A dropped ball"
    }
"""

/// What every script may take for granted.
let prelude = Evaluation.prelude

/// What a workspace asks of the window that holds it, whose tabs are workspaces.
type Tabs =
    { /// A new tab, with an empty script.
      New: unit -> unit
      /// The tab of a script or a project directory: the one showing it already, or a new one.
      Open: string -> unit
      /// Closes the workspace's own tab, asking first about what is unsaved in it.
      Close: unit -> unit
      /// Shows the next tab, or with -1 the one before, round the ends.
      Cycle: int -> unit
      /// A script or project opened or saved under a new name, for the recent list.
      Opened: string -> unit
      /// The recent list emptied, or with `true` only of what is no longer on disk.
      ForgetRecent: bool -> unit
      /// Saves every tab with unsaved work.
      SaveAll: unit -> unit
      /// Closes every tab of a project directory, asking first about what is unsaved.
      CloseProject: string -> unit
      /// Asks for a name, under a title, the current one given; none where it was cancelled.
      AskName: string -> string -> Task<string option>
      /// Asks to go ahead with deleting the files named; Cancel is the default.
      ConfirmDelete: string list -> Task<bool>
      /// Asks a question with two answers, the yes and the no named; true for yes.
      Confirm: string -> string -> string -> Task<bool>
      /// Asks what to do with the unsaved work named: save it, drop it, or keep it as it is.
      AskUnsaved: string list -> Task<Unsaved>
      /// A script moved: the tab showing it follows it.
      Renamed: string -> string -> unit
      /// Files deleted: a tab showing one of them closes, as there is nothing left to save.
      Deleted: string list -> unit
      /// Moves the workspace's tab into a window of its own.
      Detach: unit -> unit
      /// The figure's side into a window of its own (true), or back into the window (false), for
      /// every tab of the window.
      FigureWindow: bool -> unit
      /// The figure's window brought to the front.
      RaiseFigure: unit -> unit
      /// Opens the Preferences dialog.
      Preferences: unit -> unit
      /// The tables of the other tabs, each with its tab's name.
      OtherTables: unit -> (string * Tambour.Data.Table) list
      /// Asks which of these tables to take; none where it was cancelled.
      PickTable: (string * Tambour.Data.Table) list -> Task<Tambour.Data.Table option> }

/// What a workspace runs with: its workers, started when first asked, the language service it
/// shares with the other workspaces, the control it is drawn in, and the window's tabs.
type Env =
    { /// Workers for a script opened beside the others, started when it first runs.
      NewWorkers: unit -> LazyWorkers
      Language: LanguageService
      Host: Control
      Tabs: Tabs }

/// The window the workspace is in, whose pickers ask where a file is.
let private topOf (env: Env) : TopLevel = TopLevel.GetTopLevel env.Host

/// The most output kept, in characters; older text goes first.
[<Literal>]
let private MaxOutput = 200_000

/// How soon a second Shift after the first opens Find action, in milliseconds.
[<Literal>]
let private DoubleShift = 400.0

/// How many matches Find action shows.
[<Literal>]
let FindShown = 12

/// A library's source, or a file beside the script, opened read-only by go to definition: where
/// it is (in the sources the app carries, or on disk), its tab's name and tip, its text, and the
/// line last gone to in it.
type Opened =
    { File: string
      Name: string
      Tip: string
      Text: string
      Line: int }

/// A place go to definition left, to come back to: in the script (no file) or in an opened source.
type Place =
    { File: string option
      Line: int
      Column: int }

/// A script of the workspace that is not the one in front: what is its own, kept while another is
/// edited and given back when it is chosen again. Its workers go on answering, and what they say is
/// applied to it here.
type Parked =
    { Script: string
      Path: string option
      Saved: string
      History: History.History
      Workers: LazyWorkers
      Figures: FigureInfo[]
      Selected: int
      Picture: Picture
      Readout: ReadoutState option
      Controls: ControlInfo[]
      Playing: Set<int>
      Output: string
      Variables: VariableInfo[]
      Displays: Displays.Shown[]
      Displaying: string option
      Diagnostics: Diagnostic[]
      Problems: Diagnostic[]
      Actions: ActionOutcome[]
      Columns: string[]
      Inputs: Map<string, string>
      Running: bool
      ActionNote: string
      ShowFigure: string option
      Caret: int * int
      Sources: Opened list
      Shown: int
      Back: Place list }

and Model =
    { Script: string
      /// The workers that run the script in front.
      Workers: LazyWorkers
      /// The workspace's scripts open as tabs, by path, in their order; the one in front among them.
      Order: string list
      /// The open scripts not in front, by path. One in `Order` and not here is read from its file
      /// when it is first chosen.
      Parked: Map<string, Parked>
      /// The tables whose tabs are closed: still the workspace's, and its scripts', but not in the
      /// editor area until shown again.
      ClosedTables: Set<string>
      Figures: FigureInfo[]
      Selected: int
      Picture: Picture
      Readout: ReadoutState option
      Controls: ControlInfo[]
      /// The controls whose time is playing.
      Playing: Set<int>
      Output: string
      /// The values the last good run bound, as the variables tab lists them.
      Variables: VariableInfo[]
      /// Those of them another library shows, through RichDisplay, as the worker sent them.
      Displays: Displays.Shown[]
      /// The value shown on the figure's side in place of the figure, by its name.
      Displaying: string option
      Diagnostics: Diagnostic[]
      /// What the language service finds in the script as it is typed.
      Problems: Diagnostic[]
      /// A place to move the caret to, with a serial so the same place can be asked for twice.
      GoTo: (int * int * int) option
      /// What each GUI action would come to for the figure on screen, and its rows' columns.
      Actions: ActionOutcome[]
      Columns: string[]
      /// What is typed into the actions panel, by field.
      Inputs: Map<string, string>
      Running: bool
      Status: string
      /// What the last GUI action did, shown until the script is next edited.
      ActionNote: string
      /// Every change to the script, to take back and do again.
      History: History.History
      /// Where the script is on disk, if it is.
      Path: string option
      /// The project directory the script belongs to, if any, and its settings.
      Project: string option
      Settings: Project.Settings option
      /// The `.tambour` the project directory was unpacked from, if it was: written back from there.
      Bundle: string option
      /// Where a workspace not saved yet keeps the prelude of its tables, for the language
      /// service and the worker to find beside its script as they would in a saved one.
      Draft: string
      /// The script as last read or written, to tell what is unsaved, and our own writes from
      /// someone else's.
      Saved: string
      /// Where the export being made goes.
      Exporting: string option
      /// The project's tables, and the files they are kept in.
      Tables: Tambour.Data.Prelude.Source list
      /// The tables as last read or written, to tell what is unsaved.
      SavedTables: Map<string, Tambour.Data.Table>
      /// The tables' files when the project was opened or last saved, so a table removed since
      /// has its file removed on the next save.
      TableFiles: string list
      /// The tab on the right: the figure's, then one per table.
      Tab: int
      /// The column whose header is being edited, by table and place; a new column as -1 - the
      /// place it goes.
      Header: (string * int) option
      /// The column whose uncertainty is being declared, by table and place.
      Declaring: (string * int) option
      /// The columns selected in a table's grid.
      TableSelection: (string * int list) option
      /// A figure to show once a run binds it, as one just written for the selected columns.
      ShowFigure: string option
      /// A pick on its way to the worker: what the figure plots, and where it was made.
      Picking: (PlottedFields * Rect) option
      /// Rows picked in the figure, by table, marked in its grid; and their points in the figure.
      Marked: (string * Set<int>) option
      Marks: Point[]
      /// The theme chosen in View → Theme, and the look the window is drawn in by it.
      Theme: Preferences.Theme
      Look: Palette.Look
      /// Where the caret is, for the status bar.
      Caret: int * int
      /// Where the divider between the script and the right side is, as a fraction of the width.
      Split: float
      /// The panel under the script: whether it is open, its tab (problems, output), its height.
      BottomOpen: bool
      BottomTab: int
      Bottom: float
      /// Whether the figure's actions are shown.
      ActionsOpen: bool
      /// Every figure each run drew, newest first, and whether the list is shown beside the figure.
      Gallery: Gallery.Gallery
      FiguresOpen: bool
      /// Whether the figure's side is shown, or collapsed to the stripe at the window's right.
      FigureOpen: bool
      /// Whether the figure's side is in a window of its own rather than at the window's right.
      FigureWindow: bool
      /// The figure pane's size as it last said it, the workspace's: given to a script's workers
      /// when the script comes to the front, as the pane says it again only when it changes.
      PaneSize: LiveInput option
      /// Whether the menus are a bar of their own rather than behind ☰.
      MenuBar: bool
      /// Whether an earlier run's picture is fitted to the pane rather than drawn at its own size.
      FitImage: bool
      /// Find action: what is typed while it is open, and the match chosen among those shown.
      Finding: string option
      FoundIndex: int
      /// How each table's columns are shown in its grid, by table name.
      Layouts: Map<string, GridLayout>
      /// Whether the right side takes the whole window.
      FullView: bool
      /// The scripts and projects opened, most recent first, as the window keeps them.
      Recent: string list
      /// The project's scripts on disk, as the file list shows them, and whether it is shown.
      Files: string list
      FilesOpen: bool
      /// The scripts open in the window's tabs, and whether each has unsaved work.
      OpenTabs: Map<string, bool>
      /// The sources go to definition opened, in the tabs above the script after its own.
      Sources: Opened list
      /// The tab above the script shown: 0 the script's own, then each source's.
      Shown: int
      /// Where go to definition left from, the latest first.
      Back: Place list
      /// A place to move the source shown to, with a serial as `GoTo` has.
      SourceGoTo: (int * int * int) option }

type Msg =
    /// Brings an open script of the workspace to the front, reading it first if it was not open.
    | Activate of path: string
    /// Closes an open script of the workspace that is not the one in front.
    | CloseScript of path: string
    /// Closes a table's tab; the table stays the workspace's.
    | CloseTable of string
    /// Moves an open script's tab by so many places.
    | MoveScript of path: string * by: int
    /// Moves an open script's tab to where another's is, as a drag lets it go there.
    | MoveScriptTo of path: string * target: string
    /// Closes a script put aside, its changes saved first or dropped as answered.
    | CloseScriptAs of path: string * Unsaved
    /// A new script of the workspace, by the name asked for.
    | NewScriptNamed of string
    /// A script of the workspace moved to another name on disk.
    | ScriptMoved of before: string * after: string
    /// Scripts of the workspace deleted on disk: closed without asking, as there is nothing left
    /// to save them to.
    | ScriptsDeleted of string list
    /// What a script's workers said, by which workers they are.
    | FromWorkers of workers: Guid * Reply
    /// A message about a script that may not be the one in front: applied to it where it is.
    | ForScript of path: string * Msg
    | Edited of History.TextEdit * string
    | Undo
    | Redo
    | Run
    | Cancel
    | Replied of Reply
    | Select of int
    | Input of LiveInput
    | SetControl of index: int * value: float
    | TogglePlay of int
    | Tick of seconds: float
    | Problems of Diagnostic[]
    | GoTo of line: int * column: int
    /// Where go to definition found a name defined.
    | Define of Defined
    /// Shows a tab above the script: 0 its own, then each source's.
    | ShowSource of int
    | CloseSource of int
    /// Back to where the last go to definition left from.
    | GoBack
    | ActionsLoaded of script: string * ActionsFor
    | Typed of field: string * text: string
    | Act of ActionSpec
    | Acted of Acted
    /// A fix of Marey's made in the editor: its title, and the script after it.
    | Fixed of title: string * text: string
    | OpenPath of string
    | ChooseOpen of folder: bool
    | Save
    | SaveAs of string
    | DiskChanged
    | ChooseExport
    | ExportTo of path: string * format: string * width: float * height: float
    /// A picker closed without a choice.
    | Dismissed
    | SelectTab of int
    | TableEdited of Tambour.Data.TableEdit list
    /// A column's header form opened: a column there is, or a new one at -1 - its place.
    | EditHeader of table: string * column: int
    | ApplyHeader
    | CloseHeader
    /// The form for a float column's uncertainty, opened, applied and closed.
    | DeclareUncertainty of table: string * column: int
    | ApplyUncertainty
    | CloseUncertainty
    | NewTable
    | ChooseImport
    | Import of string
    | RemoveTable of string
    /// A table renamed: its new name asked for, then whether the script's uses follow, then done.
    | RenameTable of string
    | RenameTableTo of table: string * name: string
    | RenameTableNow of table: string * name: string * uses: bool
    | DuplicateTable of string
    /// The shown table renamed or duplicated, from the Table menu.
    | RenameShownTable
    | DuplicateShownTable
    /// Asks for a table of another tab, to copy into this workspace.
    | ChooseCopyTable
    | CopyTable of Tambour.Data.Table option
    /// The project's text settings changed in Preferences: kept in its project file.
    | SetSkia of Tambour.Protocol.SkiaSettings
    | TableSelected of table: string * columns: int list
    | PlotSelected
    | Pick of Rect
    | PickFor of PlottedFields * Rect
    | ChooseTheme of Preferences.Theme
    | LookChanged of Palette.Look
    | Caret of line: int * column: int
    | ToggleBottom
    | ShowBottom of tab: int
    /// To where the script binds a value, from the variables tab.
    | GoToBinding of name: string
    /// A value its library shows, through RichDisplay, shown on the figure's side, by its name.
    | ShowValue of name: string
    /// A tab of the panel under the script shown, or the panel hidden where that tab is shown
    /// already, as PyCharm's tool windows toggle.
    | ToggleBottomTab of tab: int
    | ToggleActions
    | ToggleFullView
    | OpenPreferences
    /// The preferences changed: drawn again with them (the menus' shortcuts).
    | PreferencesChanged
    /// A table's grid laid its columns out anew.
    | LaidOut of table: string * GridLayout
    /// A divider dragged: where the script's side ends, as a fraction, and the bottom panel's height.
    | Resized of split: float * bottom: float
    /// A grid command from the Table menu or its key, for the table shown.
    | Grid of GridCommand.Kind
    /// An editor command from the Edit menu or its key, at the editor's caret.
    | AtCaret of EditorCommand
    | About
    | Quit
    | NewScript
    /// A new, empty workspace in a window tab of its own.
    | NewWorkspace
    /// A script or a project directory, opened in a tab of its own.
    | OpenTab of string
    | ChooseSaveAs
    | SaveAll
    | CloseProject
    | ForgetRecent of missingOnly: bool
    | RecentChanged of string list
    /// The project directory's scripts read again.
    | FilesChanged
    | ToggleFiles
    | TabsChanged of Map<string, bool>
    | RenameFile of string
    | RenameTo of path: string * name: string
    | DuplicateFile of string
    | DeleteFile of string
    | DeleteNow of string list
    | RevealFile of string
    /// The shown script's file: renamed, duplicated, deleted or revealed, from the File menu.
    | RenameScript
    | DuplicateScript
    | DeleteScript
    | RevealScript
    /// The workspace written out as a plain folder, into a new one under the folder chosen.
    | ChooseExportFolder
    | ExportFolder of parent: string
    /// This workspace's script was moved to a new path.
    | Renamed of string
    | CloseTab
    | CycleTab of int
    | DetachTab
    /// Something to tell, shown where a GUI action's outcome is.
    | Note of string
    | Failed of exn
    /// A figure of the last run drawn as a picture for the figure list.
    | Snapshotted of Gallery.Entry
    /// An entry of the figure list shown: the worker's figure for one of the last run, its
    /// picture for an earlier one.
    | ShowEntry of int
    /// The entry before (-1) or after (1) the one shown.
    | StepEntry of int
    /// An entry taken off the list: one by id, or the one shown.
    | DeleteEntry of int option
    | ClearEntries
    /// The figure list's history: every run's figures, or only the last run of the script in front.
    | ToggleHistory
    /// The figure's side shown, or collapsed to its stripe.
    | ToggleFigure
    /// The figure's side into a window of its own, or back.
    | ToggleFigureWindow
    /// The window holding the workspace says where the figure's side is: in its own window or not.
    | FigureWindowSet of bool
    /// A figure's picture saved or copied: one by id, or the one shown as it is drawn now.
    | SaveImage of int option
    | SaveImageTo of path: string * png: byte[]
    /// Every entry's picture written into a folder, as PyCharm's Save All Plots does.
    | SaveAllImages
    | SaveAllImagesTo of folder: string
    | CopyImage of int option
    | ToggleFigures
    | ToggleMenuBar
    | SetFit of bool
    /// Find action: opened, typed into, a match chosen by a step, the chosen one done, closed.
    | FindAction
    | FindTyped of string
    | FindStep of step: int * shown: int
    /// A match done: its message, or none where it cannot be done now, and its name.
    | FindRun of Msg option * name: string
    | FindClose
    /// The workspace disposed: its loop stops and its subscriptions with it, so a closed tab no
    /// longer watches its file or the preferences.
    | Ended

/// The bottom panel's height where a project has none.
let defaultBottom = 170.0

/// The user's preferences, or the defaults where they are kept nowhere (a test's run).
let private preferences () =
    match App.SettingsDirectory with
    | null -> Preferences.defaults
    | dir -> Preferences.read dir

/// Which panes are open, kept for the next tab and the next start.
let private keepPanes (model: Model) =
    match App.SettingsDirectory with
    | null -> ()
    | dir ->
        try
            Preferences.write dir { Preferences.read dir with FilesOpen = model.FilesOpen; BottomOpen = model.BottomOpen; ActionsOpen = model.ActionsOpen; FiguresOpen = model.FiguresOpen; FigureOpen = model.FigureOpen; MenuBar = model.MenuBar }
        with _ ->
            ()

let init (workers: LazyWorkers) (script: string) () : Model * Cmd<Msg> =
    let panes = preferences ()

    { Script = script
      Workers = workers
      Order = []
      Parked = Map.empty
      ClosedTables = Set.empty
      Figures = [||]
      Selected = -1
      Picture = null
      Readout = None
      Controls = [||]
      Playing = Set.empty
      Output = ""
      Variables = [||]
      Displays = [||]
      Displaying = None
      Diagnostics = [||]
      Problems = [||]
      GoTo = None
      Actions = [||]
      Columns = [||]
      Inputs = Map.empty
      Running = false
      Status = "starting a worker…"
      ActionNote = ""
      History = History.empty
      Path = None
      Project = None
      Bundle = None
      Draft = Bundle.draft ()
      Settings = None
      Saved = script
      Exporting = None
      Tables = []
      SavedTables = Map.empty
      TableFiles = []
      Tab = 0
      Header = None
      Declaring = None
      TableSelection = None
      ShowFigure = None
      Picking = None
      Marked = None
      Marks = [||]
      Theme = App.Theme
      Look = Palette.light
      Caret = (1, 1)
      Split = 0.5
      BottomOpen = panes.BottomOpen
      BottomTab = 0
      Bottom = defaultBottom
      ActionsOpen = panes.ActionsOpen
      Gallery = Gallery.empty
      FiguresOpen = panes.FiguresOpen
      FigureOpen = panes.FigureOpen
      FigureWindow = false
      PaneSize = None
      MenuBar = panes.MenuBar
      FitImage = true
      Finding = None
      FoundIndex = 0
      Layouts = Map.empty
      FullView = false
      Recent = []
      Files = []
      FilesOpen = panes.FilesOpen
      OpenTabs = Map.empty
      Sources = []
      Shown = 0
      Back = []
      SourceGoTo = None },
    Cmd.none

/// The script's name, as its tab and the window's title show it.
let scriptName (model: Model) = model.Path |> Option.map Path.GetFileName |> Option.defaultValue "untitled"

/// What is the front script's own, put aside.
let park (model: Model) : Parked =
    { Script = model.Script
      Path = model.Path
      Saved = model.Saved
      History = model.History
      Workers = model.Workers
      Figures = model.Figures
      Selected = model.Selected
      Picture = model.Picture
      Readout = model.Readout
      Controls = model.Controls
      Playing = model.Playing
      Output = model.Output
      Variables = model.Variables
      Displays = model.Displays
      Displaying = model.Displaying
      Diagnostics = model.Diagnostics
      Problems = model.Problems
      Actions = model.Actions
      Columns = model.Columns
      Inputs = model.Inputs
      Running = model.Running
      ActionNote = model.ActionNote
      ShowFigure = model.ShowFigure
      Caret = model.Caret
      Sources = model.Sources
      Shown = model.Shown
      Back = model.Back }

/// A script put aside, in front again; the workspace's own state as it is.
let unpark (p: Parked) (model: Model) : Model =
    { model with
        Script = p.Script
        Path = p.Path
        Saved = p.Saved
        History = p.History
        Workers = p.Workers
        Figures = p.Figures
        Selected = p.Selected
        Picture = p.Picture
        Readout = p.Readout
        Controls = p.Controls
        Playing = p.Playing
        Output = p.Output
        Variables = p.Variables
        Displays = p.Displays
        Displaying = p.Displaying
        Diagnostics = p.Diagnostics
        Problems = p.Problems
        GoTo = Some((match model.GoTo with Some(s, _, _) -> s + 1 | None -> 0), fst p.Caret, snd p.Caret)
        Actions = p.Actions
        Columns = p.Columns
        Inputs = p.Inputs
        Running = p.Running
        ActionNote = p.ActionNote
        ShowFigure = p.ShowFigure
        Caret = p.Caret
        Sources = p.Sources
        Shown = p.Shown
        Back = p.Back
        SourceGoTo = None
        Marks = [||]
        Picking = None
        Gallery = { model.Gallery with Viewing = None } }

/// A script of the workspace read from its file, as it is when first opened beside the others.
let fresh (workers: LazyWorkers) (path: string) (text: string) : Parked =
    { Script = text
      Path = Some path
      Saved = text
      History = History.empty
      Workers = workers
      Figures = [||]
      Selected = -1
      Picture = null
      Readout = None
      Controls = [||]
      Playing = Set.empty
      Output = ""
      Variables = [||]
      Displays = [||]
      Displaying = None
      Diagnostics = [||]
      Problems = [||]
      Actions = [||]
      Columns = [||]
      Inputs = Map.empty
      Running = false
      ActionNote = ""
      ShowFigure = None
      Caret = (1, 1)
      Sources = []
      Shown = 0
      Back = [] }

/// The scripts open in the workspace in tab order, the front one among them.
let openScripts (model: Model) : string list =
    match model.Path with
    | Some p when not (List.contains p model.Order) -> model.Order @ [ p ]
    | _ -> model.Order

/// The window's scaling, for pictures drawn as sharp as the pane draws.
let private scalingOf (env: Env) =
    match TopLevel.GetTopLevel env.Host with
    | null -> 1.0
    | top -> top.RenderScaling

/// A figure's picture and a file name for it: an entry's as it first drew, or with none named, the
/// one on screen as it is drawn now (the live figure zoomed or panned as the reader left it).
let private imageOf (env: Env) (model: Model) (id: int option) : (string * byte[]) option =
    let id = id |> Option.orElse model.Gallery.Viewing

    match id |> Option.bind (fun id -> Gallery.tryFind id model.Gallery) with
    | Some e when not (Gallery.isLive model.Gallery e && e.Script = scriptName model && e.Figure = model.Selected && not (isNull model.Picture)) -> Some(Gallery.fileName e, e.Png)
    | _ when isNull model.Picture -> None
    | _ ->
        let name =
            match Array.tryItem model.Selected model.Figures with
            | Some f ->
                Gallery.fileName
                    { Id = 0
                      Run = 0
                      Figure = model.Selected
                      Name = f.Name
                      Script = scriptName model
                      At = DateTime.Now
                      Width = 0.0
                      Height = 0.0
                      Png = [||] }
            | None -> "figure.png"

        Some(name, Gallery.render (scalingOf env) model.Picture.Extent model.Picture.Node)

let private send (model: Model) (request: Request) : Cmd<Msg> =
    let workers = model.Workers
    let go (r: Request) : Task<unit> =
        task { do! workers.SendAsync r }

    Cmd.OfTask.attempt go request Failed

/// The workers a change to the tables goes to: the front script's, and those of the others that
/// are running now; one not running is given the tables as it starts.
let private tablesTo (model: Model) =
    model.Workers :: [ for p in model.Parked.Values do if p.Workers.Live then p.Workers ]

/// The figure on screen, by the name the worker gave it, when it is one the actions can edit.
let private editable (model: Model) =
    match Array.tryItem model.Selected model.Figures with
    | Some f when f.Controls = 0 -> Some f.Name
    | _ -> None

/// Asks what the actions would do to the figure on screen.
let private loadActions (env: Env) (model: Model) : Cmd<Msg> =
    match editable model with
    | Some name ->
        let script = model.Script
        Cmd.OfTask.either (fun () -> env.Language.ActionsAsync(script, null, name)) () (fun a -> ActionsLoaded(script, a)) Failed
    | None -> Cmd.none

let private appendOutput (model: Model) (text: string) =
    let all = model.Output + text
    if all.Length > MaxOutput then all.Substring(all.Length - MaxOutput) else all

let private diagnosticLine (d: Diagnostic) =
    if Evaluation.isRuntime d then
        // Met while the script ran: at its line where the stack trace led back to one.
        if d.StartLine > 0 then $"{d.StartLine} runtime error: {d.Message}" else $"runtime error: {d.Message}"
    else
        $"{d.StartLine}:{d.StartColumn + 1} {d.Severity} {d.Code}: {d.Message}"

/// The Problems panel's list: what the language service finds in the script as it is typed, then
/// what its last run met while it ran, which goes when a run no longer meets it.
let problemsOf (model: Model) : Diagnostic[] =
    Array.append model.Problems (model.Diagnostics |> Array.filter Evaluation.isRuntime)

/// The export formats, and what their files are called.
let exportFormats = [| "png"; "pdf"; "svg" |]

let private pickOpen (window: TopLevel) (folder: bool) : Task<string option> =
    task {
        if folder then
            let! picked = window.StorageProvider.OpenFolderPickerAsync(FolderPickerOpenOptions(Title = "Open a project folder"))
            return picked |> Seq.tryHead |> Option.bind (fun f -> Option.ofObj (f.TryGetLocalPath()))
        else
            let both = FilePickerFileType("Workspaces and scripts", Patterns = [| "*" + Bundle.Extension; "*.fsx" |])
            let bundles = FilePickerFileType("Tambour workspaces", Patterns = [| "*" + Bundle.Extension |])
            let scripts = FilePickerFileType("F# scripts", Patterns = [| "*.fsx" |])

            let! picked =
                window.StorageProvider.OpenFilePickerAsync(FilePickerOpenOptions(Title = "Open a workspace or a script", FileTypeFilter = [| both; bundles; scripts |]))
            return picked |> Seq.tryHead |> Option.bind (fun f -> Option.ofObj (f.TryGetLocalPath()))
    }

let private pickSave (window: TopLevel) (title: string) (name: string) (extension: string) : Task<string option> =
    task {
        let! picked =
            window.StorageProvider.SaveFilePickerAsync(
                FilePickerSaveOptions(Title = title, SuggestedFileName = name, DefaultExtension = extension, ShowOverwritePrompt = true)
            )

        return Option.ofObj picked |> Option.bind (fun f -> Option.ofObj (f.TryGetLocalPath()))
    }

/// Where an export goes, with PNG, PDF and SVG to choose from, the default first: the format is
/// the chosen file's.
let private pickExport (window: TopLevel) (name: string) (format: string) : Task<string option> =
    task {
        let kind (f: string) = FilePickerFileType(f.ToUpperInvariant(), Patterns = [| "*." + f |])
        let kinds = format :: (List.ofArray exportFormats |> List.filter ((<>) format)) |> List.map kind

        let! picked =
            window.StorageProvider.SaveFilePickerAsync(
                FilePickerSaveOptions(Title = "Export the figure", SuggestedFileName = name, DefaultExtension = format, FileTypeChoices = kinds, ShowOverwritePrompt = true)
            )

        return Option.ofObj picked |> Option.bind (fun f -> Option.ofObj (f.TryGetLocalPath()))
    }

/// The format an export's file asks for by its extension, or the default where it names none.
let exportFormatOf (path: string) (fallback: string) =
    let ext = Path.GetExtension(path).TrimStart('.').ToLowerInvariant()
    if Array.contains ext exportFormats then ext else fallback

/// The project's text settings, or the app's.
let private skiaOf (model: Model) =
    match model.Settings with
    | Some s -> s.Skia
    | None -> (Project.defaults "").Skia

/// Save as into `dir`, a new workspace's directory: the script in front there named `name`, and the
/// workspace's other files copied there from its own directory, every path into that one moved with
/// them, so that the save which follows writes each script's unsaved work into the new workspace.
/// The other scripts keep their names, and the one in front keeps its own where `name` is another's.
/// Of a `.tambour`, all it holds is copied; of a directory on disk, its scripts, tables and
/// settings, not whatever else sits beside them.
let private carryTo (dir: string) (name: string) (model: Model) : Model =
    match model.Project with
    | Some old when Path.GetFullPath old <> Path.GetFullPath dir ->
        let old = Path.TrimEndingDirectorySeparator(Path.GetFullPath old)
        let inOld (p: string) = Path.GetDirectoryName(Path.GetFullPath p) = old
        let front = model.Path |> Option.filter inOld |> Option.map Path.GetFileName

        let files =
            if model.Bundle.IsSome then
                Bundle.contents old
            else
                [| yield! Project.scripts old

                   for f in [ Project.WorkspaceFile; Project.FileName; Bundle.Thumbnail ] do
                       if File.Exists(Path.Combine(old, f)) then f

                   let tables = Path.Combine(old, Project.TablesDirectory)

                   if Directory.Exists tables then
                       for f in Directory.GetFiles(tables, "*", SearchOption.AllDirectories) do
                           Path.GetRelativePath(old, f) |]
            |> Array.filter (fun f -> Some f <> front)

        let frontName = if Array.contains name files then front else Some name

        for f in files do
            let target = Path.Combine(dir, f)
            Directory.CreateDirectory(Path.GetDirectoryName target) |> ignore
            File.Copy(Path.Combine(old, f), target, true)

        let move (p: string) =
            if not (inOld p) then p
            elif Some(Path.GetFileName p) = front then Path.Combine(dir, Option.get frontName)
            else Path.Combine(dir, Path.GetFileName p)

        { model with
            Path = (if front.IsSome then model.Path |> Option.map move else Some(Path.Combine(dir, name)))
            Order = model.Order |> List.map move
            Parked = model.Parked |> Seq.map (fun (KeyValue(k, p)) -> move k, { p with Path = p.Path |> Option.map move }) |> Map.ofSeq
            Back = model.Back |> List.map (fun b -> { b with File = b.File |> Option.map move })
            Project = Some dir }
    | _ -> { model with Path = Some(Path.Combine(dir, name)); Project = Some dir }

let private writeProject (model: Model) =
    match model.Project, model.Path with
    | Some dir, Some path when Path.GetDirectoryName path = dir ->
        let settings = model.Settings |> Option.defaultValue (Project.defaults (Path.GetFileName path))
        Project.write
            dir
            { settings with
                Script = Path.GetFileName path
                Open = openScripts model |> List.filter (fun p -> Path.GetDirectoryName p = dir) |> List.map Path.GetFileName |> Array.ofList
                Closed = model.ClosedTables |> Set.filter (fun n -> model.Tables |> List.exists (fun t -> t.Table.Name = n)) |> Array.ofSeq
                Marey = Project.mareyVersion
                Split = model.Split
                Bottom = model.Bottom
                Columns =
                    [| for KeyValue(name, l) in model.Layouts ->
                           { Table = name
                             Widths = [| for KeyValue(c, w) in l.Widths -> { Column = c; Width = w } |]
                             Hidden = Array.ofSeq l.Hidden
                             Collapsed = Array.ofSeq l.Collapsed } : Project.TableColumns |]
                // As the tables were saved: a declaration not saved yet waits for its table's file.
                Uncertainty = Project.uncertaintiesOf model.SavedTables.Values }
    | _ -> ()

/// A declaration from the uncertainty form's fields: each part none, or stated with its spread,
/// its value (or each row's own, in `u(name)`) and its source; or why it is not one.
let private declarationOf (inputs: Map<string, string>) : Result<Tambour.Data.Uncertainty option, string> =
    let field f = inputs.TryFind f |> Option.defaultValue ""
    let invariant = Globalization.CultureInfo.InvariantCulture

    let number (what: string) (text: string) =
        match Double.TryParse(text.Trim(), Globalization.NumberStyles.Float, invariant) with
        | true, v when v >= 0.0 && Double.IsFinite v -> Ok v
        | _ -> Error $"{what} is a number, zero or more, and this is \"{text}\""

    let part (prefix: string) (what: string) : Result<Tambour.Data.Part option, string> =
        match field prefix with
        | "none" | "" -> Ok None
        | kind ->
            let spread =
                match field (prefix + " spread") with
                | "rectangular" -> Ok Tambour.Data.Spread.Rectangular
                | "triangular" -> Ok Tambour.Data.Spread.Triangular
                | "resolution" -> Ok Tambour.Data.Spread.Resolution
                | "expanded" ->
                    number $"{what}'s coverage factor k" (field (prefix + " k"))
                    |> Result.bind (fun k -> if k > 0.0 then Ok(Tambour.Data.Spread.Expanded k) else Error "a coverage factor k is more than zero")
                | _ -> Ok Tambour.Data.Spread.Standard

            let value = if kind = "column" then Ok nan else number $"{what}'s value" (field (prefix + " value"))

            match spread, value with
            | Error why, _
            | _, Error why -> Error why
            | Ok spread, Ok value -> Ok(Some { Tambour.Data.Part.Spread = spread; Value = value; Source = (field (prefix + " source")).Trim() })

    let dof =
        match (field "u dof").Trim() with
        | "" | "∞" | "inf" -> Ok infinity
        | text ->
            match Double.TryParse(text, Globalization.NumberStyles.Float, invariant) with
            | true, v when v > 0.0 -> Ok v
            | _ -> Error $"degrees of freedom are a number more than zero, or blank for infinitely many, and this is \"{text}\""

    match part "u own" "each reading's own", part "u shared" "the shared part", dof with
    | Error why, _, _
    | _, Error why, _
    | _, _, Error why -> Error why
    | Ok None, Ok None, _ -> Ok None
    | Ok own, Ok shared, Ok dof ->
        let declared: Tambour.Data.Uncertainty = { PerReading = own; Shared = shared; Dof = dof }
        Ok(Some declared)

/// The tables by name, as the history holds them.
let private tablesOf (model: Model) =
    model.Tables |> List.map (fun s -> s.Table.Name, s.Table) |> Map.ofList

/// The model with the tables the history gives: a table keeps its file, a new one is kept as CSV
/// until it is saved, and a removed one goes.
let private withTables (model: Model) (tables: Map<string, Tambour.Data.Table>) =
    let names = model.Tables |> List.map (fun s -> s.Table.Name) |> Set.ofList

    // A table renamed is the same columns under a name that was not there: it keeps its place, and
    // its file is named so on the next save.
    let renamed (s: Tambour.Data.Prelude.Source) =
        tables
        |> Map.tryPick (fun name t ->
            if not (names.Contains name) && obj.ReferenceEquals(t.Columns, s.Table.Columns) then
                let slash = s.File.LastIndexOf '/'
                Some { s with Table = t; File = s.File.Substring(0, slash + 1) + name + Path.GetExtension s.File }
            else
                None)

    let kept =
        model.Tables
        |> List.choose (fun s ->
            match tables.TryFind s.Table.Name with
            | Some t -> Some { s with Table = t }
            | None -> renamed s)

    let added =
        tables
        |> Map.toList
        |> List.filter (fun (name, _) -> not (kept |> List.exists (fun s -> s.Table.Name = name)))
        |> List.map (fun (name, t) -> { Tambour.Data.Prelude.Table = t; Tambour.Data.Prelude.File = name + ".csv" })

    // A renamed table's column layout goes with it to the new name.
    let layouts =
        model.Tables
        |> List.fold
            (fun (m: Map<string, GridLayout>) s ->
                match tables.ContainsKey s.Table.Name, m.TryFind s.Table.Name, renamed s with
                | false, Some l, Some r -> m.Remove(s.Table.Name).Add(r.Table.Name, l)
                | _ -> m)
            model.Layouts

    { model with Tables = kept @ added; Layouts = layouts }

/// The model and what follows once the script and the tables are `state`: a table that changed
/// is sent to the worker, the prelude is written again when the columns changed, and the figure
/// runs again.
/// Where the script is for the language service and the worker: on disk, or in the draft
/// directory of a workspace not saved yet, beside its tables' prelude.
let private scriptPath (model: Model) =
    match model.Path, model.Project with
    | Some path, _ -> path
    | None, Some dir -> Path.Combine(dir, "untitled.fsx")
    | None, None -> Path.Combine(model.Draft, "untitled.fsx")

let private toState (model: Model) (state: History.State) (schema: bool) : Model * Cmd<Msg> =
    let before = tablesOf model
    let next = withTables { model with Script = state.Script } state.Tables

    let changed =
        next.Tables
        |> List.filter (fun s ->
            match before.TryFind s.Table.Name with
            | Some t -> not (obj.ReferenceEquals(t, s.Table))
            | None -> true)

    if schema then
        match next.Project with
        | Some dir -> Tables.writePrelude dir next.Tables |> ignore
        | None ->
            Directory.CreateDirectory next.Draft |> ignore
            Tables.writePrelude next.Draft next.Tables |> ignore

    if not (obj.ReferenceEquals(next.Layouts, model.Layouts)) then writeProject next

    next,
    Cmd.OfTask.either
        (fun () ->
            task {
                for w in tablesTo next do
                    for s in changed do
                        do! w.SendAsync(Tables.request s.Table)
            })
        ()
        (fun () -> Run)
        Failed

/// A column's values read as another type, through their text: a float that does not read is
/// missing, any value reads as a string, and an int, bool or date that does not read is refused.
let private retype (values: Tambour.Data.Values) (kind: string) : Result<Tambour.Data.Values, string> =
    if values.Kind = kind then
        Ok values
    else
        let read =
            [| for i in 0 .. values.Length - 1 ->
                   match CellText.parse kind (CellText.exact values i), kind with
                   | Ok v, _ -> Ok v
                   | Error _, "float" -> Ok(Tambour.Data.Floats [| nan |])
                   | Error why, _ -> Error $"row {i + 1}: {why}" |]

        match read |> Array.tryPick (function Error e -> Some e | Ok _ -> None) with
        | Some why -> Error why
        | None ->
            Ok(
                read
                |> Array.fold
                    (fun (acc: Tambour.Data.Values) r ->
                        match r with
                        | Ok v -> Tambour.Data.Values.insert acc.Length v acc
                        | Error _ -> acc)
                    (Tambour.Data.Values.blank kind 0)
            )

/// A name no table has yet: `stem`, or `stem2`, `stem3`, ….
let private freshName (model: Model) (stem: string) =
    let taken = model.Tables |> List.map (fun s -> s.Table.Name) |> Set.ofList
    Seq.initInfinite (fun i -> if i = 0 then stem else $"{stem}{i + 1}") |> Seq.find (taken.Contains >> not)

/// The tables saved: each to `<name>.csv`, or `<name>.arrow` above Arrow's threshold, in
/// `tables/` in a workspace; a file of a table that moved between the two or was removed taken
/// away, and the prelude written again.
let private saveTables (model: Model) =
    match model.Project with
    | None -> model
    | Some dir ->
        let saved =
            model.Tables
            |> List.map (fun s ->
                let file = Project.tableFile dir (s.Table.Name + (if s.Table.Rows > Tambour.Data.Arrow.Threshold then ".arrow" else ".csv"))
                let path = Path.Combine(dir, file)
                Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore

                if file.EndsWith ".arrow" then Tambour.Data.Arrow.writeFile path s.Table
                else Tambour.Data.Csv.writeFile path s.Table

                if s.File <> file && File.Exists(Path.Combine(dir, s.File)) then File.Delete(Path.Combine(dir, s.File))
                { s with File = file })

        let files = saved |> List.map (fun s -> s.File)

        for gone in model.TableFiles |> List.filter (fun f -> not (List.contains f files)) do
            let path = Path.Combine(dir, gone)
            if File.Exists path then File.Delete path

        if not saved.IsEmpty then Tables.writePrelude dir saved |> ignore

        { model with
            Tables = saved
            SavedTables = saved |> List.map (fun s -> s.Table.Name, s.Table) |> Map.ofList
            TableFiles = files }

/// The figure shown, kept in a bundle as its thumbnail for the recent list and a file manager: as
/// the export draws it, on its own background, at most 512 px wide, drawn here rather than by a
/// worker.
let private writeThumbnail (dir: string) (picture: Picture) =
    let png = Marey.SkiaBackend.renderPng picture.Extent picture.Node
    File.WriteAllBytes(Path.Combine(dir, Bundle.Thumbnail), Bundle.thumbnailOf png)

/// Makes changes to the project's scripts on disk, or with `back` takes them back, the last first: a
/// move made the other way, a copy deleted while it is as it was made. Stops at the first that
/// cannot be made, before making it. A moved script's settings and tab follow it.
let private changeFiles (env: Env) (model: Model) (back: bool) (edits: History.FileEdit list) : Result<unit, string> =
    let move (source: string) (target: string) =
        if File.Exists target then failwith $"{Path.GetFileName target} is there already"
        File.Move(source, target)

        // The project's settings name the open script by its file.
        let dir = Path.GetDirectoryName source

        match Project.read dir with
        | Some s when s.Script = Path.GetFileName source -> Project.write dir { s with Script = Path.GetFileName target }
        | _ -> ()

        env.Tabs.Renamed source target

    try
        for e in (if back then List.rev edits else edits) do
            match e with
            | History.Moved(source, target) -> if back then move target source else move source target
            | History.Copied(_, target, bytes) when back ->
                if model.OpenTabs.TryFind target = Some true then failwith $"{Path.GetFileName target} has unsaved changes"

                if File.Exists target then
                    if File.ReadAllBytes target <> bytes then failwith $"{Path.GetFileName target} has changed since it was made"
                    File.Delete target

                env.Tabs.Deleted [ target ]
            | History.Copied(_, target, bytes) ->
                if File.Exists target then failwith $"{Path.GetFileName target} is there already"
                File.WriteAllBytes(target, bytes)

        Ok()
    with e ->
        Error e.Message

/// This app's version, as its package names it.
let tambourVersion =
    let assembly = typeof<Env>.Assembly

    match assembly.GetCustomAttributes(typeof<Reflection.AssemblyInformationalVersionAttribute>, false) with
    | [| :? Reflection.AssemblyInformationalVersionAttribute as v |] -> v.InformationalVersion.Split('+').[0]
    | _ -> string (assembly.GetName().Version)

/// Help → About: what this is, which Marey it runs, and where its licences are.
let private aboutWindow (look: Palette.Look) =
    let close = Button(Content = "Close", HorizontalAlignment = HorizontalAlignment.Right, IsDefault = true, IsCancel = true)

    let text =
        TextBlock(
            Text =
                $"Tambour {tambourVersion}\nScripts run on Marey {Project.mareyVersion}.\n\nMPL-2.0. The libraries it carries, and their licences, are listed in THIRD-PARTY-NOTICES.md beside it.",
            TextWrapping = TextWrapping.Wrap,
            Foreground = SolidColorBrush look.Text
        )

    let panel = StackPanel(Spacing = Tokens.Space.s3, Margin = Thickness Tokens.Space.s4)
    panel.Children.Add text
    panel.Children.Add close

    let window =
        Window(Title = "About Tambour", Width = 420.0, SizeToContent = SizeToContent.Height, CanResize = false, Content = panel, WindowStartupLocation = WindowStartupLocation.CenterOwner)

    close.Click.Add(fun _ -> window.Close())
    window

let private tableEdited (edits: Tambour.Data.TableEdit list) (model: Model) : Model * Cmd<Msg> =
    let tables = edits |> List.fold Tambour.Data.TableEdit.apply (tablesOf model)
    let schema = edits |> List.exists Tambour.Data.TableEdit.changesSchema

    toState
        { model with History = History.recordTables edits model.History; ActionNote = "" }
        { Script = model.Script; Tables = tables }
        schema

/// A table added and shown. Its tab is chosen once the table is there: a tab asked for before it
/// is drawn leaves the pane on the figure.
let private addShown (table: Tambour.Data.Table) (model: Model) : Model * Cmd<Msg> =
    let next, cmd = tableEdited [ Tambour.Data.AddTable table ] model

    match next.Tables |> List.tryFindIndex (fun s -> s.Table.Name = table.Name) with
    | Some i -> { next with Tab = i + 1; Header = None }, cmd
    | None -> next, cmd

/// Shows a source in its tab above the script, opening one where none has it, at a line.
let private openSource (model: Model) (file: string) (line: int) (column: int) (make: unit -> Opened) =
    let sources, index =
        match model.Sources |> List.tryFindIndex (fun o -> o.File = file) with
        | Some i -> model.Sources |> List.updateAt i { model.Sources.[i] with Line = line }, i
        | None -> model.Sources @ [ { make () with Line = line } ], model.Sources.Length

    let serial = match model.SourceGoTo with Some(s, _, _) -> s + 1 | None -> 0

    { model with Sources = sources; Shown = index + 1; SourceGoTo = Some(serial, line, column) }, Cmd.none

let rec update (env: Env) (msg: Msg) (model: Model) : Model * Cmd<Msg> =
    match msg with
    | Activate path when model.Path = Some path -> { model with Tab = 0 }, Cmd.none
    | Activate path ->
        match model.Path with
        | None -> model, Cmd.none
        | Some front ->
            let target =
                match model.Parked.TryFind path with
                | Some p -> Some p
                | None when File.Exists path -> Some(fresh (env.NewWorkers()) path (File.ReadAllText path))
                | None -> None

            match target with
            | None -> { model with Status = $"{Path.GetFileName path} is not there" }, Cmd.none
            | Some p ->
                let order = openScripts model
                let order = if List.contains path order then order else order @ [ path ]
                let next = unpark p { model with Order = order; Parked = model.Parked.Add(front, park model).Remove path; Tab = 0 }
                // The open tabs, and which is in front, are kept as a layout is.
                writeProject next
                // Its workers given the pane's size first: they may never have had it, and their
                // figure would be laid out at a default one, or have the size it was when it was
                // put aside.
                let sized =
                    match next.PaneSize with
                    | Some size -> send next (Request.Live size)
                    | None -> Cmd.none

                // A script opened now runs, as opening a workspace runs its script.
                next, Cmd.batch [ sized; (if Array.isEmpty p.Figures && not p.Running && p.Output = "" then Cmd.ofMsg Run else Cmd.none) ]
    | CloseScript path when model.Path = Some path ->
        // The one in front: the one before it, or after, comes to the front, and it then closes.
        let order = openScripts model
        let i = List.findIndex ((=) path) order

        match List.tryItem (i - 1) order |> Option.orElse (List.tryItem (i + 1) order) with
        | Some other ->
            // In one step: should the other not come to the front, this one stays rather than
            // being asked for again and again.
            let next, cmd = update env (Activate other) model

            if next.Path = Some path then next, cmd
            else
                let after, closed = update env (CloseScript path) next
                after, Cmd.batch [ cmd; closed ]
        | None -> model, Cmd.none
    | CloseScript path ->
        match model.Parked.TryFind path with
        | Some p when p.Script <> p.Saved ->
            model, Cmd.OfTask.either (fun () -> env.Tabs.AskUnsaved [ Path.GetFileName path ]) () (fun answer -> CloseScriptAs(path, answer)) Failed
        | _ -> update env (CloseScriptAs(path, Discard)) model
    | CloseScriptAs(_, Keep) -> model, Cmd.none
    | CloseScriptAs(path, answer) ->
        match model.Parked.TryFind path with
        | Some p ->
            try
                if answer = SaveIt && p.Script <> p.Saved then
                    File.WriteAllText(path, p.Script)
                    model.Bundle |> Option.iter (Bundle.sync >> ignore)

                (p.Workers :> IDisposable).Dispose()
                let next = { model with Parked = model.Parked.Remove path; Order = model.Order |> List.filter ((<>) path) }
                writeProject next
                next, Cmd.none
            with e ->
                { model with Status = $"not saved: {e.Message}" }, Cmd.none
        | None -> { model with Order = model.Order |> List.filter ((<>) path) }, Cmd.none
    | ScriptMoved(before, after) ->
        let at p = if p = before then after else p

        { model with
            Order = model.Order |> List.map at
            Parked =
                match model.Parked.TryFind before with
                | Some p -> model.Parked.Remove(before).Add(after, { p with Path = Some after })
                | None -> model.Parked },
        Cmd.ofMsg FilesChanged
    | ScriptsDeleted files ->
        let gone p = List.contains p files

        for KeyValue(path, p) in model.Parked do
            if gone path then (p.Workers :> IDisposable).Dispose()

        let model = { model with Parked = model.Parked |> Map.filter (fun p _ -> not (gone p)); Order = model.Order |> List.filter (gone >> not) }

        match model.Path with
        | Some front when gone front ->
            // Another comes to the front; the deleted one's text goes with it.
            match openScripts model |> List.filter ((<>) front) with
            | other :: _ ->
                let next, cmd = update env (Activate other) model
                let dropped = next.Parked.TryFind front
                dropped |> Option.iter (fun p -> (p.Workers :> IDisposable).Dispose())
                { next with Parked = next.Parked.Remove front; Order = next.Order |> List.filter ((<>) front) }, Cmd.batch [ cmd; Cmd.ofMsg FilesChanged ]
            | [] -> model, Cmd.ofMsg FilesChanged
        | _ -> model, Cmd.ofMsg FilesChanged
    | NewScriptNamed name ->
        match model.Project with
        | Some dir ->
            let name = (if name.EndsWith ".fsx" then name.Substring(0, name.Length - 4) else name).Trim()
            let target = Path.Combine(dir, name + ".fsx")

            if name = "" || name.IndexOfAny(Path.GetInvalidFileNameChars()) >= 0 || name + ".fsx" = Tambour.Data.Prelude.FileName then
                { model with Status = $"no script made: {name} is not a script's name" }, Cmd.none
            elif File.Exists target then
                { model with Status = $"no script made: {Path.GetFileName target} is there already" }, Cmd.none
            else
                try
                    File.WriteAllText(target, "")
                    model.Bundle |> Option.iter (Bundle.sync >> ignore)
                    let next, cmd = update env (Activate target) model
                    { next with Status = $"made {Path.GetFileName target}" }, Cmd.batch [ cmd; Cmd.ofMsg FilesChanged ]
                with e ->
                    { model with Status = $"no script made: {e.Message}" }, Cmd.none
        | None -> model, Cmd.none
    | FromWorkers(id, reply) when id = model.Workers.Id -> update env (Replied reply) model
    | FromWorkers(id, reply) ->
        match model.Parked |> Map.tryFindKey (fun _ p -> p.Workers.Id = id) with
        | Some path -> update env (ForScript(path, Replied reply)) model
        | None -> model, Cmd.none
    | ForScript(path, inner) when model.Path = Some path -> update env inner model
    | ForScript(path, inner) ->
        match model.Parked.TryFind path with
        | Some p ->
            // Brought to the front for the message alone, and put aside again: what is the
            // workspace's own (its tables, its figure list) keeps what the message did to it, and
            // what is on screen stays as it was.
            let front = park model
            let after, cmd = update env inner (unpark p { model with Parked = model.Parked.Remove path })
            let back = unpark front { after with Parked = after.Parked.Add(path, park after) }

            { back with
                GoTo = model.GoTo
                SourceGoTo = model.SourceGoTo
                Marks = model.Marks
                Picking = model.Picking
                Status = model.Status
                Tab = model.Tab
                Gallery = { after.Gallery with Viewing = model.Gallery.Viewing } },
            Cmd.map (fun m -> ForScript(path, m)) cmd
        | None -> model, Cmd.none
    | Edited(edit, text) ->
        { model with
            Script = text
            ActionNote = ""
            History = History.record DateTime.UtcNow true edit model.History },
        Cmd.none
    | Undo ->
        match History.undo model.History with
        | Some(entry, history) ->
            let files = History.Entry.files entry

            match changeFiles env model true files with
            | Error why -> { model with ActionNote = $"not undone: {why}" }, Cmd.none
            | Ok() ->
                let state = History.Entry.undo { Script = model.Script; Tables = tablesOf model } entry
                let next, cmd = toState { model with History = history; ActionNote = "undone" } state (History.Entry.changesSchema entry)
                next, (if files.IsEmpty then cmd else Cmd.batch [ cmd; Cmd.ofMsg FilesChanged ])
        | None -> model, Cmd.none
    | Redo ->
        match History.redo model.History with
        | Some(entry, history) ->
            let files = History.Entry.files entry

            match changeFiles env model false files with
            | Error why -> { model with ActionNote = $"not redone: {why}" }, Cmd.none
            | Ok() ->
                let state = History.Entry.redo { Script = model.Script; Tables = tablesOf model } entry
                let next, cmd = toState { model with History = history; ActionNote = "redone" } state (History.Entry.changesSchema entry)
                next, (if files.IsEmpty then cmd else Cmd.batch [ cmd; Cmd.ofMsg FilesChanged ])
        | None -> model, Cmd.none
    | Run ->
        { model with Running = true; Status = "running…"; Playing = Set.empty },
        send model (Request.Evaluate { Text = model.Script; Path = scriptPath model })
    // An export ends as a run does, with the worker doing it; its reply, if one comes, is let go.
    | Cancel when model.Exporting.IsSome ->
        { model with Exporting = None; Status = "export cancelled" }, Cmd.OfTask.attempt model.Workers.CancelAsync () Failed
    | Cancel when model.Running ->
        { model with Running = false; Status = "cancelled" }, Cmd.OfTask.attempt model.Workers.CancelAsync () Failed
    // With nothing running, Escape leaves a value shown for the figure, then the full view.
    | Cancel when model.Displaying.IsSome -> { model with Displaying = None }, Cmd.none
    | Cancel when model.FullView -> { model with FullView = false }, Cmd.none
    | Cancel -> model, Cmd.none
    | Replied reply ->
        match reply with
        | Reply.Ready _ -> model, Cmd.none
        | Reply.Evaluated e ->
            let status =
                match e.Ok, e.Exception with
                | true, _ -> $"ran in {e.Timings.Evaluate:F0} ms"
                | false, null -> "the script does not compile"
                | false, _ ->
                    // The exception itself is listed with the problems, at its line.
                    match e.Diagnostics |> Array.tryFind Evaluation.isRuntime with
                    | Some d when d.StartLine > 0 -> $"the script threw at line {d.StartLine}: see Problems"
                    | _ -> "the script threw: see Problems"

            // A project from another Marey is run on this one, and what does not compile is said
            // to be that, rather than migrated.
            let status =
                match model.Settings with
                | Some s when not e.Ok && s.Marey <> Project.mareyVersion ->
                    $"{status}: the project was last run on Marey {s.Marey}, and this is {Project.mareyVersion}"
                | _ -> status

            let next =
                { model with
                    Running = false
                    // A run made again for a new worker is one the list has: its script may have
                    // changed since, and its figures would come back as new ones.
                    Gallery = (if e.Ok && not e.Restored then Gallery.startRun (scriptName model) model.Gallery else model.Gallery)
                    Figures = e.Figures
                    Selected = e.Selected
                    // A run that failed leaves the last good run's values listed.
                    Variables = (if e.Ok then e.Variables else model.Variables)
                    // The run's displays follow it; the value shown stays shown by its name.
                    Displays = (if e.Ok then [||] else model.Displays)
                    Picture = (if e.Selected < 0 then null else model.Picture)
                    Controls = (if e.Selected < 0 then [||] else model.Controls)
                    Diagnostics = e.Diagnostics
                    Actions = (if e.Selected < 0 then [||] else model.Actions)
                    Status = status }

            // A figure just written for the selected columns is the one to show.
            match next.ShowFigure |> Option.bind (fun name -> e.Figures |> Array.tryFindIndex (fun f -> f.Name = name)) with
            | Some i when e.Ok ->
                { next with ShowFigure = None }, (if i <> e.Selected then Cmd.ofMsg (Select i) else loadActions env next)
            | _ -> next, (if e.Ok then loadActions env next else Cmd.none)
        | Reply.Scene frame ->
            match Picture.Decode frame with
            | Ok p -> { model with Picture = p; Readout = None; Marks = [||] }, Cmd.none
            | Error e -> { model with Status = $"a scene did not decode: {e}" }, Cmd.none
        | Reply.Patch frame when not (isNull model.Picture) && frame.Figure = model.Picture.Figure ->
            match model.Picture.Apply frame with
            | Ok p -> { model with Picture = p }, Cmd.none
            | Error e -> { model with Status = $"a patch did not decode: {e}" }, Cmd.none
        | Reply.Patch _ -> model, Cmd.none
        | Reply.Snapshot frame ->
            // The run of this script the picture is of: its last, which the worker reported just
            // before its pictures. Not the newest of any script, which another script's run may
            // have moved on meanwhile.
            let run = model.Gallery.Latest.TryFind(scriptName model) |> Option.defaultValue model.Gallery.Run

            let name =
                model.Figures |> Array.tryItem frame.Figure |> Option.map (fun f -> f.Name) |> Option.defaultValue $"figure {frame.Figure + 1}"

            let script = scriptName model
            let scale = scalingOf env

            let draw () =
                Task.Run(fun () ->
                    match Marey.Wire.decodeWith frame.Bytes with
                    | Error e -> failwith $"a figure's picture did not decode: {e}"
                    | Ok(node, _) ->
                        let extent: Marey.Extent<Marey.px> = { Width = frame.Width * 1.0<Marey.px>; Height = frame.Height * 1.0<Marey.px> }

                        ({ Id = 0
                           Run = run
                           Figure = frame.Figure
                           Name = name
                           Script = script
                           At = DateTime.Now
                           Width = frame.Width
                           Height = frame.Height
                           Png = Gallery.render scale extent node }
                        : Gallery.Entry))

            model, Cmd.OfTask.either draw () Snapshotted Failed
        | Reply.Controls c -> { model with Controls = c.Controls }, Cmd.none
        | Reply.Readout r -> { model with Readout = Some r }, Cmd.none
        | Reply.Output o -> { model with Output = appendOutput model o.Text }, Cmd.none
        | Reply.Exported frame ->
            match model.Exporting with
            | Some path ->
                try
                    File.WriteAllBytes(path, frame.Bytes)
                    { model with Exporting = None; Status = $"exported {Path.GetFileName path}" }, Cmd.none
                with e ->
                    { model with Exporting = None; Status = $"the export was not written: {e.Message}" }, Cmd.none
            | None -> model, Cmd.none
        | Reply.Failed message -> { model with Running = false; Exporting = None; Status = message }, Cmd.none
        | Reply.Picked located ->
            match model.Picking with
            | Some(plotted, area) ->
                // The block names its table as `Tables.trials`, or `Prelude.Tables.trials`.
                let rows = System.Text.RegularExpressions.Regex.Replace(plotted.Rows, @"^(Prelude\.)?Tables\.", "")

                match model.Tables |> List.tryFind (fun s -> Tambour.Data.Prelude.identifier s.Table.Name = rows || s.Table.Name = rows) with
                | None -> { model with Picking = None; ActionNote = $"no table binds {plotted.Rows}" }, Cmd.none
                | Some source ->
                    let rows =
                        if area.Width = 0.0 && area.Height = 0.0 then
                            Plotting.nearest source.Table plotted.X plotted.Y [| located.Values.[0], located.Values.[1] |]
                            |> Array.choose id
                            |> List.ofArray
                        elif located.Values |> Array.exists Double.IsNaN then
                            []
                        else
                            Plotting.inside source.Table plotted.X plotted.Y (located.Values.[0], located.Values.[1]) (located.Values.[2], located.Values.[3])

                    let note =
                        match rows with
                        | [] -> "no row picked there"
                        | [ r ] -> $"picked row {r + 1} of {source.Table.Name}"
                        | rs -> $"picked {rs.Length} rows of {source.Table.Name}"

                    let data = Plotting.dataOf source.Table plotted.X plotted.Y (List.truncate 10_000 rows) |> List.collect (fun (x, y) -> [ x; y ]) |> Array.ofList

                    { model with Picking = None; Marked = Some(source.Table.Name, Set.ofList rows); ActionNote = note },
                    (if data.Length > 0 then send model (Request.Place { Values = data; Clamp = false }) else Cmd.none)
            | None -> model, Cmd.none
        | Reply.Placed located ->
            { model with Marks = Array.init (located.Values.Length / 2) (fun i -> Point(located.Values.[2 * i], located.Values.[2 * i + 1])) }, Cmd.none
        | Reply.Displayed d -> { model with Displays = Displays.add (Displays.shown (scalingOf env) d) model.Displays }, Cmd.none
    | Select index when index <> model.Selected && index >= 0 ->
        let next = { model with Selected = index; Playing = Set.empty; Actions = [||]; Displaying = None; Gallery = { model.Gallery with Viewing = None } }
        next, Cmd.batch [ send model (Request.Select index); loadActions env next ]
    | Select index when index >= 0 -> { model with Displaying = None; Gallery = { model.Gallery with Viewing = None } }, Cmd.none
    | Select _ when model.Displaying.IsSome -> { model with Displaying = None }, Cmd.none
    | Select _ -> model, Cmd.none
    | Snapshotted entry -> { model with Gallery = Gallery.add entry model.Gallery }, Cmd.none
    | FindAction -> { model with Finding = Some(model.Finding |> Option.defaultValue ""); FoundIndex = 0 }, Cmd.none
    | FindTyped text when model.Finding.IsSome -> { model with Finding = Some text; FoundIndex = 0 }, Cmd.none
    | FindTyped _ -> model, Cmd.none
    | FindStep(step, shown) -> { model with FoundIndex = (if shown = 0 then 0 else max 0 (min (shown - 1) (model.FoundIndex + step))) }, Cmd.none
    | FindRun(Some msg, _) -> { model with Finding = None }, Cmd.ofMsg msg
    | FindRun(None, name) -> { model with Status = $"{name} cannot be done now" }, Cmd.none
    | FindClose -> { model with Finding = None }, Cmd.none
    | ShowEntry id ->
        match Gallery.tryFind id model.Gallery with
        | Some e when Gallery.isLive model.Gallery e && e.Script = scriptName model -> model, Cmd.ofMsg (Select e.Figure)
        | Some _ -> { model with Displaying = None; Gallery = { model.Gallery with Viewing = Some id } }, Cmd.none
        | None -> model, Cmd.none
    | StepEntry step ->
        let entries = Gallery.visible (scriptName model) model.Gallery

        let target =
            match Gallery.shownIndex (scriptName model) model.Selected model.Gallery with
            | Some i -> List.tryItem (i + step) entries
            | None -> List.tryHead entries

        model, (target |> Option.map (fun e -> Cmd.ofMsg (ShowEntry e.Id)) |> Option.defaultValue Cmd.none)
    | DeleteEntry id ->
        let id =
            match id with
            | Some id -> Some id
            | None ->
                Gallery.shownIndex (scriptName model) model.Selected model.Gallery
                |> Option.map (fun i -> (Gallery.visible (scriptName model) model.Gallery).[i].Id)

        match id with
        | None -> model, Cmd.none
        | Some id ->
            let gallery, next = Gallery.remove id (scriptName model) model.Selected model.Gallery
            { model with Gallery = gallery }, (next |> Option.map (fun e -> Cmd.ofMsg (ShowEntry e.Id)) |> Option.defaultValue Cmd.none)
    | ClearEntries -> { model with Gallery = Gallery.clear model.Gallery }, Cmd.none
    | ToggleHistory ->
        let g = { model.Gallery with History = not model.Gallery.History }
        // An earlier picture on screen that the list no longer shows gives way to the live figure.
        let viewing = g.Viewing |> Option.filter (fun id -> Gallery.visible (scriptName model) g |> List.exists (fun e -> e.Id = id))
        { model with Gallery = { g with Viewing = viewing } }, Cmd.none
    | SaveImage id ->
        match imageOf env model id with
        | None -> { model with Status = "there is no figure to save" }, Cmd.none
        | Some(name, png) ->
            model,
            Cmd.OfTask.either
                (fun () -> pickSave (topOf env) "Save the figure's image" name "png")
                ()
                (Option.map (fun path -> SaveImageTo(path, png)) >> Option.defaultValue Dismissed)
                Failed
    | SaveImageTo(path, png) ->
        try
            File.WriteAllBytes(path, png)
            { model with Status = $"saved {Path.GetFileName path}" }, Cmd.none
        with e ->
            { model with Status = $"the image was not written: {e.Message}" }, Cmd.none
    | SaveAllImages when model.Gallery.Entries.IsEmpty -> { model with Status = "there is no figure in the list to save" }, Cmd.none
    | SaveAllImages ->
        model,
        Cmd.OfTask.either
            (fun () ->
                task {
                    let! picked = (topOf env).StorageProvider.OpenFolderPickerAsync(FolderPickerOpenOptions(Title = "Save every figure's image into a folder"))
                    return picked |> Seq.tryHead |> Option.bind (fun f -> Option.ofObj (f.TryGetLocalPath()))
                })
            ()
            (Option.map SaveAllImagesTo >> Option.defaultValue Dismissed)
            Failed
    | SaveAllImagesTo folder ->
        try
            let written = Gallery.saveAll folder model.Gallery
            { model with Status = $"saved {written.Length} images in {Path.GetFileName(Path.TrimEndingDirectorySeparator folder)}" }, Cmd.none
        with e ->
            { model with Status = $"the images were not all written: {e.Message}" }, Cmd.none
    | CopyImage id ->
        match imageOf env model id, (topOf env |> Option.ofObj |> Option.bind (fun t -> Option.ofObj t.Clipboard)) with
        | Some(_, png), Some board ->
            use stream = new MemoryStream(png)
            let bitmap = new Avalonia.Media.Imaging.Bitmap(stream)
            { model with Status = "copied the figure's image" }, Cmd.OfTask.attempt (fun () -> board.SetBitmapAsync bitmap) () Failed
        | None, _ -> { model with Status = "there is no figure to copy" }, Cmd.none
        | _, None -> { model with Status = "there is no clipboard to copy to" }, Cmd.none
    | ToggleFigures ->
        // The list asked for while the figure's side is collapsed opens the side with it.
        let next =
            if model.FigureOpen || model.FigureWindow then { model with FiguresOpen = not model.FiguresOpen }
            else { model with FigureOpen = true; FiguresOpen = true }

        keepPanes next
        next, Cmd.none
    | ToggleFigure when model.FigureWindow ->
        // Out in its own window, the figure is brought forward rather than hidden.
        env.Tabs.RaiseFigure()
        model, Cmd.none
    | ToggleFigureWindow ->
        env.Tabs.FigureWindow(not model.FigureWindow)
        model, Cmd.none
    | FigureWindowSet out ->
        // Taken out, the side is shown there whatever it was here; full view is the window's own.
        { model with FigureWindow = out; FullView = model.FullView && not out; FigureOpen = model.FigureOpen || out }, Cmd.none
    | ToggleFigure ->
        let next = { model with FigureOpen = not model.FigureOpen; FullView = model.FullView && not model.FigureOpen }
        keepPanes next
        next, Cmd.none
    | SetFit fit -> { model with FitImage = fit }, Cmd.none
    | ToggleMenuBar ->
        let next = { model with MenuBar = not model.MenuBar }
        keepPanes next
        next, Cmd.none
    | Input input when input.Kind = "size" -> { model with PaneSize = Some input }, send model (Request.Live input)
    | Input input -> model, send model (Request.Live input)
    | SetControl(index, value) ->
        match Array.tryItem index model.Controls with
        | Some c when c.Value <> value ->
            let controls = Array.copy model.Controls
            controls.[index] <- { c with Value = value }
            { model with Controls = controls }, send model (Request.Live { Kind = "set"; Args = [| float index; value |] })
        | _ -> model, Cmd.none
    | TogglePlay index ->
        let playing = if model.Playing.Contains index then model.Playing.Remove index else model.Playing.Add index
        { model with Playing = playing }, Cmd.none
    | Tick seconds ->
        let mutable playing = model.Playing

        let moves =
            [ for index in model.Playing do
                  match Array.tryItem index model.Controls with
                  | Some c when c.Kind = "time" ->
                      let next = c.Value + seconds

                      if next <= c.Hi then
                          yield SetControl(index, next)
                      elif c.Loop then
                          yield SetControl(index, c.Lo)
                      else
                          playing <- playing.Remove index
                          yield SetControl(index, c.Hi)
                  | _ -> playing <- playing.Remove index ]

        { model with Playing = playing }, moves |> List.map Cmd.ofMsg |> Cmd.batch
    | Problems problems -> { model with Problems = problems }, Cmd.none
    | GoTo(line, column) ->
        let serial = match model.GoTo with Some(s, _, _) -> s + 1 | None -> 0
        // The script comes to the front of the editor area, from a table or a source.
        { model with GoTo = Some(serial, line, column); Shown = 0; Tab = 0 }, Cmd.none
    | Define d ->
        // Where the window is now, to come back to.
        let here =
            if model.Shown = 0 then
                { File = None; Line = fst model.Caret; Column = snd model.Caret - 1 }
            else
                let o = model.Sources.[model.Shown - 1]
                { File = Some o.File; Line = o.Line; Column = 0 }

        let away = { model with Back = here :: model.Back }

        match d.Kind with
        | "script" -> update env (GoTo(d.Line, d.Column)) away
        | "source"
        | "file" ->
            let text =
                if d.Kind = "source" then
                    Sources.read d.File
                else
                    try Some(File.ReadAllText d.File) with _ -> None

            match text with
            | Some text -> openSource away d.File d.Line d.Column (fun () ->
                if d.Kind = "source" then
                    { File = d.File; Name = Sources.nameOf d.File; Tip = Sources.describe d.File; Text = text; Line = d.Line }
                else
                    { File = d.File; Name = Path.GetFileName d.File; Tip = d.File + " (read-only)"; Text = text; Line = d.Line })
            | None -> { model with Status = $"{d.File} could not be read" }, Cmd.none
        | _ when d.Name = "" -> model, Cmd.none
        | _ when d.Assembly = "" -> { model with Status = $"no source for {d.Name}" }, Cmd.none
        | _ -> { model with Status = $"no source for {d.Name}, in {d.Assembly}" }, Cmd.none
    | ShowSource i when i >= 0 && i <= model.Sources.Length -> { model with Shown = i }, Cmd.none
    | ShowSource _ -> model, Cmd.none
    | CloseSource i when i >= 1 && i <= model.Sources.Length ->
        let closed = model.Sources.[i - 1].File
        let sources = model.Sources |> List.removeAt (i - 1)

        let shown =
            if model.Shown = i then min i sources.Length
            elif model.Shown > i then model.Shown - 1
            else model.Shown

        // Places in a closed source are not come back to.
        { model with Sources = sources; Shown = (if sources.IsEmpty then 0 else shown); Back = model.Back |> List.filter (fun p -> p.File <> Some closed) },
        Cmd.none
    | CloseSource _ -> model, Cmd.none
    | GoBack ->
        match model.Back with
        | [] -> model, Cmd.none
        | place :: rest ->
            let model = { model with Back = rest }

            match place.File with
            | None -> update env (GoTo(place.Line, place.Column)) model
            | Some file ->
                match model.Sources |> List.tryFindIndex (fun o -> o.File = file) with
                | Some i -> openSource model file place.Line place.Column (fun () -> model.Sources.[i])
                | None -> model, Cmd.none
    | ActionsLoaded(script, a) when script = model.Script -> { model with Actions = a.Outcomes; Columns = a.Columns }, Cmd.none
    | ActionsLoaded _ -> model, Cmd.none
    | Typed(field, text) -> { model with Inputs = model.Inputs.Add(field, text) }, Cmd.none
    | Act spec ->
        match editable model with
        | Some name ->
            let script = model.Script
            model, Cmd.OfTask.either (fun () -> env.Language.ActAsync(script, null, name, spec)) () Acted Failed
        | None -> model, Cmd.none
    | Acted a when a.Outcome.Outcome = "refused" -> { model with ActionNote = $"not done: {a.Outcome.Note}" }, Cmd.none
    | Acted a ->
        let note =
            if a.Outcome.Outcome = "fallback" then
                $"{a.Outcome.Note}: the stage applies to the whole expression above it"
            else
                a.Outcome.Note

        { model with
            Script = a.Text
            ActionNote = note
            History = History.record DateTime.UtcNow false (History.TextEdit.between model.Script a.Text) model.History },
        Cmd.ofMsg Run
    | Fixed(title, text) ->
        { model with
            Script = text
            ActionNote = title
            History = History.record DateTime.UtcNow false (History.TextEdit.between model.Script text) model.History },
        Cmd.ofMsg Run
    | OpenPath path ->
        try
            // A `.tambour` opens from its cache, a workspace directory like any other; a script there
            // stays in its bundle.
            let path = Path.GetFullPath path

            let bundle, path, writtenBack =
                if Bundle.isBundle path then
                    match Bundle.openBundle path with
                    | Ok o ->
                        Project.makeWorkspace o.Directory
                        Some path, o.Directory, o.WrittenBack
                    | Error why -> failwith why
                else
                    Bundle.ofDirectory (if Directory.Exists path then path else Path.GetDirectoryName path), path, false

            match model.Bundle with
            | Some before when Some before <> bundle -> Bundle.close before
            | _ -> ()

            let opened = Project.resolve path
            env.Tabs.Opened(bundle |> Option.defaultValue path)

            // The project's tables, their prelude written if it changed, and their columns sent.
            let tables, unread =
                match opened.Project with
                | Some dir ->
                    let tables, unread = Tables.load dir
                    let tables = tables |> List.map (fun s -> { s with Table = Project.declare opened.Settings s.Table })
                    if not tables.IsEmpty then Tables.writePrelude dir tables |> ignore
                    tables, unread
                | None -> [], []

            // A new script begins empty: its project's tables are in reach without a line of it.
            let text = if File.Exists opened.Script then File.ReadAllText opened.Script else ""

            let note =
                match opened.Settings, unread with
                | _, why :: _ -> $"a table did not read: {why}"
                | _ when writtenBack -> "what was saved here last time is written back"
                | Some s, [] when s.Marey <> Project.mareyVersion -> $"last run on Marey {s.Marey}; this is {Project.mareyVersion}"
                | _ -> ""

            { model with
                Script = text
                Saved = text
                Path = Some opened.Script
                Project = opened.Project
                Settings = opened.Settings
                Bundle = bundle
                Files = (match opened.Project with Some dir -> Project.scripts dir |> Array.map (fun n -> Path.Combine(dir, n)) |> List.ofArray | None -> [])
                ClosedTables = (match opened.Settings with Some s -> Set.ofArray s.Closed | None -> Set.empty)
                // The scripts open when it was saved, in their order, those still there; the others
                // are read when first chosen.
                Order =
                    match opened.Project, opened.Settings with
                    | Some dir, Some settings ->
                        let order =
                            settings.Open
                            |> Array.map (fun n -> Path.Combine(dir, n))
                            |> Array.filter File.Exists
                            |> List.ofArray

                        if List.contains opened.Script order then order else order @ [ opened.Script ]
                    | _ -> []
                Split = (match opened.Settings with Some s when s.Split > 0.05 && s.Split < 0.95 -> s.Split | _ -> model.Split)
                Bottom = (match opened.Settings with Some s when s.Bottom > 0.0 -> s.Bottom | _ -> model.Bottom)
                Layouts =
                    match opened.Settings with
                    | Some s ->
                        let orEmpty (a: 'a[]) = if isNull a then [||] else a
                        Map.ofList
                            [ for c in s.Columns do
                                  c.Table,
                                  { Widths = Map.ofList [ for w in orEmpty c.Widths -> w.Column, w.Width ]
                                    Hidden = Set.ofArray (orEmpty c.Hidden)
                                    Collapsed = Set.ofArray (orEmpty c.Collapsed) } ]
                    | None -> Map.empty
                History = History.empty
                Figures = [||]
                Selected = -1
                Picture = null
                Readout = None
                Controls = [||]
                Actions = [||]
                Diagnostics = [||]
                Output = ""
                ActionNote = note
                Tables = tables
                SavedTables = tables |> List.map (fun s -> s.Table.Name, s.Table) |> Map.ofList
                TableFiles = tables |> List.map (fun s -> s.File)
                Tab = 0
                Header = None },
            // In order, then the run, which needs them.
            Cmd.OfTask.either
                (fun () ->
                    task {
                        for t in tables do
                            do! model.Workers.SendAsync(Tables.request t.Table)
                    })
                ()
                (fun () -> Run)
                Failed
        with e ->
            { model with Status = $"{path} did not open: {e.Message}" }, Cmd.none
    | ChooseOpen folder -> model, Cmd.OfTask.either (fun () -> pickOpen (topOf env) folder) () (Option.map OpenTab >> Option.defaultValue Dismissed) Failed
    | Save ->
        match model.Path with
        | Some path ->
            try
                // A lone script given tables of its own: its directory becomes its workspace, where
                // the tables are kept.
                let model =
                    if model.Project.IsNone && not model.Tables.IsEmpty then
                        let dir = Path.GetDirectoryName path
                        Project.makeWorkspace dir
                        { model with Project = Some dir }
                    else
                        model

                File.WriteAllText(path, model.Script)

                // The workspace's other scripts with changes are saved with it.
                let model =
                    { model with
                        Parked =
                            model.Parked
                            |> Map.map (fun file p ->
                                if p.Script <> p.Saved then
                                    File.WriteAllText(file, p.Script)
                                    { p with Saved = p.Script }
                                else
                                    p) }

                let model = saveTables model
                writeProject model

                match model.Bundle, model.Project with
                | Some file, Some dir ->
                    if not (isNull model.Picture) then writeThumbnail dir model.Picture
                    Bundle.sync file |> ignore
                | _ -> ()

                let name = model.Bundle |> Option.defaultValue path |> Path.GetFileName
                { model with Saved = model.Script; Status = $"saved {name}" },
                (if Preferences.Live.Current.RunOnSave then Cmd.ofMsg Run else Cmd.none)
            with e ->
                { model with Status = $"not saved: {e.Message}" }, Cmd.none
        | None ->
            model, Cmd.OfTask.either (fun () -> pickSave (topOf env) "Save the workspace" ("figure" + Bundle.Extension) "tambour") () (Option.map SaveAs >> Option.defaultValue Dismissed) Failed
    | SaveAs path when Bundle.isBundle path ->
        // A new workspace is one file, its script named as it: unpacked into an empty cache, which
        // the save then fills and writes out.
        try
            let path = Path.GetFullPath path

            if model.Bundle = Some path then model, Cmd.ofMsg Save else

            match Bundle.create path with
            | Error why -> { model with Status = $"not saved: {why}" }, Cmd.none
            | Ok dir ->
                Project.makeWorkspace dir
                // Copied before the old bundle is closed, which removes its cache.
                let carried = carryTo dir (Path.GetFileNameWithoutExtension path + ".fsx") model

                match model.Bundle with
                | Some before when before <> path -> Bundle.close before
                | _ -> ()

                env.Tabs.Opened path
                { carried with Bundle = Some path },
                Cmd.batch [ Cmd.ofMsg Save; Cmd.ofMsg FilesChanged ]
        with e ->
            { model with Status = $"not saved: {e.Message}" }, Cmd.none
    | SaveAs path ->
        // Saved as a script: a workspace directory of its own, named as it, with the script, its
        // tables in `tables/`, and `workspace.json`.
        try
            let name = Path.GetFileNameWithoutExtension path
            let dir = Path.Combine(Path.GetDirectoryName path, name)
            Directory.CreateDirectory dir |> ignore
            Project.makeWorkspace dir
            let carried = carryTo dir (name + ".fsx") model
            model.Bundle |> Option.iter Bundle.close
            env.Tabs.Opened dir
            { carried with Bundle = None },
            Cmd.batch [ Cmd.ofMsg Save; Cmd.ofMsg FilesChanged ]
        with e ->
            { model with Status = $"not saved: {e.Message}" }, Cmd.none
    | DiskChanged ->
        match model.Path with
        | Some path when File.Exists path ->
            let text = try File.ReadAllText path with _ -> model.Saved

            if text = model.Saved || text = model.Script then
                { model with Saved = text }, Cmd.none
            else
                // Someone else's change, as one entry of the history, so it can be taken back.
                { model with
                    Script = text
                    Saved = text
                    ActionNote = "reloaded from disk"
                    History = History.record DateTime.UtcNow false (History.TextEdit.between model.Script text) model.History },
                Cmd.ofMsg Run
        | _ -> model, Cmd.none
    | ChooseExport ->
        let format = model.Inputs.TryFind "export format" |> Option.defaultValue Preferences.Live.Current.ExportFormat
        let name = (model.Path |> Option.map Path.GetFileNameWithoutExtension |> Option.defaultValue "figure") + "." + format

        let size field fallback =
            match Double.TryParse(model.Inputs.TryFind field |> Option.defaultValue "", Globalization.NumberStyles.Float, Globalization.CultureInfo.InvariantCulture) with
            | true, v when v > 0.0 -> v
            | _ -> fallback

        let width, height =
            match model.Picture with
            | null -> size "export width" 800.0, size "export height" 500.0
            | p -> size "export width" (float p.Extent.Width), size "export height" (float p.Extent.Height)

        model,
        Cmd.OfTask.either
            (fun () -> pickExport (topOf env) name format)
            ()
            (Option.map (fun path -> ExportTo(path, exportFormatOf path format, width, height)) >> Option.defaultValue Dismissed)
            Failed
    | ExportTo(path, format, width, height) when not (isNull model.Picture) ->
        { model with Exporting = Some path; Status = $"exporting {Path.GetFileName path}…" },
        send model (Request.Export { Format = format; Width = width; Height = height; Skia = skiaOf model })
    | ExportTo _ -> { model with Status = "there is no figure to export" }, Cmd.none
    | Dismissed -> model, Cmd.none
    | SelectTab tab ->
        // A table shown has its tab again.
        let closed =
            match List.tryItem (tab - 1) model.Tables with
            | Some s when tab > 0 -> model.ClosedTables.Remove s.Table.Name
            | _ -> model.ClosedTables

        { model with Tab = tab; Header = None; ClosedTables = closed }, Cmd.none
    | CloseTable name ->
        let shown = List.tryItem (model.Tab - 1) model.Tables |> Option.exists (fun s -> model.Tab > 0 && s.Table.Name = name)
        let next = { model with ClosedTables = model.ClosedTables.Add name; Tab = (if shown then 0 else model.Tab); Header = (if shown then None else model.Header) }
        writeProject next
        next, Cmd.none
    | MoveScriptTo(path, target) ->
        let order = openScripts model

        match List.tryFindIndex ((=) path) order, List.tryFindIndex ((=) target) order with
        | Some i, Some j when i <> j -> update env (MoveScript(path, j - i)) model
        | _ -> model, Cmd.none
    | MoveScript(path, by) ->
        let order = openScripts model

        match List.tryFindIndex ((=) path) order with
        | Some i ->
            let j = Math.Clamp(i + by, 0, order.Length - 1)
            let next = { model with Order = List.insertAt j path (List.removeAt i order) }
            writeProject next
            next, Cmd.none
        | None -> model, Cmd.none
    | TableEdited edits -> tableEdited edits model
    | EditHeader(table, column) ->
        let header =
            model.Tables
            |> List.tryFind (fun s -> s.Table.Name = table)
            |> Option.bind (fun s -> List.tryItem column s.Table.Columns)

        let inputs =
            match header with
            | Some c ->
                model.Inputs
                    .Add("header name", c.Name)
                    .Add("header unit", (if isNull c.Unit then "" else c.Unit))
                    .Add("header type", c.Values.Kind)
            | None -> model.Inputs.Add("header name", "").Add("header unit", "").Add("header type", "float")

        { model with Header = Some(table, column); Inputs = inputs }, Cmd.none
    | CloseHeader -> { model with Header = None }, Cmd.none
    | ApplyHeader ->
        match model.Header |> Option.bind (fun (name, i) -> model.Tables |> List.tryFind (fun s -> s.Table.Name = name) |> Option.map (fun s -> s.Table, i)) with
        | None -> { model with Header = None }, Cmd.none
        | Some(t, i) ->
            let field f = model.Inputs.TryFind f |> Option.defaultValue ""
            let kind = field "header type"
            let unit = if kind = "float" && field "header unit" <> "" then field "header unit" else null

            let edit =
                if i < 0 then
                    Ok(Tambour.Data.TableEdit.addColumn t (min (-1 - i) t.Columns.Length) (field "header name") kind unit)
                else
                    retype t.Columns.[i].Values kind
                    |> Result.map (fun v -> Tambour.Data.TableEdit.changeColumn t i { Name = field "header name"; Unit = unit; Values = v; Uncertainty = (if kind = "float" then t.Columns.[i].Uncertainty else None) })

            // A renamed column's `u(name)` goes with it, where its declaration reads it.
            let edits =
                edit
                |> Result.map (fun e ->
                    match i >= 0, (if i >= 0 then Tambour.Data.Uncertainty.companionIn t t.Columns.[i] else None) with
                    | true, Some(j, companion) when field "header name" <> t.Columns.[i].Name && Tambour.Data.Uncertainty.usesCompanion t.Columns.[i] ->
                        [ e; Tambour.Data.TableEdit.changeColumn t j { companion with Name = Tambour.Data.Uncertainty.companion (field "header name") } ]
                    | _ -> [ e ])

            match edits with
            | Error why -> { model with ActionNote = $"not done: {why}" }, Cmd.none
            | Ok es ->
                let after = (es |> List.fold Tambour.Data.TableEdit.apply (Map.ofList [ t.Name, t ])).[t.Name]

                match Tambour.Data.Table.create after.Name after.Columns with
                | Error why -> { model with ActionNote = $"not done: {why}" }, Cmd.none
                | Ok _ -> { model with Header = None }, Cmd.ofMsg (TableEdited es)
    | DeclareUncertainty(table, column) ->
        match model.Tables |> List.tryFind (fun s -> s.Table.Name = table) |> Option.bind (fun s -> List.tryItem column s.Table.Columns) with
        | Some c when c.Values.Kind = "float" ->
            let text (x: float) = if Double.IsNaN x then "" else x.ToString(Globalization.CultureInfo.InvariantCulture)

            let part (prefix: string) (p: Tambour.Data.Part option) (kind: Tambour.Data.Part -> string) (inputs: Map<string, string>) =
                match p with
                | None -> inputs.Add(prefix, "none").Add(prefix + " spread", "standard").Add(prefix + " value", "").Add(prefix + " k", "2").Add(prefix + " source", "")
                | Some p ->
                    let spread, k =
                        match p.Spread with
                        | Tambour.Data.Spread.Standard -> "standard", "2"
                        | Tambour.Data.Spread.Rectangular -> "rectangular", "2"
                        | Tambour.Data.Spread.Triangular -> "triangular", "2"
                        | Tambour.Data.Spread.Resolution -> "resolution", "2"
                        | Tambour.Data.Spread.Expanded k -> "expanded", text k

                    inputs.Add(prefix, kind p).Add(prefix + " spread", spread).Add(prefix + " value", text p.Value).Add(prefix + " k", k).Add(prefix + " source", p.Source)

            let u = c.Uncertainty
            let inputs =
                model.Inputs
                |> part "u own" (u |> Option.bind (fun u -> u.PerReading)) (fun p -> if Tambour.Data.Uncertainty.fromColumn p then "column" else "value")
                |> part "u shared" (u |> Option.bind (fun u -> u.Shared)) (fun _ -> "value")
                |> fun i -> i.Add("u dof", (match u with Some u when Double.IsFinite u.Dof -> text u.Dof | _ -> ""))

            { model with Declaring = Some(table, column); Header = None; Inputs = inputs }, Cmd.none
        | Some c -> { model with ActionNote = $"not done: {c.Name} holds {c.Values.Kind}s, and only a float column has an uncertainty" }, Cmd.none
        | None -> model, Cmd.none
    | CloseUncertainty -> { model with Declaring = None }, Cmd.none
    | ApplyUncertainty ->
        match model.Declaring |> Option.bind (fun (name, i) -> model.Tables |> List.tryFind (fun s -> s.Table.Name = name) |> Option.map (fun s -> s.Table, i)) with
        | None -> { model with Declaring = None }, Cmd.none
        | Some(t, i) ->
            match declarationOf model.Inputs with
            | Error why -> { model with ActionNote = $"not done: {why}" }, Cmd.none
            | Ok declaration ->
                let edits = Tambour.Data.TableEdit.declare t i declaration
                let after = edits |> List.fold Tambour.Data.TableEdit.apply (Map.ofList [ t.Name, t ])

                match Tambour.Data.Table.create t.Name after.[t.Name].Columns with
                | Error why -> { model with ActionNote = $"not done: {why}" }, Cmd.none
                | Ok _ -> { model with Declaring = None }, (if edits.IsEmpty then Cmd.none else Cmd.ofMsg (TableEdited edits))
    | NewTable ->
        let blank = Tambour.Data.Values.blank "float" 10
        let t: Tambour.Data.Table = { Name = freshName model "table"; Columns = [ { Name = "x"; Unit = null; Values = blank; Uncertainty = None }; { Name = "y"; Unit = null; Values = blank; Uncertainty = None } ] }
        addShown t model
    | ChooseImport ->
        let pick () =
            task {
                let types = FilePickerFileType("Tables", Patterns = [| "*.csv"; "*.arrow" |])
                let! picked = (topOf env).StorageProvider.OpenFilePickerAsync(FilePickerOpenOptions(Title = "Import a table", FileTypeFilter = [| types |]))
                return picked |> Seq.tryHead |> Option.bind (fun f -> Option.ofObj (f.TryGetLocalPath()))
            }

        model, Cmd.OfTask.either pick () (Option.map Import >> Option.defaultValue Dismissed) Failed
    | Import path ->
        let read = if path.EndsWith ".arrow" then Tambour.Data.Arrow.readFile path else Tambour.Data.Csv.readFile path

        match read with
        | Error why -> { model with ActionNote = $"{Path.GetFileName path} did not import: {why}" }, Cmd.none
        | Ok t ->
            let named = { t with Name = freshName model (Tambour.Data.Prelude.identifier t.Name |> fun n -> n.Trim('`')) }
            addShown named model
    | RemoveTable name ->
        match model.Tables |> List.tryFind (fun s -> s.Table.Name = name) with
        | Some s -> { model with Tab = 0 }, Cmd.ofMsg (TableEdited [ Tambour.Data.RemoveTable s.Table ])
        | None -> model, Cmd.none
    | RenameTable name ->
        model,
        Cmd.OfTask.either
            (fun () -> env.Tabs.AskName "Rename the table" name)
            ()
            (function
            | Some next -> RenameTableTo(name, next)
            | None -> Dismissed)
            Failed
    | RenameTableTo(name, next) ->
        let next = next.Trim()

        if next = name then
            model, Cmd.none
        elif next = "" || next.IndexOfAny(Path.GetInvalidFileNameChars()) >= 0 then
            { model with ActionNote = $"not renamed: \"{next}\" is not a table's name" }, Cmd.none
        elif model.Tables |> List.exists (fun s -> s.Table.Name = next) then
            { model with ActionNote = $"not renamed: there is a table {next} already" }, Cmd.none
        else
            match Tables.renameUses model.Script name next with
            | _, 0 -> model, Cmd.ofMsg (RenameTableNow(name, next, false))
            | _, uses ->
                let question = $"The script uses {name} in {uses} place(s). Rename them to {next} as well?"
                model, Cmd.OfTask.either (fun () -> env.Tabs.Confirm question "Rename them" "Leave them") () (fun yes -> RenameTableNow(name, next, yes)) Failed
    | RenameTableNow(name, next, uses) when model.Tables |> List.exists (fun s -> s.Table.Name = name) ->
        // The table and the script's uses of it, as one entry, so one undo takes back both.
        let edit = Tambour.Data.RenameTable(name, next)
        let script = if uses then fst (Tables.renameUses model.Script name next) else model.Script

        let entry =
            if script = model.Script then History.Tables [ edit ]
            else History.Group [ History.Tables [ edit ]; History.Script [ History.TextEdit.between model.Script script ] ]

        toState
            { model with
                History = History.recordEntry entry model.History
                ActionNote = $"renamed {name} to {next}"
                Header = None
                TableSelection = None
                Marked = None }
            { Script = script; Tables = Tambour.Data.TableEdit.apply (tablesOf model) edit }
            true
    | RenameTableNow _ -> model, Cmd.none
    | DuplicateTable name ->
        match model.Tables |> List.tryFind (fun s -> s.Table.Name = name) with
        | Some s ->
            let copy = { s.Table with Name = freshName model (name + "_copy") }
            addShown copy model
        | None -> model, Cmd.none
    | RenameShownTable ->
        model, (match List.tryItem (model.Tab - 1) model.Tables with Some s -> Cmd.ofMsg (RenameTable s.Table.Name) | None -> Cmd.none)
    | DuplicateShownTable ->
        model, (match List.tryItem (model.Tab - 1) model.Tables with Some s -> Cmd.ofMsg (DuplicateTable s.Table.Name) | None -> Cmd.none)
    | ChooseCopyTable ->
        match env.Tabs.OtherTables() with
        | [] -> { model with ActionNote = "no other tab has a table to copy" }, Cmd.none
        | others -> model, Cmd.OfTask.either env.Tabs.PickTable others CopyTable Failed
    | CopyTable None -> model, Cmd.none
    | SetSkia skia ->
        let settings = model.Settings |> Option.defaultValue (Project.defaults (model.Path |> Option.map Path.GetFileName |> Option.defaultValue ""))
        let next = { model with Settings = Some { settings with Skia = skia } }
        writeProject next
        next, Cmd.none
    | CopyTable(Some t) ->
        let copy = { t with Name = freshName model t.Name }
        let next, cmd = addShown copy model
        { next with ActionNote = $"copied {t.Name} into this workspace" }, cmd
    | TableSelected(table, columns) -> { model with TableSelection = Some(table, columns) }, Cmd.none
    | PlotSelected ->
        match model.TableSelection |> Option.bind (fun (name, columns) -> model.Tables |> List.tryFind (fun s -> s.Table.Name = name) |> Option.map (fun s -> s.Table, columns)) with
        | None -> { model with ActionNote = "select two columns of a table first, the x and then the y" }, Cmd.none
        | Some(table, columns) ->
            match Plotting.plotColumns model.Script table columns with
            | Error why -> { model with ActionNote = $"not done: {why}" }, Cmd.none
            | Ok(text, name) ->
                { model with
                    Script = text
                    Tab = 0
                    ShowFigure = Some name
                    ActionNote = $"wrote {name}, a plot of {table.Name}"
                    History = History.record DateTime.UtcNow false (History.TextEdit.between model.Script text) model.History },
                Cmd.ofMsg Run
    | Pick area ->
        match editable model with
        | None -> { model with ActionNote = "picking reads a plot { } block of a table; this figure is not one" }, Cmd.none
        | Some name ->
            let script, path = model.Script, scriptPath model
            model, Cmd.OfTask.either (fun () -> env.Language.PlottedAsync(script, path, name)) () (fun p -> PickFor(p, area)) Failed
    | PickFor(plotted, _) when plotted.Rows = "" -> { model with ActionNote = "picking reads a plot { } block of a table; this figure is not one" }, Cmd.none
    | PickFor(plotted, area) ->
        let points =
            if area.Width = 0.0 && area.Height = 0.0 then [| area.X; area.Y |]
            else [| area.X; area.Y; area.Right; area.Bottom |]

        { model with Picking = Some(plotted, area) }, send model (Request.Pick { Values = points; Clamp = points.Length > 2 })
    | ChooseTheme theme ->
        App.Choose theme
        { model with Theme = theme }, Cmd.none
    | LookChanged look -> { model with Look = look }, Cmd.none
    | Caret(line, column) -> { model with Caret = (line, column) }, Cmd.none
    | ToggleBottom ->
        let next = { model with BottomOpen = not model.BottomOpen }
        keepPanes next
        next, Cmd.none
    | GoToBinding name ->
        let m = Text.RegularExpressions.Regex.Match(model.Script, @"\blet\s+(?:mutable\s+|rec\s+|private\s+)*(" + Text.RegularExpressions.Regex.Escape name + @")\b")

        if m.Success then
            let at = m.Groups.[1].Index
            let before = model.Script.Substring(0, at)
            let line = before |> Seq.filter ((=) '\n') |> Seq.length
            let column = at - (before.LastIndexOf '\n' + 1)
            update env (GoTo(line + 1, column)) model
        else
            { model with Status = $"{name} is not bound by a let in this script" }, Cmd.none
    | ShowBottom tab ->
        let next = { model with BottomOpen = true; BottomTab = tab }
        if not model.BottomOpen then keepPanes next
        next, Cmd.none
    | ToggleBottomTab tab when model.BottomOpen && model.BottomTab = tab ->
        let next = { model with BottomOpen = false }
        keepPanes next
        next, Cmd.none
    | ToggleBottomTab tab -> model, Cmd.ofMsg (ShowBottom tab)
    | ToggleActions ->
        let next = { model with ActionsOpen = not model.ActionsOpen }
        keepPanes next
        next, Cmd.none
    | ToggleFullView -> { model with FullView = not model.FullView }, Cmd.none
    | ShowValue name when model.Displays |> Array.exists (fun d -> d.Name = name) ->
        // On the figure's side, in front of the figure and of an earlier picture, the side opened.
        { model with
            Displaying = Some name
            Gallery = { model.Gallery with Viewing = None }
            FigureOpen = model.FigureOpen || not model.FigureWindow },
        Cmd.none
    | ShowValue name -> { model with Status = $"{name} has no display" }, Cmd.none
    | OpenPreferences ->
        env.Tabs.Preferences()
        model, Cmd.none
    | PreferencesChanged -> model, Cmd.none
    | LaidOut(table, layout) ->
        let next = { model with Layouts = model.Layouts.Add(table, layout) }
        writeProject next
        next, Cmd.none
    | Grid kind ->
        // The grid of the table shown, the only one in the window's tree.
        env.Host.GetVisualDescendants() |> Seq.tryPick (function :? TableGrid as g -> Some g | _ -> None) |> Option.iter (fun g -> g.Run kind)
        model, Cmd.none
    | AtCaret command ->
        // The editor in view: the script's, or a source's above it.
        env.Host.GetVisualDescendants() |> Seq.tryPick (function :? ScriptEditor as e when e.IsEffectivelyVisible -> Some e | _ -> None) |> Option.iter (fun e -> e.Run command)
        model, Cmd.none
    | Resized(split, bottom) ->
        let next = { model with Split = split; Bottom = bottom }
        writeProject next
        next, Cmd.none
    | About ->
        match topOf env with
        | :? Window as owner -> model, Cmd.OfTask.attempt (fun () -> (aboutWindow model.Look).ShowDialog owner) () Failed
        | _ -> model, Cmd.none
    | Quit ->
        match topOf env with
        | :? Window as w -> w.Close()
        | _ -> ()

        model, Cmd.none
    // In a workspace saved somewhere, a new script is one of its own, beside the others.
    | NewScript when model.Project.IsSome && model.Path.IsSome ->
        let dir = model.Project.Value
        let suggested =
            Seq.initInfinite (fun i -> if i = 0 then "script" else $"script{i + 1}")
            |> Seq.find (fun n -> not (File.Exists(Path.Combine(dir, n + ".fsx"))))

        model, Cmd.OfTask.either (fun () -> env.Tabs.AskName "New script" suggested) () (Option.map NewScriptNamed >> Option.defaultValue Dismissed) Failed
    | NewScript
    | NewWorkspace ->
        env.Tabs.New()
        model, Cmd.none
    | ChooseSaveAs ->
        let name = (model.Bundle |> Option.orElse model.Path |> Option.map Path.GetFileNameWithoutExtension |> Option.defaultValue "figure") + Bundle.Extension
        model, Cmd.OfTask.either (fun () -> pickSave (topOf env) "Save the workspace as" name "tambour") () (Option.map SaveAs >> Option.defaultValue Dismissed) Failed
    | SaveAll ->
        env.Tabs.SaveAll()
        model, Cmd.none
    | CloseProject ->
        match model.Project with
        | Some dir -> env.Tabs.CloseProject dir
        | None -> env.Tabs.Close()

        model, Cmd.none
    | ForgetRecent missingOnly ->
        env.Tabs.ForgetRecent missingOnly
        model, Cmd.none
    | RecentChanged recent -> { model with Recent = recent }, Cmd.none
    | FilesChanged ->
        let files =
            match model.Project with
            | Some dir when Directory.Exists dir -> Project.scripts dir |> Array.map (fun n -> Path.Combine(dir, n)) |> List.ofArray
            | _ -> []

        // Every file action reads the list again after it: a bundle takes what it changed.
        try
            model.Bundle |> Option.iter (Bundle.sync >> ignore)
            { model with Files = files }, Cmd.none
        with e ->
            { model with Files = files; Status = $"not written back: {e.Message}" }, Cmd.none
    | ToggleFiles ->
        let next = { model with FilesOpen = not model.FilesOpen }
        keepPanes next
        next, Cmd.none
    | TabsChanged tabs -> { model with OpenTabs = tabs }, Cmd.none
    // Taken by the loop's termination before it reaches here.
    | Ended -> model, Cmd.none
    | RenameFile path ->
        model,
        Cmd.OfTask.either
            (fun () -> env.Tabs.AskName "Rename the script" (Path.GetFileNameWithoutExtension path))
            ()
            (function
            | Some name -> RenameTo(path, name)
            | None -> Dismissed)
            Failed
    | RenameTo(path, name) ->
        let name = (if name.EndsWith ".fsx" then name.Substring(0, name.Length - 4) else name).Trim()
        let target = Path.Combine(Path.GetDirectoryName path, name + ".fsx")

        if name = "" || name.IndexOfAny(Path.GetInvalidFileNameChars()) >= 0 then
            { model with Status = $"not renamed: {name} is not a file's name" }, Cmd.none
        elif File.Exists target then
            { model with Status = $"not renamed: {Path.GetFileName target} is there already" }, Cmd.none
        else
            let edit = History.Moved(path, target)

            match changeFiles env model false [ edit ] with
            | Ok() ->
                { model with
                    Status = $"renamed {Path.GetFileName path} to {Path.GetFileName target}"
                    History = History.recordEntry (History.Files [ edit ]) model.History },
                Cmd.ofMsg FilesChanged
            | Error why -> { model with Status = $"not renamed: {why}" }, Cmd.none
    | Renamed target ->
        let settings = model.Settings |> Option.map (fun s -> { s with Script = Path.GetFileName target })
        let order = model.Order |> List.map (fun p -> if Some p = model.Path then target else p)
        { model with Path = Some target; Settings = settings; Order = order }, Cmd.ofMsg FilesChanged
    | DuplicateFile path ->
        let dir = Path.GetDirectoryName path
        let stem = Path.GetFileNameWithoutExtension path

        let target =
            Seq.initInfinite (fun i -> Path.Combine(dir, (if i = 0 then $"{stem} copy.fsx" else $"{stem} copy {i + 1}.fsx")))
            |> Seq.find (File.Exists >> not)

        let edit = try Ok(History.Copied(path, target, File.ReadAllBytes path)) with e -> Error e.Message

        match edit |> Result.bind (fun e -> changeFiles env model false [ e ] |> Result.map (fun () -> e)) with
        | Ok e ->
            { model with
                Status = $"duplicated as {Path.GetFileName target}"
                History = History.recordEntry (History.Files [ e ]) model.History },
            Cmd.ofMsg FilesChanged
        | Error why -> { model with Status = $"not duplicated: {why}" }, Cmd.none
    | DeleteFile path ->
        // A workspace's only script takes its workspace with it: tables, settings and prelude.
        let dir = Path.GetDirectoryName path

        let files =
            if Project.isWorkspace dir && Project.scripts dir = [| Path.GetFileName path |] then
                [ path
                  yield! Directory.GetFiles(Path.Combine(dir, Project.TablesDirectory)) |> Array.sort
                  for f in [ Project.WorkspaceFile; Tambour.Data.Prelude.FileName ] do
                      let full = Path.Combine(dir, f)
                      if File.Exists full then full ]
            else
                [ path ]

        model, Cmd.OfTask.either (fun () -> env.Tabs.ConfirmDelete files) () (fun ok -> if ok then DeleteNow files else Dismissed) Failed
    | DeleteNow files ->
        try
            for f in files do
                if File.Exists f then File.Delete f

            env.Tabs.Deleted files
            { model with Status = $"deleted {files.Length} file(s)" }, Cmd.ofMsg FilesChanged
        with e ->
            { model with Status = $"not all deleted: {e.Message}" }, Cmd.ofMsg FilesChanged
    | RevealFile path ->
        try
            if OperatingSystem.IsWindows() then
                Diagnostics.Process.Start("explorer.exe", $"/select,\"{path}\"") |> ignore
            elif OperatingSystem.IsMacOS() then
                Diagnostics.Process.Start("open", [| "-R"; path |]) |> ignore
            else
                Diagnostics.Process.Start("xdg-open", [| Path.GetDirectoryName path |]) |> ignore

            model, Cmd.none
        with e ->
            { model with Status = $"not shown: {e.Message}" }, Cmd.none
    | RenameScript -> model, (match model.Path with Some p -> Cmd.ofMsg (RenameFile p) | None -> Cmd.none)
    | DuplicateScript -> model, (match model.Path with Some p -> Cmd.ofMsg (DuplicateFile p) | None -> Cmd.none)
    | DeleteScript -> model, (match model.Path with Some p -> Cmd.ofMsg (DeleteFile p) | None -> Cmd.none)
    // A script in a bundle is shown as the bundle, not as its place in the cache.
    | RevealScript -> model, (match model.Bundle |> Option.orElse model.Path with Some p -> Cmd.ofMsg (RevealFile p) | None -> Cmd.none)
    | ChooseExportFolder ->
        model,
        Cmd.OfTask.either
            (fun () ->
                task {
                    let! picked = (topOf env).StorageProvider.OpenFolderPickerAsync(FolderPickerOpenOptions(Title = "Export the workspace into a folder"))
                    return picked |> Seq.tryHead |> Option.bind (fun f -> Option.ofObj (f.TryGetLocalPath()))
                })
            ()
            (Option.map ExportFolder >> Option.defaultValue Dismissed)
            Failed
    | ExportFolder parent ->
        // Into a new folder named as the workspace, of what is saved: plain scripts and tables.
        match model.Project with
        | None -> model, Cmd.none
        | Some dir ->
            let name = model.Bundle |> Option.map Path.GetFileNameWithoutExtension |> Option.defaultValue (Path.GetFileName dir)
            let target = Path.Combine(parent, name)

            try
                if Directory.Exists target || File.Exists target then failwith $"{name} is there already"
                Bundle.export dir target
                let changed =
                    model.Script <> model.Saved
                    || model.Tables |> List.exists (fun t -> not (model.SavedTables.TryFind t.Table.Name |> Option.exists (fun s -> obj.ReferenceEquals(s, t.Table))))

                let left = if changed then "; what is not saved is not in it" else ""
                { model with ActionNote = $"exported to {target}{left}" }, Cmd.none
            with e ->
                { model with ActionNote = $"not exported: {e.Message}" }, Cmd.none
    // A script of this workspace opens beside its others, not in a window tab of its own.
    | OpenTab path when
        model.Path.IsSome
        && path.EndsWith(".fsx", StringComparison.OrdinalIgnoreCase)
        && (match model.Project with
            | Some dir -> String.Equals(Path.GetDirectoryName(Path.GetFullPath path), dir, StringComparison.Ordinal)
            | None -> false)
        ->
        update env (Activate(Path.GetFullPath path)) model
    | OpenTab path ->
        env.Tabs.Open path
        model, Cmd.none
    | CloseTab ->
        env.Tabs.Close()
        model, Cmd.none
    | CycleTab step ->
        env.Tabs.Cycle step
        model, Cmd.none
    | DetachTab ->
        env.Tabs.Detach()
        model, Cmd.none
    | Note text -> { model with ActionNote = text }, Cmd.none
    | Failed e -> { model with Status = e.Message }, Cmd.none

let private label (text: string) : IView =
    TextBlock.create [ TextBlock.text text; TextBlock.verticalAlignment VerticalAlignment.Center; TextBlock.margin (Thickness(0.0, 0.0, Tokens.Space.s2, 0.0)) ]

let private controlView (dispatch: Msg -> unit) (index: int) (c: ControlInfo) (playing: bool) : IView =
    let row (children: IView list) : IView =
        DockPanel.create [ DockPanel.margin (Thickness(Tokens.Space.s2, Tokens.Space.s1)); DockPanel.children children ]

    let shown = TextBlock.create [ TextBlock.dock Dock.Right; TextBlock.text c.Shown; TextBlock.width 90.0; TextBlock.margin (Thickness(Tokens.Space.s3, 0.0, 0.0, 0.0)); TextBlock.verticalAlignment VerticalAlignment.Center ]

    let slider =
        Slider.create [
            Slider.minimum c.Lo
            Slider.maximum c.Hi
            Slider.value c.Value
            Slider.onValueChanged (fun v -> dispatch (SetControl(index, v)))
        ]

    match c.Kind with
    | "slider" -> row [ TextBlock.create [ TextBlock.dock Dock.Left; TextBlock.text c.Label; TextBlock.width 120.0; TextBlock.verticalAlignment VerticalAlignment.Center ]; shown; slider ]
    | "time" ->
        row [
            Button.create [ Button.dock Dock.Left; Button.content (if playing then "Pause" else "Play"); Button.onClick (fun _ -> dispatch (TogglePlay index)) ]
            TextBlock.create [ TextBlock.dock Dock.Left; TextBlock.text c.Label; TextBlock.margin (Thickness(Tokens.Space.s2, 0.0)); TextBlock.verticalAlignment VerticalAlignment.Center ]
            shown
            slider
        ]
    | "select" ->
        row [
            TextBlock.create [ TextBlock.dock Dock.Left; TextBlock.text c.Label; TextBlock.width 120.0; TextBlock.verticalAlignment VerticalAlignment.Center ]
            ComboBox.create [
                ComboBox.dataItems c.Options
                ComboBox.selectedIndex (int c.Value)
                ComboBox.onSelectedIndexChanged (fun i -> if i >= 0 then dispatch (SetControl(index, float i)))
            ]
        ]
    | _ ->
        row [
            CheckBox.create [
                CheckBox.content c.Label
                CheckBox.isChecked (c.Value <> 0.0)
                CheckBox.onIsCheckedChanged (fun e ->
                    match e.Source with
                    | :? CheckBox as box -> dispatch (SetControl(index, (if box.IsChecked = Nullable true then 1.0 else 0.0)))
                    | _ -> ())
            ]
        ]

/// The themes, legend placements and geoms the panel offers.
let private themes = [| "publication"; "modern"; "presentation"; "notebook"; "dark"; "tikz" |]

let private placements =
    [| "LegendTopRight"; "LegendTopLeft"; "LegendBottomRight"; "LegendBottomLeft"; "LegendOutsideRight"; "LegendOutsideBottom"; "LegendBest"; "LegendNone" |]

let private geoms = [| "GeomPoint"; "GeomLine" |]

/// The GUI actions for the figure on screen. One the figure's shape refuses is greyed out with its
/// reason; one that would fall back says so.
let private actionsView (model: Model) (dispatch: Msg -> unit) : IView =
    let outcome kind = model.Actions |> Array.tryFind (fun o -> o.Kind = kind)
    let enabled kind = match outcome kind with Some o -> o.Outcome <> "refused" | None -> false

    let tip kind =
        match outcome kind with
        | Some o when o.Outcome = "refused" -> o.Note
        | Some o when o.Outcome = "fallback" -> o.Note + "; it will apply to the whole expression"
        | Some _ -> "writes the script"
        | None -> ""

    let spec kind (text: string) = Some { Kind = kind; Text = text; Lo = 0.0; Hi = 0.0 }

    /// A field that writes its action into the script on Enter.
    let input kind field (watermark: string) (apply: string -> ActionSpec option) : IView =
        TextBox.create [
            TextBox.placeHolderText watermark
            TextBox.verticalContentAlignment VerticalAlignment.Center
            TextBox.minHeight Tokens.Height.control
            TextBox.height Tokens.Height.control
            TextBox.isEnabled (enabled kind)
            TextBox.tip (tip kind)
            TextBox.text (model.Inputs.TryFind field |> Option.defaultValue "")
            TextBox.onTextChanged (fun t -> if Some t <> model.Inputs.TryFind field then dispatch (Typed(field, t)))
            TextBox.onKeyDown (
                (fun e ->
                    if e.Key = Key.Enter then
                        match e.Source with
                        | :? TextBox as box ->
                            apply (Option.ofObj box.Text |> Option.defaultValue "") |> Option.iter (Act >> dispatch)
                            e.Handled <- true
                        | _ -> ()),
                SubPatchOptions.Always
            )
        ]

    let fore = SolidColorBrush model.Look.Text
    let dim = SolidColorBrush model.Look.Dim

    /// A stroked 16 px icon, as the bars draw them.
    let icon (data: string) (brush: IBrush) : IView =
        Avalonia.FuncUI.DSL.Path.create [
            Shapes.Path.data (Geometry.Parse data)
            Shapes.Path.stroke brush
            Shapes.Path.strokeThickness 1.5
            Shapes.Path.strokeLineCap PenLineCap.Round
            Shapes.Path.strokeJoin PenLineJoin.Round
            Shapes.Path.width Tokens.Height.icon
            Shapes.Path.height Tokens.Height.icon
            Shapes.Path.verticalAlignment VerticalAlignment.Center
        ]

    /// A button of the strip: an icon, a word, and a chevron where it opens something; quiet until
    /// hovered, as the table's bar has its buttons.
    let stripButton (name: string) (glyph: string option) (word: string) (opens: bool) (attrs: IAttr<Button> list) : IView =
        Button.create [
            Button.name name
            Button.height Tokens.Height.control
            Button.minHeight Tokens.Height.control
            Button.padding (Thickness(Tokens.Space.s2, 0.0, (if opens then Tokens.Space.s1 else Tokens.Space.s2), 0.0))
            Button.background Brushes.Transparent
            Button.verticalAlignment VerticalAlignment.Center
            Button.verticalContentAlignment VerticalAlignment.Center
            Button.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing Tokens.Space.s1
                    StackPanel.children [
                        match glyph with
                        | Some data -> icon data fore
                        | None -> ()
                        TextBlock.create [ TextBlock.text word; TextBlock.verticalAlignment VerticalAlignment.Center ]
                        if opens then icon "M4.5,6.5 L8,10 L11.5,6.5" dim
                    ]
                ]
            )
            yield! attrs
        ]

    let button kind (glyph: string option) (label: string) (spec: unit -> ActionSpec option) : IView =
        stripButton kind glyph label false [
            Button.isEnabled (enabled kind)
            Button.tip (tip kind)
            // Every render's handler, since it reads what is typed now.
            Button.onClick ((fun _ -> spec () |> Option.iter (Act >> dispatch)), SubPatchOptions.Always)
        ]

    /// A button that opens a menu of choices, each acting at once.
    let menu kind (glyph: string option) (label: string) (items: string[]) : IView =
        stripButton kind glyph label true [
            Button.isEnabled (enabled kind && items.Length > 0)
            Button.tip (tip kind)
            Button.contextMenu (
                ContextMenu.create [
                    ContextMenu.viewItems [
                        for item in items do
                            MenuItem.create [ MenuItem.header item; MenuItem.onClick ((fun _ -> dispatch (Act { Kind = kind; Text = item; Lo = 0.0; Hi = 0.0 })), SubPatchOptions.Always) ]
                    ]
                ]
            )
            Button.onClick (
                (fun e ->
                    match e.Source with
                    | :? Control as c when not (isNull c.ContextMenu) -> c.ContextMenu.Open c
                    | _ -> ()),
                SubPatchOptions.Always
            )
        ]

    /// A button that opens fields, each named beside it and applied on Enter.
    let fields (name: string) (glyph: string) (label: string) (rows: (string * IView) list) (footer: IView option) : IView =
        stripButton name (if glyph = "" then None else Some glyph) label true [
            Button.flyout (
                Flyout.create [
                    Flyout.placement PlacementMode.BottomEdgeAlignedLeft
                    Flyout.content (
                        StackPanel.create [
                            StackPanel.width 300.0
                            StackPanel.spacing Tokens.Space.s2
                            StackPanel.children [
                                for caption, field in rows do
                                    DockPanel.create [
                                        DockPanel.children [
                                            TextBlock.create [
                                                DockPanel.dock Dock.Left
                                                TextBlock.width 72.0
                                                TextBlock.verticalAlignment VerticalAlignment.Center
                                                TextBlock.foreground dim
                                                TextBlock.text caption
                                            ]
                                            field
                                        ]
                                    ]
                                TextBlock.create [ TextBlock.fontSize Tokens.Type.small; TextBlock.foreground dim; TextBlock.text "Enter writes it into the script." ]
                                match footer with
                                | Some v -> v
                                | None -> ()
                            ]
                        ]
                    )
                ]
            )
        ]

    /// The actions the bar has no room for, as one menu: each a submenu of its choices, or one entry.
    let more : IView =
        let choices kind (header: string) (items: string[]) : IView =
            MenuItem.create [
                MenuItem.header header
                MenuItem.isEnabled (enabled kind && items.Length > 0)
                MenuItem.tip (tip kind)
                MenuItem.viewItems [
                    for item in items do
                        MenuItem.create [ MenuItem.header item; MenuItem.onClick ((fun _ -> spec kind item |> Option.iter (Act >> dispatch)), SubPatchOptions.Always) ]
                ]
            ]

        /// One entry that does its own action.
        let entry kind (header: string) (text: string) : IView =
            MenuItem.create [
                MenuItem.header header
                MenuItem.isEnabled (enabled kind)
                MenuItem.tip (tip kind)
                MenuItem.onClick ((fun _ -> spec kind text |> Option.iter (Act >> dispatch)), SubPatchOptions.Always)
            ]

        let group (header: string) (items: IView list) : IView =
            MenuItem.create [ MenuItem.header header; MenuItem.viewItems items ]

        // The zone this machine is in, by its id, where the id is one a script can name.
        let here =
            let id = TimeZoneInfo.Local.Id
            if id.Contains "/" then [ entry "time x" id id ] else []

        Button.create [
            Button.name "more actions"
            Button.width Tokens.Height.control
            Button.height Tokens.Height.control
            Button.padding (Thickness 0.0)
            Button.verticalAlignment VerticalAlignment.Center
            Button.horizontalContentAlignment HorizontalAlignment.Center
            Button.verticalContentAlignment VerticalAlignment.Center
            Button.background Brushes.Transparent
            Button.tip "More: legend, colour by, facet by, fit, scales, time axis, colorbar"
            Button.contextMenu (
                ContextMenu.create [
                    ContextMenu.viewItems [
                        choices "legend" "_Legend" placements
                        choices "colour by" "_Colour by" model.Columns
                        choices "facet" "_Facet by" model.Columns
                        entry "fit" "_Fit" ""
                        Separator.create []
                        group "_Y scale" [ entry "log y" "_Log" ""; entry "logit y" "Lo_git" ""; entry "asinh y" "_Asinh" "" ]
                        group "_Time on x" ([ entry "time x" "_UTC" "utc"; entry "time x" "_Local" "local" ] @ here)
                        group "C_olour axis" [ entry "log colour" "_Log" ""; entry "colorbar below" "Colorbar _below" "" ]
                        entry "rasterize" "_Rasterise layers" ""
                    ]
                ]
            )
            Button.onClick (
                (fun e ->
                    match e.Source with
                    | :? Control as c when not (isNull c.ContextMenu) -> c.ContextMenu.Open c
                    | _ -> ()),
                SubPatchOptions.Always
            )
            Button.content (
                Avalonia.FuncUI.DSL.Path.create [
                    Shapes.Path.data (Geometry.Parse "M2.25,8 A1.25,1.25 0 1 1 2.26,8 Z M6.75,8 A1.25,1.25 0 1 1 6.76,8 Z M11.25,8 A1.25,1.25 0 1 1 11.26,8 Z")
                    Shapes.Path.fill (SolidColorBrush model.Look.Text)
                    Shapes.Path.width Tokens.Height.icon
                    Shapes.Path.height Tokens.Height.icon
                ]
            )
        ]

    let domain (_: string) =
        let parse field =
            match Double.TryParse(model.Inputs.TryFind field |> Option.defaultValue "", Globalization.NumberStyles.Float, Globalization.CultureInfo.InvariantCulture) with
            | true, v -> Some v
            | _ -> None

        match parse "lo", parse "hi" with
        | Some lo, Some hi -> Some { Kind = "y domain"; Text = ""; Lo = lo; Hi = hi }
        | _ ->
            dispatch (Failed(FormatException "a y domain wants two numbers"))
            None

    let note (text: string) : IView =
        TextBlock.create [ TextBlock.margin (Thickness Tokens.Space.s3); TextBlock.textWrapping TextWrapping.Wrap; TextBlock.foreground (SolidColorBrush model.Look.Dim); TextBlock.text text ]

    match Array.tryItem model.Selected model.Figures with
    | Some f when f.Controls > 0 ->
        note "This figure is inside interact { }: it is shown and driven, but the actions edit plot { } blocks and Chart.* pipelines only."
    | Some _ ->
        // One strip, as the table's bar: what the figure says and how its axes read open from it,
        // the figure keeping the room. Where the pane is too narrow for it, it wraps.
        DockPanel.create [
          DockPanel.margin (Thickness(Tokens.Space.s2, Tokens.Space.s1))
          DockPanel.children [
           Border.create [ DockPanel.dock Dock.Right; Border.child more ]
           WrapPanel.create [
            WrapPanel.orientation Orientation.Horizontal
            WrapPanel.itemSpacing Tokens.Space.s1
            WrapPanel.children [
                fields
                    "labels"
                    ""
                    "Labels"
                    [ "Title", input "title" "title" "Title" (spec "title")
                      "x axis", input "x label" "x label" "x label" (spec "x label")
                      "y axis", input "y label" "y label" "y label" (spec "y label") ]
                    None
                button "log y" None "Log y" (fun () -> spec "log y" "")
                fields
                    "y range"
                    ""
                    "Y range"
                    [ "From", input "y domain" "lo" "lower end" domain
                      "To", input "y domain" "hi" "upper end" domain ]
                    None
                menu "theme" None "Theme" themes
                menu "layer" None "Add layer" geoms
            ]
           ]
          ]
        ]
    | None -> note "Run a script that binds a figure to edit it here."

/// Puts a text on the clipboard of the window a control is in.
let private copyFrom (source: obj) (text: string) =
    match source with
    | :? Visual as v ->
        match TopLevel.GetTopLevel v with
        | null -> ()
        | top -> top.Clipboard |> Option.ofObj |> Option.iter (fun board -> board.SetTextAsync text |> ignore)
    | _ -> ()

/// A problem in the Problems panel: a click goes to it; Ctrl+C or its menu copies it, or them all.
let private problemView (look: Palette.Look) (dispatch: Msg -> unit) (all: Diagnostic[]) (d: Diagnostic) : IView =
    let everything = String.Join("\n", all |> Array.map diagnosticLine)

    Button.create [
        Button.background Brushes.Transparent
        Button.horizontalAlignment HorizontalAlignment.Stretch
        Button.horizontalContentAlignment HorizontalAlignment.Left
        Button.padding (Thickness(Tokens.Space.s2, Tokens.border))
        Button.onClick ((fun _ -> if d.StartLine > 0 then dispatch (GoTo(d.StartLine, d.StartColumn))), SubPatchOptions.Always)
        Button.onKeyDown (
            (fun e ->
                if e.Key = Key.C && e.KeyModifiers = KeyModifiers.Control then
                    copyFrom e.Source (diagnosticLine d)
                    e.Handled <- true),
            SubPatchOptions.Always
        )
        Button.contextMenu (
            ContextMenu.create [
                ContextMenu.viewItems [
                    MenuItem.create [
                        MenuItem.header "Copy"
                        MenuItem.inputGesture (KeyGesture(Key.C, KeyModifiers.Control))
                        MenuItem.onClick ((fun e -> copyFrom e.Source (diagnosticLine d)), SubPatchOptions.Always)
                    ]
                    MenuItem.create [
                        MenuItem.header "Copy all problems"
                        MenuItem.onClick ((fun e -> copyFrom e.Source everything), SubPatchOptions.Always)
                    ]
                ]
            ]
        )
        Button.tip (diagnosticLine d)
        Button.content (
            TextBlock.create [
                // One line each; the whole message is the tip.
                TextBlock.text (Text.RegularExpressions.Regex.Replace(diagnosticLine d, @"\s+", " "))
                TextBlock.textWrapping TextWrapping.NoWrap
                TextBlock.textTrimming TextTrimming.CharacterEllipsis
                TextBlock.foreground (SolidColorBrush(if d.Severity = "error" then look.Error else look.Warning))
            ]
        )
    ]

/// The types a column can be.
let private columnTypes = [| "float"; "int"; "string"; "bool"; "date" |]

/// The form a column's header opens: its name, its unit (a float column's only) and its type, for
/// a column there is or one to add.
let rec private headerView (model: Model) (dispatch: Msg -> unit) (column: int) (shown: bool) : IView =
    let field f = model.Inputs.TryFind f |> Option.defaultValue ""

    let input name (watermark: string) (width: float) : IView =
        TextBox.create [
            TextBox.placeHolderText watermark
            TextBox.width width
            TextBox.text (field name)
            TextBox.onTextChanged ((fun t -> if t <> field name then dispatch (Typed(name, t))), SubPatchOptions.Always)
        ]

    StackPanel.create [
        StackPanel.dock Dock.Top
        StackPanel.isVisible shown
        StackPanel.orientation Orientation.Horizontal
        StackPanel.spacing Tokens.Space.s2
        StackPanel.margin (Thickness(Tokens.Space.s2, Tokens.Space.s1))
        StackPanel.children [
            label (if column < 0 then "New column" else "Column")
            input "header name" "name" 140.0
            ComboBox.create [
                ComboBox.dataItems columnTypes
                ComboBox.selectedIndex (columnTypes |> Array.tryFindIndex ((=) (field "header type")) |> Option.defaultValue 0)
                ComboBox.onSelectedIndexChanged ((fun i -> if i >= 0 then dispatch (Typed("header type", columnTypes.[i]))), SubPatchOptions.Always)
            ]
            if field "header type" = "float" then input "header unit" "unit (V/m, km, ppm…)" 150.0
            Button.create [ Button.content "Apply"; Button.onClick (fun _ -> dispatch ApplyHeader) ]
            if column >= 0 then
                Button.create [
                    Button.content "Remove column"
                    Button.onClick ((fun _ ->
                        match model.Header with
                        | Some(name, i) ->
                            match model.Tables |> List.tryFind (fun s -> s.Table.Name = name) with
                            | Some s when s.Table.Columns.Length > 1 ->
                                dispatch CloseHeader
                                dispatch (TableEdited [ Tambour.Data.TableEdit.removeColumn s.Table i ])
                            | _ -> ()
                        | None -> ()), SubPatchOptions.Always)
                ]
            Button.create [ Button.content "Cancel"; Button.onClick (fun _ -> dispatch CloseHeader) ]
        ]
    ]

/// The form for a float column's uncertainty: each reading's own part and a part shared by every
/// reading, each stated or not, so which applies is a choice and not a default.
and private uncertaintyView (model: Model) (dispatch: Msg -> unit) (c: Tambour.Data.Column) (shown: bool) : IView =
    let field f = model.Inputs.TryFind f |> Option.defaultValue ""
    let unit = if String.IsNullOrEmpty c.Unit then "" else $" [{c.Unit}]"

    let input name (watermark: string) (width: float) : IView =
        TextBox.create [
            TextBox.placeHolderText watermark
            TextBox.width width
            TextBox.text (field name)
            TextBox.onTextChanged ((fun t -> if t <> field name then dispatch (Typed(name, t))), SubPatchOptions.Always)
        ]

    let choice name (items: (string * string) list) : IView =
        ComboBox.create [
            ComboBox.dataItems (items |> List.map snd)
            ComboBox.selectedIndex (items |> List.tryFindIndex (fst >> (=) (field name)) |> Option.defaultValue 0)
            ComboBox.onSelectedIndexChanged ((fun i -> if i >= 0 && fst items.[i] <> field name then dispatch (Typed(name, fst items.[i]))), SubPatchOptions.Always)
        ]

    let spreads =
        [ "standard", "standard uncertainty u"
          "resolution", "resolution: the last digit's step"
          "rectangular", "half-width a, rectangular"
          "triangular", "half-width a, triangular"
          "expanded", "expanded U at a factor k" ]

    let part (prefix: string) (title: string) (kinds: (string * string) list) (tip: string) : IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Horizontal
            StackPanel.spacing Tokens.Space.s2
            StackPanel.children [
                TextBlock.create [ TextBlock.text title; TextBlock.width 190.0; TextBlock.verticalAlignment VerticalAlignment.Center; TextBlock.tip tip ]
                choice prefix kinds
                if field prefix <> "none" && field prefix <> "" then
                    choice (prefix + " spread") spreads
                    if field prefix = "value" then input (prefix + " value") $"value{unit}" 110.0
                    if field (prefix + " spread") = "expanded" then input (prefix + " k") "k" 50.0
                    input (prefix + " source") "what it is (ruler, calibration…)" 220.0
            ]
        ]

    StackPanel.create [
        StackPanel.dock Dock.Top
        StackPanel.isVisible shown
        StackPanel.spacing Tokens.Space.s1
        StackPanel.margin (Thickness(Tokens.Space.s2, Tokens.Space.s1))
        StackPanel.children [
            TextBlock.create [ TextBlock.text $"Uncertainty of {c.Name}{unit}"; TextBlock.fontWeight FontWeight.SemiBold ]
            part
                "u own"
                "Each reading's own"
                [ "none", "none"; "value", "the same for every row"; "column", $"each row's, in {Tambour.Data.Uncertainty.companion c.Name}" ]
                "A new, independent input for every row: a scale's resolution, a meter's ± per reading. It averages down over many readings."
            part
                "u shared"
                "Shared by every reading"
                [ "none", "none"; "value", "stated" ]
                "One input for the whole column: a calibration, a zero offset. It cancels in a difference of two readings and does not average down."
            StackPanel.create [
                StackPanel.orientation Orientation.Horizontal
                StackPanel.spacing Tokens.Space.s2
                StackPanel.children [
                    TextBlock.create [ TextBlock.text "Degrees of freedom"; TextBlock.width 190.0; TextBlock.verticalAlignment VerticalAlignment.Center; TextBlock.tip "Of each reading's own part: blank for a stated (type B) one, n − 1 for a mean of n readings." ]
                    input "u dof" "∞" 80.0
                    Button.create [ Button.content "Apply"; Button.onClick (fun _ -> dispatch ApplyUncertainty) ]
                    Button.create [ Button.content "Cancel"; Button.onClick (fun _ -> dispatch CloseUncertainty) ]
                ]
            ]
        ]
    ]

/// A table's tab: what can be done to it, the header's form when one is open, and its grid.
and private tableView (model: Model) (dispatch: Msg -> unit) (t: Tambour.Data.Table) : IView =
    let look = model.Look

    let glyph (data: string) (colour: Color) : IView =
        Avalonia.FuncUI.DSL.Path.create [
            Shapes.Path.data (Geometry.Parse data)
            Shapes.Path.width Tokens.Height.icon
            Shapes.Path.height Tokens.Height.icon
            Shapes.Path.verticalAlignment VerticalAlignment.Center
            Shapes.Path.stroke (SolidColorBrush colour)
            Shapes.Path.strokeThickness 1.5
            Shapes.Path.strokeLineCap PenLineCap.Round
            Shapes.Path.strokeJoin PenLineJoin.Round
        ]

    let plus = "M8,3.5 V12.5 M3.5,8 H12.5"
    let chevron = "M4.5,6.5 L8,10 L11.5,6.5"

    /// A button of the bar: an icon, a word, and a chevron where it opens a menu.
    let barButton (icon: string option) (word: string) (primary: bool) (menu: (string * Msg) list) (act: Msg option) : IView =
        let fore = if primary then look.Roles.OnAccent else look.Text

        Button.create [
            Button.height Tokens.Height.control
            Button.padding (Thickness(Tokens.Space.s2, 0.0, Tokens.Space.s3, 0.0))
            Button.verticalAlignment VerticalAlignment.Center
            Button.verticalContentAlignment VerticalAlignment.Center
            // One filled button, the bar's action; the others stand on the bar until hovered.
            if primary then
                Button.background (SolidColorBrush look.Roles.AccentFill)
                Button.foreground (SolidColorBrush fore)
            else
                Button.background Brushes.Transparent
            if not menu.IsEmpty then
                Button.contextMenu (
                    ContextMenu.create [
                        ContextMenu.viewItems [
                            for header, msg in menu do
                                MenuItem.create [ MenuItem.header header; MenuItem.onClick ((fun _ -> dispatch msg), SubPatchOptions.Always) ]
                        ]
                    ]
                )
            Button.onClick (
                (fun e ->
                    match act, e.Source with
                    | Some msg, _ -> dispatch msg
                    | None, (:? Control as c) when not (isNull c.ContextMenu) -> c.ContextMenu.Open c
                    | _ -> ()),
                SubPatchOptions.Always
            )
            Button.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing Tokens.Space.s1
                    StackPanel.children [
                        match icon with
                        | Some data -> glyph data fore
                        | None -> ()
                        TextBlock.create [ TextBlock.text word; TextBlock.verticalAlignment VerticalAlignment.Center; TextBlock.foreground (SolidColorBrush fore) ]
                        if not menu.IsEmpty && act.IsNone then glyph chevron look.Dim
                    ]
                ]
            )
        ]

    let selected =
        match model.TableSelection with
        | Some(name, columns) when name = t.Name && not columns.IsEmpty ->
            let names = columns |> List.choose (fun c -> List.tryItem c t.Columns) |> List.map (fun c -> c.Name)
            " · " + String.Join(", ", names) + " selected"
        | _ -> ""

    let layout = model.Layouts.TryFind t.Name |> Option.defaultValue GridLayout.Empty
    let shownCount = t.Columns |> List.filter (fun c -> not (layout.Hidden.Contains c.Name)) |> List.length
    let filter = model.Inputs.TryFind "column filter" |> Option.defaultValue ""

    let laidOut (next: GridLayout) = dispatch (LaidOut(t.Name, next))

    // Every column with a check to show or hide it, filtered by name, and collapsed ones marked.
    let chooser : IView =
        Button.create [
            Button.dock Dock.Right
            Button.height Tokens.Height.control
            Button.margin (Thickness(0.0, 0.0, Tokens.Space.s1, 0.0))
            Button.padding (Thickness(Tokens.Space.s2, 0.0, Tokens.Space.s1, 0.0))
            Button.verticalContentAlignment VerticalAlignment.Center
            Button.background Brushes.Transparent
            Button.tip "Choose the columns shown"
            Button.flyout (
                Flyout.create [
                    Flyout.content (
                        StackPanel.create [
                            StackPanel.width 280.0
                            StackPanel.spacing Tokens.Space.s2
                            StackPanel.children [
                                TextBox.create [
                                    TextBox.placeHolderText "Filter columns"
                                    TextBox.text filter
                                    TextBox.onTextChanged ((fun f -> if f <> filter then dispatch (Typed("column filter", f))), SubPatchOptions.Always)
                                ]
                                ScrollViewer.create [
                                    ScrollViewer.maxHeight (12.0 * Tokens.Height.row)
                                    ScrollViewer.content (
                                        StackPanel.create [
                                            StackPanel.children [
                                                for c in t.Columns do
                                                    if filter = "" || c.Name.Contains(filter, StringComparison.OrdinalIgnoreCase) then
                                                        let shown = not (layout.Hidden.Contains c.Name)

                                                        CheckBox.create [
                                                            CheckBox.isChecked shown
                                                            CheckBox.isEnabled (not shown || shownCount > 1)
                                                            CheckBox.onClick (
                                                                (fun _ ->
                                                                    laidOut { layout with Hidden = (if shown then layout.Hidden.Add c.Name else layout.Hidden.Remove c.Name) }),
                                                                SubPatchOptions.Always
                                                            )
                                                            CheckBox.content (
                                                                StackPanel.create [
                                                                    StackPanel.orientation Orientation.Horizontal
                                                                    StackPanel.spacing Tokens.Space.s2
                                                                    StackPanel.children [
                                                                        TextBlock.create [ TextBlock.text c.Name ]
                                                                        if not (String.IsNullOrEmpty c.Unit) then
                                                                            TextBlock.create [ TextBlock.text c.Unit; TextBlock.fontSize Tokens.Type.small; TextBlock.verticalAlignment VerticalAlignment.Center; TextBlock.foreground (SolidColorBrush look.Dim) ]
                                                                        if layout.Collapsed.Contains c.Name then
                                                                            TextBlock.create [ TextBlock.text "collapsed"; TextBlock.fontSize Tokens.Type.small; TextBlock.verticalAlignment VerticalAlignment.Center; TextBlock.foreground (SolidColorBrush look.Dim) ]
                                                                    ]
                                                                ]
                                                            )
                                                        ]
                                            ]
                                        ]
                                    )
                                ]
                                DockPanel.create [
                                    DockPanel.children [
                                        Button.create [
                                            Button.dock Dock.Right
                                            Button.content "Show all"
                                            Button.background Brushes.Transparent
                                            Button.onClick ((fun _ -> laidOut { layout with Hidden = Set.empty; Collapsed = Set.empty }), SubPatchOptions.Always)
                                        ]
                                        TextBlock.create [
                                            TextBlock.text $"{shownCount} of {t.Columns.Length} shown"
                                            TextBlock.verticalAlignment VerticalAlignment.Center
                                            TextBlock.fontSize Tokens.Type.small
                                            TextBlock.foreground (SolidColorBrush look.Dim)
                                        ]
                                    ]
                                ]
                            ]
                        ]
                    )
                ]
            )
            Button.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing Tokens.Space.s1
                    StackPanel.children [
                        glyph "M2.5,3 H13.5 V13 H2.5 Z M6.17,3 V13 M9.83,3 V13" look.Text
                        TextBlock.create [ TextBlock.text "Columns"; TextBlock.verticalAlignment VerticalAlignment.Center ]
                        TextBlock.create [ TextBlock.text $"{shownCount} of {t.Columns.Length}"; TextBlock.verticalAlignment VerticalAlignment.Center; TextBlock.foreground (SolidColorBrush look.Dim) ]
                        glyph chevron look.Dim
                    ]
                ]
            )
        ]

    DockPanel.create [
        DockPanel.children [
            Border.create [
                Border.dock Dock.Top
                Border.padding (Thickness(Tokens.Space.s3, Tokens.Space.s2))
                Border.borderBrush (SolidColorBrush look.Line)
                Border.borderThickness (Thickness(0.0, 0.0, 0.0, Tokens.border))
                Border.child (
                    DockPanel.create [
                        DockPanel.children [
                            Button.create [
                                Button.dock Dock.Right
                                Button.width Tokens.Height.control
                                Button.height Tokens.Height.control
                                Button.padding (Thickness 0.0)
                                Button.background Brushes.Transparent
                                Button.horizontalContentAlignment HorizontalAlignment.Center
                                Button.verticalContentAlignment VerticalAlignment.Center
                                Button.tip "More: rename, duplicate, remove the table"
                                Button.contextMenu (
                                    ContextMenu.create [
                                        ContextMenu.viewItems [
                                            MenuItem.create [ MenuItem.header "_Rename…"; MenuItem.onClick ((fun _ -> dispatch (RenameTable t.Name)), SubPatchOptions.Always) ]
                                            MenuItem.create [ MenuItem.header "_Duplicate"; MenuItem.onClick ((fun _ -> dispatch (DuplicateTable t.Name)), SubPatchOptions.Always) ]
                                            MenuItem.create [ MenuItem.header "Re_move table"; MenuItem.onClick ((fun _ -> dispatch (RemoveTable t.Name)), SubPatchOptions.Always) ]
                                        ]
                                    ]
                                )
                                Button.onClick (
                                    (fun e ->
                                        match e.Source with
                                        | :? Control as c when not (isNull c.ContextMenu) -> c.ContextMenu.Open c
                                        | _ -> ()),
                                    SubPatchOptions.Always
                                )
                                Button.content (
                                    Avalonia.FuncUI.DSL.Path.create [
                                        Shapes.Path.data (Geometry.Parse "M2.25,8 A1.25,1.25 0 1 1 2.26,8 Z M6.75,8 A1.25,1.25 0 1 1 6.76,8 Z M11.25,8 A1.25,1.25 0 1 1 11.26,8 Z")
                                        Shapes.Path.fill (SolidColorBrush look.Text)
                                        Shapes.Path.width Tokens.Height.icon
                                        Shapes.Path.height Tokens.Height.icon
                                    ]
                                )
                            ]
                            chooser
                            StackPanel.create [
                                StackPanel.dock Dock.Left
                                StackPanel.orientation Orientation.Horizontal
                                StackPanel.spacing Tokens.Space.s2
                                StackPanel.children [
                                    barButton (Some plus) "Column" false [] (Some(EditHeader(t.Name, -1 - t.Columns.Length)))
                                    barButton
                                        (Some plus)
                                        "Rows"
                                        false
                                        [ for n in [ 1; 10; 100 ] ->
                                              (if n = 1 then "Add 1 row" else $"Add {n} rows"), TableEdited [ Tambour.Data.TableEdit.addRows t t.Rows n ] ]
                                        None
                                    Border.create [
                                        Border.width Tokens.border
                                        Border.height Tokens.Height.icon
                                        Border.verticalAlignment VerticalAlignment.Center
                                        Border.background (SolidColorBrush look.Line)
                                    ]
                                    Border.create [
                                        Border.tip "Plot selected columns (Ctrl+Shift+P)"
                                        Border.child (barButton (Some "M2.5,2.5 V13.5 H13.5 M5,10 L8,6.5 L10,8.5 L13.5,4.5") "Plot" true [] (Some PlotSelected))
                                    ]
                                ]
                            ]
                            // What the table holds and what is selected, in the room left, cut short there.
                            TextBlock.create [
                                TextBlock.text $"{t.Rows} rows · {t.Columns.Length} columns{selected}"
                                TextBlock.verticalAlignment VerticalAlignment.Center
                                TextBlock.margin (Thickness(Tokens.Space.s3, 0.0, Tokens.Space.s2, 0.0))
                                TextBlock.foreground (SolidColorBrush look.Dim)
                                TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                TextBlock.tip "Right-click, or the Table menu, for what can be done to cells, rows and columns; Ctrl+click or Alt+drag in a figure picks rows."
                            ]
                        ]
                    ]
                )
            ]
            // Always there, and hidden when no header is being edited, so the grid after it keeps its
            // place among the children and is not made again.
            match model.Header with
            | Some(name, column) when name = t.Name -> headerView model dispatch column true
            | _ -> headerView model dispatch -1 false
            match model.Declaring with
            | Some(name, column) when name = t.Name && column < t.Columns.Length -> uncertaintyView model dispatch t.Columns.[column] true
            | _ -> uncertaintyView model dispatch { Name = ""; Unit = null; Values = Tambour.Data.Floats [||]; Uncertainty = None } false
            Sheet.create [
                Sheet.table t
                Sheet.marked (match model.Marked with Some(name, rows) when name = t.Name -> rows | _ -> Set.empty)
                Sheet.onSelectionChanged t.Name (fun columns -> dispatch (TableSelected(t.Name, columns)))
                Sheet.onEdited (TableEdited >> dispatch)
                Sheet.onRefused (fun why -> dispatch (Failed(FormatException why)))
                Sheet.onHeaderActivated t.Name (fun column -> dispatch (EditHeader(t.Name, column)))
                Sheet.onInsertColumnAt t.Name (fun at -> dispatch (EditHeader(t.Name, -1 - at)))
                Sheet.onUncertaintyOf t.Name (fun column -> dispatch (DeclareUncertainty(t.Name, column)))
                Sheet.layout (model.Layouts.TryFind t.Name |> Option.defaultValue GridLayout.Empty)
                Sheet.onLayoutChanged t.Name (fun l -> dispatch (LaidOut(t.Name, l)))
            ]
        ]
    ]

/// An action of the window's: its menu and its name there, its shortcut and any other keys that do
/// the same, the message it sends, and whether it can be taken now. The menus, the toolbar and
/// the keys are all made from these, so a shortcut always does what its menu entry does.
type Command =
    { Menu: string
      Header: string
      Gesture: KeyGesture option
      Also: KeyGesture list
      Msg: Msg
      Enabled: Model -> bool
      /// Whether its keys act only while a table's grid has the focus (Ctrl+C there copies cells,
      /// and in the editor text).
      InGrid: bool
      /// Whether its keys act only while the script's editor has the focus (F2 there renames,
      /// and in the grid edits a cell).
      InEditor: bool }

/// Whether a figure action can be done to the figure shown: the language service has said so.
let private canAct (kind: string) (m: Model) =
    m.Actions |> Array.exists (fun o -> o.Kind = kind && o.Outcome <> "refused")

/// A figure action as a message: one with no text to type, or a choice made in the command's name.
let private act kind (text: string) = Act { Kind = kind; Text = text; Lo = 0.0; Hi = 0.0 }

/// This machine's time zone by its id, where the id is one a script can name.
let private hereZone =
    let id = TimeZoneInfo.Local.Id
    if id.Contains "/" then Some id else None

/// The menus, in the menu bar's order.
let menus = [ "_File"; "_Edit"; "_Run"; "F_igure"; "_Table"; "_View"; "_Help" ]

let commands: Command list =
    let always (_: Model) = true

    let c menu header (keys: string) (also: string list) msg enabled =
        { Menu = menu
          Header = header
          Gesture = (if keys = "" then None else Some(KeyGesture.Parse keys))
          Also = also |> List.map KeyGesture.Parse
          Msg = msg
          Enabled = enabled
          InGrid = false
          InEditor = false }

    [ c "_File" "_New script" "Ctrl+N" [] NewScript always
      c "_File" "New _workspace" "Ctrl+Shift+N" [] NewWorkspace always
      c "_File" "_Open…" "Ctrl+O" [] (ChooseOpen false) always
      c "_File" "Open _folder…" "Ctrl+Shift+O" [] (ChooseOpen true) always
      c "_File" "_Save" "Ctrl+S" [] Save always
      c "_File" "Save _as…" "Ctrl+Shift+S" [] ChooseSaveAs always
      c "_File" "Save a_ll" "Ctrl+Alt+S" [] SaveAll always
      c "_File" "_Close tab" "Ctrl+W" [] CloseTab always
      c "_File" "Close _project" "" [] CloseProject (fun m -> m.Project.IsSome)
      c "_File" "Rena_me script…" "" [] RenameScript (fun m -> m.Path.IsSome)
      c "_File" "_Duplicate script" "" [] DuplicateScript (fun m -> m.Path.IsSome)
      c "_File" "Dele_te script…" "" [] DeleteScript (fun m -> m.Path.IsSome)
      c "_File" "Reveal in file _manager" "" [] RevealScript (fun m -> m.Path.IsSome)
      c "_File" "_Export figure…" "Ctrl+E" [] ChooseExport (fun m -> not (isNull m.Picture) && m.Gallery.Viewing.IsNone)
      c "_File" "Export as fo_lder…" "" [] ChooseExportFolder (fun m -> m.Project.IsSome)
      c "_File" "_Quit" "Ctrl+Q" [] Quit always
      c "_Edit" "_Undo" "Ctrl+Z" [] Undo (fun m -> not m.History.Done.IsEmpty)
      c "_Edit" "_Redo" "Ctrl+Y" [ "Ctrl+Shift+Z" ] Redo (fun m -> not m.History.Undone.IsEmpty)
      { c "_Edit" "_Complete" "Ctrl+Space" [] (AtCaret EditorCommand.Complete) always with InEditor = true }
      { c "_Edit" "Re_name symbol…" "F2" [ "Shift+F6" ] (AtCaret EditorCommand.Rename) always with InEditor = true }
      { c "_Edit" "Show _fixes" "Ctrl+OemPeriod" [ "Alt+Enter" ] (AtCaret EditorCommand.ShowFixes) always with InEditor = true }
      { c "_Edit" "Go to _definition" "F12" [ "Ctrl+B" ] (AtCaret EditorCommand.GoToDefinition) always with InEditor = true }
      { c "_Edit" "Co_mment lines" "Ctrl+OemQuestion" [ "Ctrl+Divide" ] (AtCaret EditorCommand.Comment) always with InEditor = true }
      c "_Edit" "Go _back" "Alt+Left" [ "Ctrl+Alt+Left" ] GoBack (fun m -> not m.Back.IsEmpty)
      c "_Edit" "_Preferences…" "Ctrl+OemComma" [] OpenPreferences always
      c "_Run" "_Run" "F5" [ "Ctrl+Enter"; "Shift+F10"; "Ctrl+F5" ] Run always
      c "_Run" "_Cancel" "Escape" [ "Ctrl+F2" ] Cancel (fun m -> m.Running || m.Exporting.IsSome || m.FullView || m.Displaying.IsSome)
      c "F_igure" "_Previous figure" "" [] (StepEntry -1) (fun m -> not m.Gallery.Entries.IsEmpty)
      c "F_igure" "_Next figure" "" [] (StepEntry 1) (fun m -> not m.Gallery.Entries.IsEmpty)
      c "F_igure" "_Save figure image…" "" [] (SaveImage None) (fun m -> m.Gallery.Viewing.IsSome || not (isNull m.Picture))
      c "F_igure" "_Copy figure image" "" [] (CopyImage None) (fun m -> m.Gallery.Viewing.IsSome || not (isNull m.Picture))
      c "F_igure" "Save all _images…" "" [] SaveAllImages (fun m -> not m.Gallery.Entries.IsEmpty)
      c "F_igure" "_Delete figure" "" [] (DeleteEntry None) (fun m -> (Gallery.shownIndex (scriptName m) m.Selected m.Gallery).IsSome)
      c "F_igure" "Delete _all figures" "" [] ClearEntries (fun m -> not m.Gallery.Entries.IsEmpty)
      c "F_igure" "Figure _history" "" [] ToggleHistory always
      c "F_igure" "Zoom to _fit" "" [] (SetFit true) (fun m -> m.Gallery.Viewing.IsSome || m.Displaying.IsSome)
      c "F_igure" "Ac_tual size" "" [] (SetFit false) (fun m -> m.Gallery.Viewing.IsSome || m.Displaying.IsSome)
      // What the actions panel does, written into the script: here too, so Find action finds them.
      c "F_igure" "Log y axis" "" [] (act "log y" "") (canAct "log y")
      c "F_igure" "Logit y axis" "" [] (act "logit y" "") (canAct "logit y")
      c "F_igure" "Asinh y axis" "" [] (act "asinh y" "") (canAct "asinh y")
      c "F_igure" "Time on x axis, UTC" "" [] (act "time x" "utc") (canAct "time x")
      c "F_igure" "Time on x axis, local" "" [] (act "time x" "local") (canAct "time x")
      if hereZone.IsSome then
          c "F_igure" $"Time on x axis, {hereZone.Value}" "" [] (act "time x" hereZone.Value) (canAct "time x")
      c "F_igure" "Log colour axis" "" [] (act "log colour" "") (canAct "log colour")
      c "F_igure" "Colorbar below" "" [] (act "colorbar below" "") (canAct "colorbar below")
      c "F_igure" "Rasterise layers" "" [] (act "rasterize" "") (canAct "rasterize")
      c "F_igure" "Fit to the data" "" [] (act "fit" "") (canAct "fit")
      c "_Table" "_New table" "Ctrl+T" [] NewTable always
      c "_Table" "_Import table…" "Ctrl+Shift+I" [] ChooseImport always
      c "_Table" "_Copy a table from another tab…" "" [] ChooseCopyTable always
      c "_Table" "_Rename table…" "" [] RenameShownTable (fun m -> m.Tab > 0)
      c "_Table" "D_uplicate table" "" [] DuplicateShownTable (fun m -> m.Tab > 0)
      c "_Table" "_Plot selected columns" "Ctrl+Shift+P" [] PlotSelected (fun m -> m.TableSelection.IsSome)
      for kind, header, keys in GridCommand.all do
          { c "_Table" header keys [] (Grid kind) (fun m -> m.Tab > 0) with InGrid = true }
      c "_View" "_Problems" "Ctrl+Shift+M" [ "Alt+D6" ] (ToggleBottomTab 0) always
      c "_View" "_Output" "Ctrl+Shift+U" [ "Alt+D4" ] (ToggleBottomTab 1) always
      c "_View" "_Variables" "" [] (ToggleBottomTab 2) always
      c "_View" "_Bottom panel" "Ctrl+J" [] ToggleBottom always
      c "_View" "_Actions" "Ctrl+Shift+A" [] ToggleActions always
      c "_View" "Fi_gure" "" [] ToggleFigure always
      c "_View" "Figure _list" "" [] ToggleFigures always
      c "_View" "Figure in a _window" "" [] ToggleFigureWindow (fun m -> not m.FigureWindow)
      c "_View" "_Dock figure" "" [] ToggleFigureWindow (fun m -> m.FigureWindow)
      c "_View" "_Main menu as a bar" "" [] ToggleMenuBar always
      c "_View" "_Files" "Ctrl+Shift+E" [ "Alt+D1" ] ToggleFiles (fun m -> m.Project.IsSome)
      c "_View" "F_ull view" "Ctrl+Shift+F" [] ToggleFullView (fun m -> not m.FigureWindow)
      c "_View" "_Next tab" "Ctrl+Tab" [] (CycleTab 1) always
      c "_View" "Pre_vious tab" "Ctrl+Shift+Tab" [] (CycleTab -1) always
      c "_View" "Move tab to a _new window" "" [] DetachTab always
      c "_Help" "Find _action…" "F1" [] FindAction always
      c "_Help" "_About Tambour" "" [] About always ]

/// PyCharm's keys for the commands PyCharm has, as JetBrains' reference card for Windows and
/// Linux gives them (Redo, Rerun and the tool windows' numbers as PyCharm has them besides); none
/// where PyCharm gives the command's own key to something else and has none for it. A command not
/// named keeps its own keys: Tambour's table, whose keys PyCharm spends on what Tambour has not.
let pycharmKeys: Map<string, string list> =
    Map.ofList
        [ "_New script", [ "Ctrl+Alt+Shift+Insert" ]
          // Ctrl+Shift+N goes to a file in PyCharm.
          "New _workspace", []
          "_Open…", []
          "Save a_ll", []
          "_Close tab", [ "Ctrl+F4" ]
          "_Export figure…", []
          "_Quit", []
          "_Redo", [ "Ctrl+Shift+Z" ]
          "Re_name symbol…", [ "Shift+F6" ]
          "Show _fixes", [ "Alt+Enter" ]
          "Go to _definition", [ "Ctrl+B" ]
          "Go _back", [ "Ctrl+Alt+Left" ]
          "_Preferences…", [ "Ctrl+Alt+S" ]
          "_Run", [ "Shift+F10"; "Ctrl+F5" ]
          "_Cancel", [ "Ctrl+F2" ]
          "_Problems", [ "Alt+D6" ]
          "_Output", [ "Alt+D4" ]
          "_Bottom panel", []
          "_Actions", []
          "_Files", [ "Alt+D1" ]
          "F_ull view", [ "Ctrl+Shift+F12" ]
          "_Next tab", [ "Alt+Right"; "Ctrl+Tab" ]
          "Pre_vious tab", [ "Alt+Left"; "Ctrl+Shift+Tab" ]
          "Find _action…", [ "Ctrl+Shift+A" ] ]

/// A command's keys in a keymap, before the user's changes: the shortcut first.
let keymapKeys (keymap: Preferences.Keymap) (c: Command) : KeyGesture list =
    match keymap, pycharmKeys.TryFind c.Header with
    | Preferences.PyCharm, Some keys -> keys |> List.map KeyGesture.Parse
    | _ -> Option.toList c.Gesture @ c.Also

/// A command's keys now: as the user changed them in the preferences, or the keymap's.
let gesturesOf (c: Command) =
    match Preferences.Live.Current.Keys.TryFind c.Header with
    | Some "" -> []
    | Some k -> (try [ KeyGesture.Parse k ] with _ -> [])
    | None -> keymapKeys Preferences.Live.Current.Keymap c

/// A tip with the command's shortcut now, as the menus show it: "Close tab (Ctrl+F4)".
let tipOf (text: string) (header: string) =
    match commands |> List.tryFind (fun c -> c.Header = header) |> Option.bind (gesturesOf >> List.tryHead) with
    | Some g ->
        let keys = g.ToString("p", null)
        $"{text} ({keys})"
    | None -> text

/// The command a key and its modifiers take, if one does.
let commandFor (key: Key) (modifiers: KeyModifiers) =
    commands
    |> List.tryFind (fun c -> gesturesOf c |> List.exists (fun g -> g.Key = key && g.KeyModifiers = modifiers))

let private commandNamed (header: string) = commands |> List.find (fun c -> c.Header = header)

/// A command's name as read, without its access key's mark or its ellipsis.
let plainName (header: string) = header.Replace("_", "").TrimEnd('…')

/// Words a command is also found by: what PyCharm calls it, where that differs.
let private alsoCalled =
    Map.ofList
        [ "_Preferences…", "settings options"
          "_Cancel", "stop"
          "_Run", "rerun execute"
          "Show _fixes", "context actions intentions quick fix"
          "Re_name symbol…", "refactor"
          "Go to _definition", "declaration navigate"
          "Go _back", "navigate back"
          "_Close tab", "close editor"
          "F_ull view", "hide all tool windows"
          "Figure _list", "plots"
          "_Variables", "explorer values watch inspect data"
          "Fi_gure", "plot pane side collapse hide show"
          "Figure _history", "plots earlier runs previous"
          "Figure in a _window", "plot detach undock float floating separate second screen monitor display"
          "_Dock figure", "plot attach reattach dock pin back main window"
          "_Delete figure", "close plot"
          "Delete _all figures", "close all plots"
          "Save all _images…", "save all plots"
          "_Save figure image…", "save as image plot"
          "_Copy figure image", "copy plot"
          "_Problems", "tool window"
          "_Output", "run tool window console"
          "_Files", "project tool window"
          "_Export figure…", "save plot pdf svg png"
          "Co_mment lines", "line comment"
          "Log y axis", "scale logarithmic"
          "Logit y axis", "scale probability"
          "Asinh y axis", "scale symlog signed"
          "Time on x axis, UTC", "date calendar zone dates"
          "Time on x axis, local", "date calendar zone dates"
          "Log colour axis", "color scale colorbar norm logarithmic"
          "Colorbar below", "colour color bar legend"
          "Rasterise layers", "rasterize raster image vector pdf svg"
          "Fit to the data", "fit curve regression" ]

/// The commands a query finds, best first: those whose name begins with it, then those with a word
/// that does, then those whose name, menu or other names hold it; every word of the query must be
/// found. In the order of the menus within each kind.
let matchingCommands (query: string) : Command list =
    let words = query.Trim().ToLowerInvariant().Split(' ', StringSplitOptions.RemoveEmptyEntries)
    let index = commands |> List.mapi (fun i c -> c.Header, i) |> Map.ofList

    let rank (c: Command) =
        let name = (plainName c.Header).ToLowerInvariant()
        let all = $"{name} {(plainName c.Menu).ToLowerInvariant()} {alsoCalled.TryFind c.Header |> Option.defaultValue String.Empty}"

        if words.Length = 0 then Some 0
        elif not (words |> Array.forall (fun w -> all.Contains w)) then None
        elif name.StartsWith(String.Join(" ", words)) then Some 0
        elif words |> Array.forall (fun w -> name.Split(' ') |> Array.exists (fun n -> n.StartsWith w)) then Some 1
        else Some 2

    commands
    |> List.choose (fun c -> rank c |> Option.map (fun r -> r, index.[c.Header], c))
    |> List.sortBy (fun (r, i, _) -> r, i)
    |> List.map (fun (_, _, c) -> c)

/// The menu whose access key a key is: `F` for `_File`, `I` for `F_igure`.
let menuWithLetter (key: Key) =
    menus
    |> List.tryFind (fun name ->
        match name.IndexOf '_' with
        | i when i >= 0 && i + 1 < name.Length ->
            match Enum.TryParse<Key>(string (Char.ToUpperInvariant name.[i + 1])) with
            | true, k -> k = key
            | _ -> false
        | _ -> false)

/// A small drawn icon: stroked in a colour, or a solid shape filled with it; faint while it
/// cannot be taken.
let private icon (look: Palette.Look) (data: string) (solid: bool) (colour: Color) (enabled: bool) : IView =
    let colour = if enabled then colour else look.Roles.Faint

    Avalonia.FuncUI.DSL.Path.create [
        Shapes.Path.data (Geometry.Parse data)
        Shapes.Path.width Tokens.Height.icon
        Shapes.Path.height Tokens.Height.icon
        Shapes.Path.verticalAlignment VerticalAlignment.Center
        if solid then
            Shapes.Path.fill (SolidColorBrush colour)
        else
            Shapes.Path.stroke (SolidColorBrush colour)
            Shapes.Path.strokeThickness 1.5
            Shapes.Path.strokeLineCap PenLineCap.Round
            Shapes.Path.strokeJoin PenLineJoin.Round
    ]

let private icons =
    Map.ofList
        [ "_Run", ("M4.5,2.5 L13.5,8 L4.5,13.5 Z", true)
          "_Cancel", ("M3.5,3.5 H12.5 V12.5 H3.5 Z", true)
          "_Undo", ("M5.5,3 L2,6.5 L5.5,10 M2,6.5 H10 A3.75,3.75 0 0 1 10,14 H7", false)
          "_Redo", ("M10.5,3 L14,6.5 L10.5,10 M14,6.5 H6 A3.75,3.75 0 0 0 6,14 H9", false)
          "_Export figure…", ("M8,2 V10 M4.5,5.5 L8,2 L11.5,5.5 M2.5,10 V13.5 H13.5 V10", false)
          "Find _action…", ("M7,2.5 A4.5,4.5 0 1 1 6.99,2.5 Z M10.25,10.25 L13.5,13.5", false)
          "_Preferences…", ("M12.40,6.67 L14.34,6.55 L14.34,9.45 L12.40,9.33 L12.06,10.17 L13.50,11.46 L11.46,13.50 L10.17,12.06 L9.33,12.40 L9.45,14.34 L6.55,14.34 L6.67,12.40 L5.83,12.06 L4.54,13.50 L2.50,11.46 L3.94,10.17 L3.60,9.33 L1.66,9.45 L1.66,6.55 L3.60,6.67 L3.94,5.83 L2.50,4.54 L4.54,2.50 L5.83,3.94 L6.67,3.60 L6.55,1.66 L9.45,1.66 L9.33,3.60 L10.17,3.94 L11.46,2.50 L13.50,4.54 L12.06,5.83 Z M8,6 A2,2 0 1 1 7.99,6 Z", false) ]


/// What a workspace holds that is not on disk, each named as the question before dropping it
/// names it: the script, and each table changed, added or removed since it was last saved.
let unsaved (model: Model) : string list =
    [ if model.Script <> model.Saved then scriptName model

      for p in model.Parked.Values do
          if p.Script <> p.Saved then p.Path |> Option.map Path.GetFileName |> Option.defaultValue "untitled"

      for s in model.Tables do
          match model.SavedTables.TryFind s.Table.Name with
          | Some t when obj.ReferenceEquals(t, s.Table) -> ()
          | _ -> $"the table {s.Table.Name}"

      for name in model.SavedTables.Keys do
          if not (model.Tables |> List.exists (fun s -> s.Table.Name = name)) then
              $"the removal of the table {name}" ]

/// What its tab is called: the bundle's name where it is one, the script's otherwise.
let workspaceName (model: Model) =
    match model.Bundle, model.Project with
    | Some file, _ -> Path.GetFileNameWithoutExtension file
    // A folder workspace of several scripts is its folder; of one, its script, as before.
    | None, Some dir when (openScripts model).Length > 1 -> Path.GetFileName dir
    | None, _ -> scriptName model

/// What a workspace's directory is called where it is shown: the bundle's file it was unpacked
/// from, not its cache's name, or the directory's own.
let folderName (bundle: string option) (dir: string) =
    match bundle with
    | Some file -> Path.GetFileName file
    | None -> Path.GetFileName dir

/// The window's title: the script's name, and its bundle's, marked while anything is unsaved.
let title (model: Model) =
    let mark = if (unsaved model).IsEmpty then "" else " •"

    match model.Bundle with
    | Some file -> $"{scriptName model} in {Path.GetFileName file}{mark} — Tambour"
    | None when (openScripts model).Length > 1 && model.Project.IsSome -> $"{scriptName model} in {Path.GetFileName model.Project.Value}{mark} — Tambour"
    | None -> $"{scriptName model}{mark} — Tambour"

/// The figure list's thumbnails, decoded once per picture and dropped with it.
let private thumbnails = System.Runtime.CompilerServices.ConditionalWeakTable<byte[], Avalonia.Media.Imaging.Bitmap>()

let private thumbnailOf (png: byte[]) =
    thumbnails.GetValue(
        png,
        fun png ->
            use stream = new MemoryStream(png)
            // Twice the list's width, so it is sharp at a scaling of 2.
            Avalonia.Media.Imaging.Bitmap.DecodeToWidth(stream, int (2.0 * Tokens.Width.figures), Avalonia.Media.Imaging.BitmapInterpolationMode.HighQuality)
    )

/// The earlier picture on screen, whole: one at a time, as only one is shown.
let mutable private shownImage: (byte[] * Avalonia.Media.Imaging.Bitmap) option = None

let private imageFor (png: byte[]) =
    match shownImage with
    | Some(p, b) when obj.ReferenceEquals(p, png) -> b
    | _ ->
        use stream = new MemoryStream(png)
        let b = new Avalonia.Media.Imaging.Bitmap(stream)
        shownImage <- Some(png, b)
        b

/// Where the reader is, as PyCharm's breadcrumb says it: the workspace where it has a name of its
/// own, the script, and the figure on screen (an earlier one by its run).
let breadcrumb (model: Model) : string list =
    let workspace = workspaceName model
    let script = scriptName model

    let figure =
        match model.Gallery.Viewing |> Option.bind (fun id -> Gallery.tryFind id model.Gallery) with
        | Some e -> Some $"{e.Name}, run {e.Run}"
        | None -> Array.tryItem model.Selected model.Figures |> Option.map (fun f -> f.Name)

    [ if workspace <> script && workspace + ".fsx" <> script then workspace
      script
      match figure with
      | Some f -> f
      | None -> () ]

/// Whether a view is being drawn into its controls now. A selection the drawing moves is the
/// model's own, not one the user made: told back as a message, it would draw again, and two such
/// moves queued together would go on answering each other.
let mutable private drawing = false

/// The window's view and the figure's side, which is drawn in the window's right column or, out
/// in a window of its own, there.
let views (env: Env) (model: Model) (dispatch: Msg -> unit) : IView * IView =
    let look = model.Look
    let brush (c: Color) = SolidColorBrush c

    let output =
        String.Join("\n", model.Diagnostics |> Array.map diagnosticLine)
        + (if model.Diagnostics.Length > 0 && model.Output.Length > 0 then "\n" else "")
        + model.Output

    let menuItem (command: Command) : IView =
        MenuItem.create [
            MenuItem.header command.Header
            MenuItem.inputGesture (gesturesOf command |> List.tryHead |> Option.toObj)
            MenuItem.isEnabled (command.Enabled model)
            MenuItem.onClick ((fun _ -> dispatch command.Msg), SubPatchOptions.Always)
        ]

    let themeItem (theme: Preferences.Theme) (header: string) : IView =
        MenuItem.create [
            MenuItem.header header
            MenuItem.toggleType MenuItemToggleType.Radio
            MenuItem.groupName "theme"
            MenuItem.isChecked (model.Theme = theme)
            MenuItem.onClick ((fun _ -> dispatch (ChooseTheme theme)), SubPatchOptions.Always)
        ]

    /// The menus, each a menu item: in the bar, or under ☰.
    let menuItems : IView list =
        [
            for name in menus do
                MenuItem.create [
                    MenuItem.header name
                    MenuItem.viewItems [
                        for command in commands |> List.filter (fun c -> c.Menu = name) do
                            match command.Msg with
                            | Grid kind when kind = GridCommand.Copy || GridCommand.startsGroup kind -> Separator.create []
                            | Act { Kind = "log y" } -> Separator.create []
                            | _ -> ()

                            menuItem command

                            if command.Msg = ChooseOpen true then
                                MenuItem.create [
                                    MenuItem.header "Open _recent"
                                    MenuItem.isEnabled (not model.Recent.IsEmpty)
                                    MenuItem.viewItems [
                                        for path in model.Recent do
                                            MenuItem.create [
                                                MenuItem.header path
                                                // Gone from disk: shown, not taken.
                                                MenuItem.isEnabled (File.Exists path || Directory.Exists path)
                                                MenuItem.onClick ((fun _ -> dispatch (OpenTab path)), SubPatchOptions.Always)
                                            ]
                                        Separator.create []
                                        MenuItem.create [
                                            MenuItem.header "Remove _missing"
                                            MenuItem.onClick ((fun _ -> dispatch (ForgetRecent true)), SubPatchOptions.Always)
                                        ]
                                        MenuItem.create [
                                            MenuItem.header "_Clear"
                                            MenuItem.onClick ((fun _ -> dispatch (ForgetRecent false)), SubPatchOptions.Always)
                                        ]
                                    ]
                                ]
                        if name = "_View" then
                            Separator.create []
                            MenuItem.create [
                                MenuItem.header "_Theme"
                                MenuItem.viewItems [
                                    themeItem Preferences.Light "_Light"
                                    themeItem Preferences.Dark "_Dark"
                                    themeItem Preferences.FollowSystem "Follow _system"
                                ]
                            ]
                    ]
                ]
        ]

    let menuBar =
        Menu.create [
            Menu.verticalAlignment VerticalAlignment.Center
            Menu.viewItems (
                if model.MenuBar then
                    menuItems
                else
                    // PyCharm's main menu: one button that holds them all; Alt and a menu's
                    // letter still opens that menu.
                    [ MenuItem.create [
                          MenuItem.name "main menu"
                          MenuItem.header (icon look "M2.5,4 H13.5 M2.5,8 H13.5 M2.5,12 H13.5" false look.Text true)
                          MenuItem.tip "Main menu"
                          MenuItem.viewItems menuItems
                      ] ]
            )
        ]

    /// A command's button on the bar: its icon alone, or with a word beside it.
    let tool (header: string) (word: string option) : IView =
        let command = commandNamed header
        let data, solid = icons.[header]
        let enabled = command.Enabled model
        let name = header.Replace("_", "").TrimEnd('…')
        let colour = if header = "_Run" then look.Roles.Success else look.Text

        Button.create [
            match word with
            | None ->
                Button.content (icon look data solid colour enabled)
                Button.width Tokens.Height.control
                Button.padding (Thickness 0.0)
            | Some word ->
                Button.content (
                    StackPanel.create [
                        StackPanel.orientation Orientation.Horizontal
                        StackPanel.spacing Tokens.Space.s1
                        StackPanel.children [
                            icon look data solid colour enabled
                            TextBlock.create [ TextBlock.text word; TextBlock.verticalAlignment VerticalAlignment.Center ]
                        ]
                    ]
                )
                Button.padding (Thickness(Tokens.Space.s2, 0.0, Tokens.Space.s3, 0.0))
            Button.height Tokens.Height.control
            Button.verticalAlignment VerticalAlignment.Center
            Button.horizontalContentAlignment HorizontalAlignment.Center
            Button.verticalContentAlignment VerticalAlignment.Center
            Button.isEnabled enabled
            Button.background Brushes.Transparent
            Button.tip (match gesturesOf command with g :: _ -> $"""{name} ({g.ToString("p", null)})""" | [] -> name)
            Button.onClick ((fun _ -> dispatch command.Msg), SubPatchOptions.Always)
        ]

    // One bar: the menus at its left; at its right what runs, Find action and the preferences.
    /// The run widget, as PyCharm's main toolbar has it at its right: what runs, Run and Stop.
    let runWidget : IView =
        Border.create [
            Border.dock Dock.Right
            Border.verticalAlignment VerticalAlignment.Center
            Border.background (brush look.Roles.Hover)
            Border.cornerRadius (CornerRadius Tokens.Radius.md)
            Border.padding (Thickness(Tokens.Space.s3, 0.0, Tokens.Space.s1, 0.0))
            Border.child (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing Tokens.Space.s1
                    StackPanel.children [
                        TextBlock.create [
                            TextBlock.text (scriptName model)
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.margin (Thickness(0.0, 0.0, Tokens.Space.s2, 0.0))
                            TextBlock.maxWidth Tokens.Width.files
                            TextBlock.textTrimming TextTrimming.CharacterEllipsis
                        ]
                        tool "_Run" None
                        tool "_Cancel" None
                    ]
                ]
            )
        ]

    let toolbar =
        Border.create [
            Border.dock Dock.Top
            Border.height Tokens.Height.toolbar
            Border.background (brush look.Surface)
            Border.borderBrush (brush look.Line)
            Border.borderThickness (Thickness(0.0, 0.0, 0.0, Tokens.border))
            Border.child (
                DockPanel.create [
                    DockPanel.margin (Thickness(Tokens.Space.s2, 0.0))
                    DockPanel.children [
                        // At the right, as in PyCharm: Find action, then the preferences.
                        StackPanel.create [
                            DockPanel.dock Dock.Right
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing Tokens.Space.s1
                            StackPanel.margin (Thickness(Tokens.Space.s2, 0.0, 0.0, 0.0))
                            StackPanel.children [ tool "Find _action…" None; tool "_Preferences…" None ]
                        ]
                        runWidget
                        StackPanel.create [
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing Tokens.Space.s1
                            StackPanel.children [
                                menuBar
                                ComboBox.create [
                                    ComboBox.minWidth 140.0
                                    ComboBox.margin (Thickness(Tokens.Space.s2, 0.0, 0.0, 0.0))
                                    ComboBox.verticalAlignment VerticalAlignment.Center
                                    ComboBox.isVisible (model.Figures.Length > 1 && not model.FiguresOpen)
                                    ComboBox.tip "the figure shown"
                                    ComboBox.dataItems (model.Figures |> Array.map (fun f -> f.Name))
                                    ComboBox.selectedIndex model.Selected
                                    ComboBox.onSelectedIndexChanged (fun i -> if not drawing then dispatch (Select i))
                                ]
                                TextBlock.create [
                                    TextBlock.text model.ActionNote
                                    TextBlock.margin (Thickness(Tokens.Space.s2, 0.0, 0.0, 0.0))
                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                    TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                    TextBlock.foreground (brush (if model.ActionNote.Contains "whole expression" || model.ActionNote.StartsWith "not done" then look.Warning else look.Dim))
                                ]
                            ]
                        ]
                    ]
                ]
            )
        ]

    let problems = problemsOf model
    let errors = problems |> Array.filter (fun d -> d.Severity = "error") |> Array.length
    let warnings = problems.Length - errors

    let statusText (text: string) (colour: Color) : IView =
        TextBlock.create [
            TextBlock.text text
            TextBlock.fontSize Tokens.Type.small
            TextBlock.lineHeight Tokens.Type.smallLine
            TextBlock.verticalAlignment VerticalAlignment.Center
            TextBlock.foreground (brush colour)
        ]

    let statusBar =
        Border.create [
            Border.dock Dock.Bottom
            Border.height Tokens.Height.status
            Border.background (brush look.Surface)
            Border.borderBrush (brush look.Line)
            Border.borderThickness (Thickness(0.0, Tokens.border, 0.0, 0.0))
            Border.child (
                DockPanel.create [
                    DockPanel.margin (Thickness(Tokens.Space.s3, 0.0))
                    DockPanel.children [
                        StackPanel.create [
                            StackPanel.dock Dock.Right
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing Tokens.Space.s4
                            StackPanel.children [
                                Button.create [
                                    Button.padding (Thickness 0.0)
                                    Button.minHeight 0.0
                                    Button.verticalAlignment VerticalAlignment.Center
                                    Button.background Brushes.Transparent
                                    Button.tip (tipOf "show the problems" "_Problems")
                                    Button.onClick ((fun _ -> dispatch (ShowBottom 0)), SubPatchOptions.Always)
                                    Button.content (
                                        statusText
                                            (match errors, warnings with
                                             | 0, 0 -> "no problems"
                                             | e, 0 -> $"""{e} error{if e = 1 then "" else "s"}"""
                                             | 0, w -> $"""{w} warning{if w = 1 then "" else "s"}"""
                                             | e, w -> $"""{e} error{if e = 1 then "" else "s"}, {w} warning{if w = 1 then "" else "s"}""")
                                            (if errors > 0 then look.Error elif warnings > 0 then look.Warning else look.Dim)
                                    )
                                ]
                                statusText $"Ln {fst model.Caret}, Col {snd model.Caret}" look.Dim
                                statusText $"Marey {Project.mareyVersion}" look.Dim
                            ]
                        ]
                        // At the left, where PyCharm has its breadcrumb: the workspace, the
                        // script, the figure on screen.
                        StackPanel.create [
                            StackPanel.dock Dock.Left
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing Tokens.Space.s1
                            StackPanel.children [
                                for i, crumb in List.indexed (breadcrumb model) do
                                    if i > 0 then statusText "›" look.Roles.Faint
                                    statusText crumb (if i = 0 then look.Text else look.Dim)
                            ]
                        ]
                        // What is under way and what the last thing done came to, beside the
                        // rest at the right, as PyCharm shows its background tasks.
                        StackPanel.create [
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.horizontalAlignment HorizontalAlignment.Right
                            StackPanel.margin (Thickness(Tokens.Space.s4, 0.0))
                            StackPanel.children [
                                // Something under way, a run or an export, which Cancel ends.
                                ProgressBar.create [
                                    ProgressBar.isIndeterminate true
                                    ProgressBar.isVisible (model.Running || model.Exporting.IsSome)
                                    ProgressBar.width Tokens.Width.label
                                    ProgressBar.minWidth 0.0
                                    ProgressBar.height Tokens.Space.s1
                                    ProgressBar.minHeight 0.0
                                    ProgressBar.verticalAlignment VerticalAlignment.Center
                                    ProgressBar.margin (Thickness(0.0, 0.0, Tokens.Space.s2, 0.0))
                                ]
                                statusText model.Status look.Text
                            ]
                        ]
                    ]
                ]
            )
        ]

    /// One of a pane's tabs, with what follows its name inside it, such as its close button: the
    /// accent then runs under both.
    let rec paneTabWith (text: string) (glyph: string option) (count: int option) (selected: bool) (act: unit -> unit) (after: IView option) : IView =
        let underline = 2.0 * Tokens.border
        let accent = if selected then brush look.Accent :> IBrush else Brushes.Transparent

        match after with
        | Some trailing ->
            Border.create [
                Border.height Tokens.Height.paneHeader
                // Transparent, not none: the gap between the name and what follows is the tab's
                // too, to press and to drag it by.
                Border.background Brushes.Transparent
                Border.borderThickness (Thickness(0.0, 0.0, 0.0, underline))
                Border.borderBrush accent
                Border.child (
                    StackPanel.create [
                        StackPanel.orientation Orientation.Horizontal
                        StackPanel.spacing Tokens.Space.s1
                        StackPanel.children [ tabButton text glyph count selected act (Tokens.Height.paneHeader - underline) 0.0 Brushes.Transparent; trailing ]
                    ]
                )
            ]
        | None -> tabButton text glyph count selected act Tokens.Height.paneHeader underline accent

    and tabButton (text: string) (glyph: string option) (count: int option) (selected: bool) (act: unit -> unit) (height: float) (underline: float) (accent: IBrush) : IView =
        Button.create [
            Button.background Brushes.Transparent
            Button.cornerRadius (CornerRadius 0.0)
            Button.padding (Thickness 0.0)
            Button.minHeight 0.0
            Button.height height
            Button.borderThickness (Thickness(0.0, 0.0, 0.0, underline))
            Button.borderBrush accent
            Button.verticalContentAlignment VerticalAlignment.Center
            Button.onClick ((fun _ -> act ()), SubPatchOptions.Always)
            Button.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing Tokens.Space.s2
                    StackPanel.children [
                        match glyph with
                        | Some data -> icon look data false (if selected then look.Text else look.Dim) true
                        | None -> ()
                        TextBlock.create [
                            TextBlock.text text
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.fontWeight FontWeight.Medium
                            TextBlock.foreground (brush (if selected then look.Text else look.Dim))
                        ]
                        match count with
                        | Some n ->
                            Border.create [
                                Border.minWidth Tokens.Space.s4
                                Border.height Tokens.Space.s4
                                Border.padding (Thickness(Tokens.Space.s1, 0.0))
                                Border.cornerRadius (CornerRadius Tokens.Space.s2)
                                Border.background (brush look.Raised)
                                Border.verticalAlignment VerticalAlignment.Center
                                Border.child (
                                    TextBlock.create [
                                        TextBlock.text (string n)
                                        TextBlock.fontSize Tokens.Type.small
                                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                                        TextBlock.verticalAlignment VerticalAlignment.Center
                                        TextBlock.foreground (brush look.Dim)
                                    ]
                                )
                            ]
                        | None -> ()
                    ]
                ]
            )
        ]

    /// One of a pane's tabs in its header: the accent under the one shown.
    let paneTab (text: string) (glyph: string option) (count: int option) (selected: bool) (act: unit -> unit) : IView =
        paneTabWith text glyph count selected act None

    /// A small icon button of a pane's header, lit while what it shows is shown.
    let paneAction (data: string) (tip: string) (on: bool) (act: unit -> unit) : IView =
        Button.create [
            Button.width Tokens.Height.controlSm
            Button.height Tokens.Height.controlSm
            Button.minHeight 0.0
            Button.padding (Thickness 0.0)
            Button.verticalAlignment VerticalAlignment.Center
            Button.horizontalContentAlignment HorizontalAlignment.Center
            Button.verticalContentAlignment VerticalAlignment.Center
            Button.background (if on then brush look.Roles.Hover :> IBrush else Brushes.Transparent)
            Button.tip tip
            Button.onClick ((fun _ -> act ()), SubPatchOptions.Always)
            Button.content (icon look data false look.Text true)
        ]

    /// A pane's header: its tabs, what follows them, and its actions at the right.
    let paneHeader (tabs: IView list) (after: IView list) (actions: IView list) : IView =
        Border.create [
            Border.dock Dock.Top
            Border.height Tokens.Height.paneHeader
            Border.background (brush look.Surface)
            Border.borderBrush (brush look.Line)
            Border.borderThickness (Thickness(0.0, 0.0, 0.0, Tokens.border))
            Border.padding (Thickness(Tokens.Space.s3, 0.0, Tokens.Space.s2, 0.0))
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        StackPanel.create [
                            StackPanel.dock Dock.Right
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing Tokens.Space.s1
                            StackPanel.children actions
                        ]
                        StackPanel.create [
                            StackPanel.dock Dock.Right
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.margin (Thickness(Tokens.Space.s2, 0.0))
                            StackPanel.children after
                        ]
                        // The tabs take what is left, and scroll there when they are more than
                        // fits, rather than run under what is beside them.
                        ScrollViewer.create [
                            ScrollViewer.horizontalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                            ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Disabled
                            ScrollViewer.content (
                                StackPanel.create [
                                    StackPanel.orientation Orientation.Horizontal
                                    StackPanel.spacing Tokens.Space.s4
                                    StackPanel.children tabs
                                ]
                            )
                        ]
                    ]
                ]
            )
        ]

    let tableGlyph = "M2.5,3 H13.5 V13 H2.5 Z M2.5,6.5 H13.5 M6.5,6.5 V13"

    let bottomHeader =
        paneHeader
            [ paneTab "Problems" None (Some problems.Length) (model.BottomTab = 0) (fun () -> dispatch (ShowBottom 0))
              paneTab "Output" None None (model.BottomTab = 1) (fun () -> dispatch (ShowBottom 1))
              paneTab "Variables" None (if model.Variables.Length > 0 then Some model.Variables.Length else None) (model.BottomTab = 2) (fun () -> dispatch (ShowBottom 2)) ]
            []
            [ paneAction "M4.5,6.5 L8,10 L11.5,6.5" (tipOf "Hide the panel" "_Bottom panel") false (fun () -> dispatch ToggleBottom) ]

    /// The values the last good run bound: name, type with its units, and the value written short;
    /// a click goes to where the script binds it, the menu copies.
    let variablesView : IView =
        let cell (width: float option) (text: string) (colour: Color) (mono: bool) : IView =
            TextBlock.create [
                match width with
                | Some w -> TextBlock.width w
                | None -> ()
                TextBlock.text text
                TextBlock.foreground (brush colour)
                TextBlock.textTrimming TextTrimming.CharacterEllipsis
                TextBlock.verticalAlignment VerticalAlignment.Center
                TextBlock.margin (Thickness(0.0, 0.0, Tokens.Space.s3, 0.0))
                if mono then TextBlock.fontFamily Palette.code
            ]

        // Keyed by its name: a row is made anew for another variable, not patched, as a control's
        // name can't change once it is styled; another script's values in front would otherwise
        // stop the update half-way, and the workspace with it.
        let row (v: VariableInfo) : IView =
            let shows = model.Displays |> Array.exists (fun d -> d.Name = v.Name)
            // A value with its uncertainty displays as its budget, which Tambour draws itself.
            let budget = v.Type.StartsWith "Uncertain"
            let showLabel = if budget then $"Show the uncertainty budget of {v.Name}" else $"Show {v.Name} as its library draws it"

            Button.create [
                Button.name ("variable " + v.Name)
                Button.background Brushes.Transparent
                Button.horizontalAlignment HorizontalAlignment.Stretch
                Button.horizontalContentAlignment HorizontalAlignment.Stretch
                Button.padding (Thickness(Tokens.Space.s3, 0.0))
                Button.minHeight Tokens.Height.row
                Button.cornerRadius (CornerRadius 0.0)
                Button.tip $"{v.Name} : {v.Type}\n{v.Value}"
                Button.onClick ((fun _ -> dispatch (GoToBinding v.Name)), SubPatchOptions.Always)
                Button.contextMenu (
                    ContextMenu.create [
                        ContextMenu.viewItems [
                            MenuItem.create [ MenuItem.header "Copy _value"; MenuItem.onClick ((fun e -> copyFrom e.Source v.Value), SubPatchOptions.Always) ]
                            MenuItem.create [ MenuItem.header "Copy _name"; MenuItem.onClick ((fun e -> copyFrom e.Source v.Name), SubPatchOptions.Always) ]
                            MenuItem.create [ MenuItem.header "_Go to its binding"; MenuItem.onClick ((fun _ -> dispatch (GoToBinding v.Name)), SubPatchOptions.Always) ]
                            if shows then
                                MenuItem.create [ MenuItem.header (if budget then "_Show its uncertainty budget" else "_Show as its library draws it"); MenuItem.onClick ((fun _ -> dispatch (ShowValue v.Name)), SubPatchOptions.Always) ]
                        ]
                    ]
                )
                Button.content (
                    DockPanel.create [
                        DockPanel.children [
                            // A value its library shows, through RichDisplay, has a button that shows it
                            // on the figure's side; every row keeps the place, so the columns stay put.
                            Border.create [
                                DockPanel.dock Dock.Right
                                Border.width Tokens.Height.controlSm
                                Border.child (
                                    if shows then
                                        paneAction
                                            (if budget then
                                                 "M3,13.5 V8.5 M6.33,13.5 V3 M9.67,13.5 V6 M13,13.5 V10.5"
                                             else
                                                 "M1.5,8 C3.5,4.5 5.5,3.5 8,3.5 C10.5,3.5 12.5,4.5 14.5,8 C12.5,11.5 10.5,12.5 8,12.5 C5.5,12.5 3.5,11.5 1.5,8 Z M8,6 A2,2 0 1 1 7.99,6 Z")
                                            showLabel
                                            (model.Displaying = Some v.Name)
                                            (fun () -> dispatch (ShowValue v.Name))
                                    else
                                        Border.create []
                                )
                            ]
                            Border.create [ DockPanel.dock Dock.Left; Border.child (cell (Some 160.0) v.Name look.Text true) ]
                            Border.create [ DockPanel.dock Dock.Left; Border.child (cell (Some 200.0) v.Type look.Dim true) ]
                            cell None v.Value look.Text true
                        ]
                    ]
                )
            ]
            |> View.withKey ("variable " + v.Name)
            :> IView

        let header (text: string) (width: float option) : IView =
            TextBlock.create [
                match width with
                | Some w -> TextBlock.width w
                | None -> ()
                TextBlock.text text
                TextBlock.fontSize Tokens.Type.small
                TextBlock.fontWeight FontWeight.SemiBold
                TextBlock.foreground (brush look.Dim)
                TextBlock.margin (Thickness(0.0, 0.0, Tokens.Space.s3, 0.0))
            ]

        if model.Variables.Length = 0 then
            TextBlock.create [
                TextBlock.margin (Thickness Tokens.Space.s3)
                TextBlock.foreground (brush look.Dim)
                TextBlock.text (if model.Figures.Length = 0 && model.Output = "" then "Run the script to see the values it binds." else "The script binds no value.")
            ]
        else
            DockPanel.create [
                DockPanel.children [
                    DockPanel.create [
                        DockPanel.dock Dock.Top
                        DockPanel.margin (Thickness(Tokens.Space.s3, Tokens.Space.s1))
                        DockPanel.children [
                            Border.create [ DockPanel.dock Dock.Left; Border.child (header "Name" (Some 160.0)) ]
                            Border.create [ DockPanel.dock Dock.Left; Border.child (header "Type" (Some 200.0)) ]
                            header "Value" None
                        ]
                    ]
                    ScrollViewer.create [
                        ScrollViewer.content (StackPanel.create [ StackPanel.children [ for v in model.Variables -> row v ] ])
                    ]
                ]
            ]

    let bottomPanel =
        TabControl.create [
            TabControl.classes [ "bare" ]
            TabControl.padding (Thickness 0.0)
            TabControl.isVisible model.BottomOpen
            TabControl.selectedIndex model.BottomTab
            TabControl.onSelectedIndexChanged ((fun i -> if i >= 0 && i <> model.BottomTab then dispatch (ShowBottom i)), SubPatchOptions.Always)
            TabControl.viewItems [
                TabItem.create [
                    TabItem.header (if problems.Length = 0 then "Problems" else $"Problems ({problems.Length})")
                    TabItem.content (
                        ScrollViewer.create [
                            ScrollViewer.content (
                                StackPanel.create [
                                    StackPanel.children [
                                        if problems.Length = 0 then
                                            TextBlock.create [ TextBlock.margin (Thickness Tokens.Space.s3); TextBlock.text "No problems in the script."; TextBlock.foreground (brush look.Dim) ]
                                        for d in problems do
                                            problemView look dispatch problems d
                                    ]
                                ]
                            )
                        ]
                    )
                ]
                TabItem.create [
                    TabItem.header "Output"
                    TabItem.content (
                        TextBox.create [
                            TextBox.classes [ "plain" ]
                            TextBox.text output
                            TextBox.isReadOnly true
                            TextBox.fontFamily Palette.code
                            TextBox.textWrapping TextWrapping.Wrap
                            TextBox.padding (Thickness(Tokens.Space.s3, Tokens.Space.s2))
                            TextBox.placeHolderText "What the script prints appears here."
                        ]
                    )
                ]
                TabItem.create [
                    TabItem.header "Variables"
                    TabItem.content variablesView
                ]
            ]
        ]

    /// Where a divider was let go: the fractions and heights it left, sent to be kept.
    let dragged (e: VectorEventArgs) =
        match e.Source with
        | :? GridSplitter as splitter ->
            match splitter.Parent with
            | :? Grid as grid when grid.ColumnDefinitions.Count = 3 ->
                let a, b = grid.ColumnDefinitions.[0].ActualWidth, grid.ColumnDefinitions.[2].ActualWidth
                if a + b > 0.0 then dispatch (Resized(a / (a + b), model.Bottom))
            | :? Grid as grid when grid.RowDefinitions.Count = 3 ->
                let h = grid.RowDefinitions.[2].ActualHeight
                if h > 0.0 then dispatch (Resized(model.Split, h))
            | _ -> ()
        | _ -> ()

    let split = Math.Clamp(model.Split, 0.05, 0.95)
    let inv (v: float) = v.ToString(Globalization.CultureInfo.InvariantCulture)

    let fileGlyph = "M4,1.75 H9 L12,4.75 V14.25 H4 Z M9,1.75 V4.75 H12"

    /// A row of the project's list: an icon, a name, and what goes at its end.
    let listRow (indent: float) (glyph: string) (name: string) (nameColour: Color) (shown: bool) (fin: IView option) : IView =
        DockPanel.create [
            DockPanel.height Tokens.Height.row
            DockPanel.children [
                match fin with
                | Some v -> Border.create [ Border.dock Dock.Right; Border.margin (Thickness(Tokens.Space.s2, 0.0, 0.0, 0.0)); Border.verticalAlignment VerticalAlignment.Center; Border.child v ]
                | None -> ()
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing Tokens.Space.s2
                    StackPanel.margin (Thickness(indent, 0.0, 0.0, 0.0))
                    StackPanel.verticalAlignment VerticalAlignment.Center
                    StackPanel.children [
                        icon look glyph false look.Dim true
                        TextBlock.create [
                            TextBlock.text name
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.fontWeight (if shown then FontWeight.Medium else FontWeight.Normal)
                            TextBlock.foreground (brush nameColour)
                            TextBlock.textTrimming TextTrimming.CharacterEllipsis
                        ]
                    ]
                ]
            ]
        ]

    let rowButton (shown: bool) (tip: string) (onOpen: unit -> unit) (menu: IView list) (content: IView) : IView =
        Button.create [
            Button.background (if shown then brush look.Roles.AccentSubtle :> IBrush else Brushes.Transparent)
            Button.horizontalAlignment HorizontalAlignment.Stretch
            Button.horizontalContentAlignment HorizontalAlignment.Stretch
            Button.padding (Thickness(Tokens.Space.s2, 0.0))
            Button.minHeight 0.0
            Button.cornerRadius (CornerRadius Tokens.Radius.sm)
            // One click opens it, as a list of files is used; the right button's menu has the rest.
            Button.onClick ((fun _ -> onOpen ()), SubPatchOptions.Always)
            Button.tip tip
            Button.contextMenu (ContextMenu.create [ ContextMenu.viewItems menu ])
            Button.content content
        ]

    let menuItemOf (header: string) (msg: Msg) : IView =
        MenuItem.create [ MenuItem.header header; MenuItem.onClick ((fun _ -> dispatch msg), SubPatchOptions.Always) ]

    // The project's scripts: the shown one on the accent's tint, open ones in the text colour and
    // the rest muted, a dot at the end of each unsaved; the shown one's tables under it.
    let fileItem (path: string) : IView =
        let shown = model.Path = Some path
        let parked = model.Parked.TryFind path

        let unsaved =
            if shown then model.Script <> model.Saved
            else
                match parked with
                | Some p -> p.Script <> p.Saved
                | None -> model.OpenTabs.TryFind path = Some true

        let opened = shown || List.contains path (openScripts model) || model.OpenTabs.ContainsKey path

        let dot: IView option =
            if unsaved then
                Some(Border.create [ Border.width Tokens.Space.s2; Border.height Tokens.Space.s2; Border.cornerRadius (CornerRadius Tokens.Space.s1); Border.background (brush look.Text); Border.tip "unsaved" ])
            else
                None

        rowButton
            shown
            path
            (fun () -> dispatch (OpenTab path))
            [ menuItemOf "_Open" (OpenTab path)
              menuItemOf "_Rename…" (RenameFile path)
              menuItemOf "_Duplicate" (DuplicateFile path)
              menuItemOf "Dele_te…" (DeleteFile path)
              Separator.create []
              menuItemOf "Reveal in file _manager" (RevealFile path)
              menuItemOf "_New script" NewScript ]
            (listRow 0.0 fileGlyph (Path.GetFileName path) (if opened then look.Text else look.Dim) shown dot)

    // A table of the shown script's workspace, with its rows and columns: a click shows it,
    // and its menu renames, duplicates or removes it.
    let tableItem (tab: int) (t: Tambour.Data.Table) : IView =
        let size =
            TextBlock.create [
                TextBlock.text $"{t.Rows} × {t.Columns.Length}"
                TextBlock.fontSize Tokens.Type.small
                TextBlock.foreground (brush look.Dim)
            ]

        rowButton
            (model.Tab = tab)
            t.Name
            (fun () -> dispatch (SelectTab tab))
            [ menuItemOf "_Show" (SelectTab tab)
              menuItemOf "_Rename…" (RenameTable t.Name)
              menuItemOf "_Duplicate" (DuplicateTable t.Name)
              menuItemOf "Re_move" (RemoveTable t.Name) ]
            (listRow 0.0 tableGlyph t.Name (if model.ClosedTables.Contains t.Name then look.Dim else look.Text) (model.Tab = tab) (Some size))

    /// A group's name in the project's list: Scripts, Tables.
    let groupLabel (text: string) : IView =
        TextBlock.create [
            TextBlock.text text
            TextBlock.fontSize Tokens.Type.small
            TextBlock.fontWeight FontWeight.SemiBold
            TextBlock.foreground (brush look.Dim)
            TextBlock.margin (Thickness(Tokens.Space.s2, Tokens.Space.s2, 0.0, Tokens.Space.s1))
        ]

    let filesPanel (dir: string) : IView =
        Border.create [
            DockPanel.dock Dock.Left
            Border.width Tokens.Width.files
            Border.background (brush look.Surface)
            Border.borderBrush (brush look.Line)
            Border.borderThickness (Thickness(0.0, 0.0, Tokens.border, 0.0))
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        Border.create [
                            Border.dock Dock.Top
                            Border.height Tokens.Height.paneHeader
                            Border.borderBrush (brush look.Line)
                            Border.borderThickness (Thickness(0.0, 0.0, 0.0, Tokens.border))
                            Border.padding (Thickness(Tokens.Space.s3, 0.0, Tokens.Space.s2, 0.0))
                            Border.child (
                                DockPanel.create [
                                    DockPanel.children [
                                        Border.create [
                                            Border.dock Dock.Right
                                            Border.verticalAlignment VerticalAlignment.Center
                                            Border.child (paneAction "M8,3.5 V12.5 M3.5,8 H12.5" (tipOf "New script" "_New script") false (fun () -> dispatch NewScript))
                                        ]
                                        TextBlock.create [
                                            TextBlock.text (folderName model.Bundle dir)
                                            TextBlock.fontSize Tokens.Type.title
                                            TextBlock.fontWeight FontWeight.SemiBold
                                            TextBlock.verticalAlignment VerticalAlignment.Center
                                            TextBlock.foreground (brush look.Text)
                                            TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                            TextBlock.tip dir
                                        ]
                                    ]
                                ]
                            )
                        ]
                        ScrollViewer.create [
                            ScrollViewer.content (
                                StackPanel.create [
                                    StackPanel.margin (Thickness Tokens.Space.s2)
                                    StackPanel.children [
                                        // The workspace's scripts, then its tables, which every
                                        // script reads.
                                        groupLabel "Scripts"
                                        for f in model.Files do
                                            fileItem f

                                        if not model.Tables.IsEmpty then
                                            groupLabel "Tables"

                                            for i, t in List.indexed model.Tables do
                                                tableItem (i + 1) t.Table
                                    ]
                                ]
                            )
                        ]
                    ]
                ]
            )
        ]

    // The figure pane's header: Figure and each table, Add for another table, and the figure's
    // actions and the zoom hint at the right.
    let addTable : IView =
        // The Table menu's commands, with their keys as the user has them.
        let item (header: string) (msg: Msg) : IView =
            MenuItem.create [
                MenuItem.header header
                MenuItem.inputGesture (gesturesOf (commandNamed header) |> List.tryHead |> Option.toObj)
                MenuItem.onClick ((fun _ -> dispatch msg), SubPatchOptions.Always)
            ]

        Button.create [
            Button.name "add table"
            Button.background Brushes.Transparent
            Button.height Tokens.Height.controlSm
            Button.minHeight 0.0
            Button.padding (Thickness(Tokens.Space.s1, 0.0))
            Button.verticalAlignment VerticalAlignment.Center
            Button.verticalContentAlignment VerticalAlignment.Center
            Button.tip "Add a table to this workspace"
            Button.contextMenu (ContextMenu.create [ ContextMenu.viewItems [ item "_New table" NewTable; item "_Import table…" ChooseImport; item "_Copy a table from another tab…" ChooseCopyTable ] ])
            Button.onClick (
                (fun e ->
                    match e.Source with
                    | :? Control as c when not (isNull c.ContextMenu) -> c.ContextMenu.Open c
                    | _ -> ()),
                SubPatchOptions.Always
            )
            Button.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing Tokens.Space.s1
                    StackPanel.children [
                        icon look "M8,3.5 V12.5 M3.5,8 H12.5" false look.Text true
                        TextBlock.create [ TextBlock.text "Add"; TextBlock.verticalAlignment VerticalAlignment.Center ]
                        icon look "M4.5,6.5 L8,10 L11.5,6.5" false look.Dim true
                    ]
                ]
            )
        ]

    let viewing = model.Gallery.Viewing |> Option.bind (fun id -> Gallery.tryFind id model.Gallery)

    /// The value shown in place of the figure, while the run still displays it.
    let displayed = model.Displaying |> Option.bind (fun name -> model.Displays |> Array.tryFind (fun d -> d.Name = name))

    /// Whether the figure gives way to a picture or a value.
    let covered = viewing.IsSome || displayed.IsSome

    /// A small button of the figure list's header and banner.
    let listButton (data: string) (tip: string) (enabled: bool) (msg: Msg) : IView =
        Button.create [
            Button.width Tokens.Height.controlSm
            Button.height Tokens.Height.controlSm
            Button.minHeight 0.0
            Button.padding (Thickness 0.0)
            Button.verticalAlignment VerticalAlignment.Center
            Button.horizontalContentAlignment HorizontalAlignment.Center
            Button.verticalContentAlignment VerticalAlignment.Center
            Button.background Brushes.Transparent
            Button.isEnabled enabled
            Button.tip tip
            Button.onClick ((fun _ -> dispatch msg), SubPatchOptions.Always)
            Button.content (icon look data false look.Text enabled)
        ]

    let saveGlyph = "M8,2 V10 M4.5,6.5 L8,10 L11.5,6.5 M2.5,10 V13.5 H13.5 V10"
    let copyGlyph = "M5.5,5.5 H13.5 V13.5 H5.5 Z M10.5,5.5 V2.5 H2.5 V10.5 H5.5"
    let deleteGlyph = "M4.5,4.5 L11.5,11.5 M11.5,4.5 L4.5,11.5"
    let clearGlyph = "M3,4.5 H13 M6.5,4.5 V2.75 H9.5 V4.5 M4.5,4.5 L5.25,13.5 H10.75 L11.5,4.5"
    let listGlyph = "M2.5,2.5 H6.5 V6.5 H2.5 Z M2.5,9.5 H6.5 V13.5 H2.5 Z M9,4.5 H13.5 M9,11.5 H13.5"

    /// One entry of the figure list: its thumbnail, its name, and its run and time.
    let entryView (listed: Gallery.Listed) : IView =
        // Everything from the item: the template keeps this function's first closure.
        let e, live, look = listed.Entry, listed.Live, listed.Look
        let brush (c: Color) = SolidColorBrush c

        let item (header: string) (msg: Msg) : IView =
            MenuItem.create [ MenuItem.header header; MenuItem.onClick ((fun _ -> dispatch msg), SubPatchOptions.Always) ]

        StackPanel.create [
            StackPanel.spacing Tokens.Space.s1
            StackPanel.margin (Thickness(0.0, Tokens.Space.s1))
            StackPanel.background Brushes.Transparent
            StackPanel.tip (
                let now = if live then ", the script's figure now" else ""
                let at = e.At.ToString "HH:mm:ss"
                $"{e.Name} in {e.Script}, run {e.Run} at {at}{now}"
            )
            StackPanel.contextMenu (
                ContextMenu.create [
                    ContextMenu.viewItems [
                        item "_Save image…" (SaveImage(Some e.Id))
                        item "_Copy image" (CopyImage(Some e.Id))
                        item "Save _all images…" SaveAllImages
                        item "_Delete" (DeleteEntry(Some e.Id))
                        item "Delete _all" ClearEntries
                    ]
                ]
            )
            StackPanel.children [
                Border.create [
                    Border.height Tokens.Height.thumbnail
                    Border.borderBrush (brush look.Line)
                    Border.borderThickness (Thickness Tokens.border)
                    Border.cornerRadius (CornerRadius Tokens.Radius.sm)
                    Border.clipToBounds true
                    Border.child (Image.create [ Image.source (thumbnailOf e.Png); Image.stretch Stretch.Uniform ])
                ]
                DockPanel.create [
                    DockPanel.children [
                        TextBlock.create [
                            DockPanel.dock Dock.Right
                            TextBlock.text (if live then "now" else e.At.ToString "HH:mm:ss")
                            TextBlock.fontSize Tokens.Type.small
                            TextBlock.fontWeight (if live then FontWeight.SemiBold else FontWeight.Normal)
                            TextBlock.foreground (brush (if live then look.Text else look.Dim))
                            TextBlock.verticalAlignment VerticalAlignment.Center
                        ]
                        TextBlock.create [
                            TextBlock.text e.Name
                            TextBlock.textTrimming TextTrimming.CharacterEllipsis
                            TextBlock.verticalAlignment VerticalAlignment.Center
                        ]
                    ]
                ]
            ]
        ]

    /// The figure list, beside the figure: the last run's figures of the script in front, or with
    /// the history on, every figure each run drew, newest first.
    let figureList : IView =
        let shown = Gallery.shownIndex (scriptName model) model.Selected model.Gallery |> Option.defaultValue -1
        let any = not model.Gallery.Entries.IsEmpty
        let listedNow = Gallery.visible (scriptName model) model.Gallery

        Border.create [
            Border.dock Dock.Right
            Border.width Tokens.Width.figures
            Border.isVisible model.FiguresOpen
            Border.borderBrush (brush look.Line)
            Border.borderThickness (Thickness(Tokens.border, 0.0, 0.0, 0.0))
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        DockPanel.create [
                            DockPanel.dock Dock.Top
                            DockPanel.height Tokens.Height.controlLg
                            DockPanel.margin (Thickness(Tokens.Space.s2, 0.0, Tokens.Space.s1, 0.0))
                            DockPanel.children [
                                StackPanel.create [
                                    StackPanel.dock Dock.Right
                                    StackPanel.orientation Orientation.Horizontal
                                    StackPanel.children [
                                        Border.create [
                                            Border.name "figure history"
                                            Border.child (
                                                paneAction
                                                    "M8,1.75 A6.25,6.25 0 1 1 7.99,1.75 Z M8,4.5 V8 L10.5,9.5"
                                                    (if model.Gallery.History then "Show the last run's figures only" else "Show every run's figures: the history")
                                                    model.Gallery.History
                                                    (fun () -> dispatch ToggleHistory)
                                            )
                                        ]
                                        listButton saveGlyph "Save the figure's image…" (shown >= 0 || not (isNull model.Picture)) (SaveImage None)
                                        listButton copyGlyph "Copy the figure's image (Ctrl+C in the list)" (shown >= 0 || not (isNull model.Picture)) (CopyImage None)
                                        listButton deleteGlyph "Delete the figure from the list (Delete)" (shown >= 0) (DeleteEntry None)
                                        listButton clearGlyph "Delete all figures from the list" any ClearEntries
                                    ]
                                ]
                                TextBlock.create [
                                    // No count: the header's buttons leave room for a word, and the list shows them.
                                    TextBlock.text (if model.Gallery.History then "History" else "Figures")
                                    TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                    TextBlock.tip (
                                        let n = listedNow.Length
                                        if model.Gallery.History then $"{n} figures of every run" else $"{n} figures of the last run"
                                    )
                                    TextBlock.fontSize Tokens.Type.small
                                    TextBlock.foreground (brush look.Dim)
                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                ]
                            ]
                        ]
                        TextBlock.create [
                            DockPanel.dock Dock.Top
                            TextBlock.isVisible listedNow.IsEmpty
                            TextBlock.text (
                                if any then "This script's last run drew no figure. Earlier runs' figures are in the history (the clock above)."
                                else "The last run's figures are listed here; earlier runs' are kept in the history (the clock above)."
                            )
                            TextBlock.textWrapping TextWrapping.Wrap
                            TextBlock.fontSize Tokens.Type.small
                            TextBlock.foreground (brush look.Dim)
                            TextBlock.margin (Thickness(Tokens.Space.s2))
                        ]
                        ListBox.create [
                            ListBox.name "figure list"
                            ListBox.classes [ "figures" ]
                            ListBox.background Brushes.Transparent
                            ListBox.padding (Thickness(Tokens.Space.s1))
                            ListBox.dataItems (Gallery.listed look (scriptName model) model.Gallery)
                            ListBox.itemTemplate (DataTemplateView<Gallery.Listed>.create entryView)
                            // By the item, which changes with the items, so a change of theme
                            // that draws every entry anew keeps the one chosen.
                            ListBox.selectedItem (Gallery.listed look (scriptName model) model.Gallery |> List.tryItem shown |> Option.toObj)
                            ListBox.onSelectionChanged (
                                (fun e ->
                                    match e.Source with
                                    | :? ListBox as l ->
                                        match l.SelectedItem with
                                        | :? Gallery.Listed as listed when not drawing && l.SelectedIndex <> (Gallery.shownIndex (scriptName model) model.Selected model.Gallery |> Option.defaultValue -1) ->
                                            dispatch (ShowEntry listed.Entry.Id)
                                        | _ -> ()
                                    | _ -> ()),
                                SubPatchOptions.Always
                            )
                            ListBox.onKeyDown (
                                (fun e ->
                                    match e.Key, e.KeyModifiers with
                                    | Key.Delete, KeyModifiers.None ->
                                        e.Handled <- true
                                        dispatch (DeleteEntry None)
                                    | Key.C, KeyModifiers.Control ->
                                        e.Handled <- true
                                        dispatch (CopyImage None)
                                    | _ -> ()),
                                SubPatchOptions.Always
                            )
                        ]
                    ]
                ]
            )
        ]

    /// An earlier run's picture, in place of the live figure: fitted to the pane, or at its own
    /// size with scroll bars.
    let earlierView : IView =
        match viewing with
        | None -> Border.create [ Border.isVisible false ]
        | Some e ->
            if model.FitImage then
                Image.create [ Image.source (imageFor e.Png); Image.stretch Stretch.Uniform ]
            else
                ScrollViewer.create [
                    ScrollViewer.horizontalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                    ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                    ScrollViewer.content (
                        Image.create [
                            Image.source (imageFor e.Png)
                            Image.width e.Width
                            Image.height e.Height
                            Image.stretch Stretch.Fill
                            Image.horizontalAlignment HorizontalAlignment.Left
                            Image.verticalAlignment VerticalAlignment.Top
                        ]
                    )
                ]

    /// What an earlier picture is, over it, with its zoom and the way back to the live figure.
    let earlierBanner : IView =
        let text =
            match viewing with
            | Some e ->
                let at = e.At.ToString "HH:mm:ss"
                $"{e.Name}, run {e.Run} at {at}"
            | None -> ""

        let toggle (label: string) (on: bool) (msg: Msg) : IView =
            Button.create [
                Button.content label
                Button.minHeight 0.0
                Button.height Tokens.Height.controlSm
                Button.padding (Thickness(Tokens.Space.s2, 0.0))
                Button.verticalContentAlignment VerticalAlignment.Center
                Button.background (if on then brush look.Roles.Hover :> IBrush else Brushes.Transparent)
                Button.onClick ((fun _ -> dispatch msg), SubPatchOptions.Always)
            ]

        Border.create [
            Border.dock Dock.Top
            Border.isVisible viewing.IsSome
            Border.tip "A picture of an earlier run, as it first drew; the live figure is the script's as it runs now."
            Border.background (brush look.Roles.AccentSubtle)
            Border.borderBrush (brush look.Line)
            Border.borderThickness (Thickness(0.0, 0.0, 0.0, Tokens.border))
            Border.padding (Thickness(Tokens.Space.s3, Tokens.Space.s1))
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        StackPanel.create [
                            StackPanel.dock Dock.Right
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing Tokens.Space.s1
                            StackPanel.children [
                                toggle "Fit" model.FitImage (SetFit true)
                                toggle "Actual size" (not model.FitImage) (SetFit false)
                                if model.Selected >= 0 then
                                    toggle "Live figure" false (Select model.Selected)
                            ]
                        ]
                        TextBlock.create [
                            TextBlock.text text
                            TextBlock.textTrimming TextTrimming.CharacterEllipsis
                            TextBlock.verticalAlignment VerticalAlignment.Center
                        ]
                    ]
                ]
            )
        ]

    /// A value its library shows, in place of the figure: its picture, fitted or at its own size as
    /// an earlier picture is, or its text.
    let displayView : IView =
        match displayed with
        | None -> Border.create [ Border.isVisible false ]
        | Some d when isNull d.Png ->
            TextBox.create [
                TextBox.name "value display"
                TextBox.classes [ "plain" ]
                TextBox.text d.Text
                TextBox.isReadOnly true
                TextBox.fontFamily Palette.code
                TextBox.textWrapping TextWrapping.NoWrap
                TextBox.borderThickness (Thickness 0.0)
                TextBox.background (brush look.Surface)
                TextBox.padding (Thickness Tokens.Space.s3)
            ]
        | Some d when model.FitImage ->
            // Fitted, but never drawn larger than it is: a small picture stays sharp.
            Image.create [
                Image.name "value display"
                Image.source (imageFor d.Png)
                Image.stretch Stretch.Uniform
                Image.stretchDirection StretchDirection.DownOnly
                Image.margin (Thickness Tokens.Space.s3)
            ]
        | Some d ->
            ScrollViewer.create [
                ScrollViewer.horizontalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                ScrollViewer.content (
                    Image.create [
                        Image.name "value display"
                        Image.source (imageFor d.Png)
                        Image.width d.Width
                        Image.height d.Height
                        Image.stretch Stretch.Fill
                        Image.horizontalAlignment HorizontalAlignment.Left
                        Image.verticalAlignment VerticalAlignment.Top
                    ]
                )
            ]

    /// What the value shown is, over it, with its zoom and the way back to the figure.
    let displayBanner : IView =
        let text =
            match displayed with
            | Some d ->
                let typ = model.Variables |> Array.tryFind (fun v -> v.Name = d.Name) |> Option.map _.Type
                let typeName = typ |> Option.map (fun t -> $" : {t}") |> Option.defaultValue ""

                if typ |> Option.exists (fun t -> t.StartsWith "Uncertain") then
                    $"{d.Name}{typeName}, its uncertainty budget"
                else
                    $"{d.Name}{typeName}, as its library shows it"
            | None -> ""

        let toggle (label: string) (on: bool) (msg: Msg) : IView =
            Button.create [
                Button.content label
                Button.minHeight 0.0
                Button.height Tokens.Height.controlSm
                Button.padding (Thickness(Tokens.Space.s2, 0.0))
                Button.verticalContentAlignment VerticalAlignment.Center
                Button.background (if on then brush look.Roles.Hover :> IBrush else Brushes.Transparent)
                Button.onClick ((fun _ -> dispatch msg), SubPatchOptions.Always)
            ]

        Border.create [
            Border.dock Dock.Top
            Border.isVisible displayed.IsSome
            Border.tip (
                match displayed with
                | Some d when model.Variables |> Array.exists (fun v -> v.Name = d.Name && v.Type.StartsWith "Uncertain") ->
                    "A value of the last run with its uncertainty: each input's share of its variance. Escape goes back to the figure."
                | Some d -> $"A value of the last run, as the library it comes from displays it ({d.Mime}), through RichDisplay. Escape goes back to the figure."
                | None -> ""
            )
            Border.background (brush look.Roles.AccentSubtle)
            Border.borderBrush (brush look.Line)
            Border.borderThickness (Thickness(0.0, 0.0, 0.0, Tokens.border))
            Border.padding (Thickness(Tokens.Space.s3, Tokens.Space.s1))
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        StackPanel.create [
                            StackPanel.dock Dock.Right
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing Tokens.Space.s1
                            StackPanel.children [
                                match displayed with
                                | Some d when not (isNull d.Png) ->
                                    toggle "Fit" model.FitImage (SetFit true)
                                    toggle "Actual size" (not model.FitImage) (SetFit false)
                                | _ -> ()
                                toggle (if model.Selected >= 0 then "Live figure" else "Close") false (Select model.Selected)
                            ]
                        ]
                        TextBlock.create [
                            TextBlock.text text
                            TextBlock.textTrimming TextTrimming.CharacterEllipsis
                            TextBlock.verticalAlignment VerticalAlignment.Center
                        ]
                    ]
                ]
            )
        ]

    let sourcesHeader =
        // The editor area's tabs: the workspace's open scripts, a dot after one with changes not
        // saved; its tables; then the sources go to definition opened.
        let scriptTab (path: string) : IView =
            let front = model.Path = Some path
            let changed =
                if front then model.Script <> model.Saved
                else model.Parked.TryFind path |> Option.exists (fun p -> p.Script <> p.Saved)

            Panel.create [
                ToolTip.tip path
                // What a drag of the tab is found by.
                Panel.tag ("script:" + path)
                Panel.contextMenu (
                    ContextMenu.create [
                        ContextMenu.viewItems [
                            MenuItem.create [ MenuItem.header "_Close"; MenuItem.isEnabled ((openScripts model).Length > 1); MenuItem.onClick ((fun _ -> dispatch (CloseScript path)), SubPatchOptions.Always) ]
                            MenuItem.create [ MenuItem.header "Move _left"; MenuItem.isEnabled (List.tryHead (openScripts model) <> Some path); MenuItem.onClick ((fun _ -> dispatch (MoveScript(path, -1))), SubPatchOptions.Always) ]
                            MenuItem.create [ MenuItem.header "Move _right"; MenuItem.isEnabled (List.tryLast (openScripts model) <> Some path); MenuItem.onClick ((fun _ -> dispatch (MoveScript(path, 1))), SubPatchOptions.Always) ]
                        ]
                    ]
                )
                Panel.children [
                    paneTabWith
                        (Path.GetFileName path + (if changed then " •" else ""))
                        None
                        None
                        (front && model.Shown = 0 && model.Tab = 0)
                        (fun () ->
                            dispatch (SelectTab 0)
                            dispatch (if front then ShowSource 0 else Activate path))
                        // Its own close button, as an editor's tab has, under the same accent;
                        // not on the last one.
                        (if (openScripts model).Length > 1 then
                             Some(paneAction "M4.5,4.5 L11.5,11.5 M11.5,4.5 L4.5,11.5" $"Close {Path.GetFileName path}" false (fun () -> dispatch (CloseScript path)))
                         else
                             None)
                ]
            ]

        paneHeader
            [ match openScripts model with
              | [] -> paneTab (scriptName model) None None (model.Shown = 0 && model.Tab = 0) (fun () -> dispatch (SelectTab 0); dispatch (ShowSource 0))
              | scripts ->
                  for p in scripts do
                      scriptTab p
              for i, source in List.indexed model.Tables do
                  if not (model.ClosedTables.Contains source.Table.Name) then
                      Panel.create [
                          Panel.contextMenu (
                              ContextMenu.create [
                                  ContextMenu.viewItems [
                                      MenuItem.create [ MenuItem.header "_Close"; MenuItem.onClick ((fun _ -> dispatch (CloseTable source.Table.Name)), SubPatchOptions.Always) ]
                                  ]
                              ]
                          )
                          Panel.children [ paneTab source.Table.Name (Some tableGlyph) None (model.Tab = i + 1) (fun () -> dispatch (SelectTab(i + 1))) ]
                      ]
              for i, o in List.indexed model.Sources do
                  Panel.create [
                      ToolTip.tip o.Tip
                      Panel.children [ paneTab o.Name None None (model.Tab = 0 && model.Shown = i + 1) (fun () -> dispatch (SelectTab 0); dispatch (ShowSource(i + 1))) ]
                  ] ]
            [ addTable ]
            [ if not model.Back.IsEmpty then
                  paneAction "M9.5,4 L5.5,8 L9.5,12" (tipOf "Go back" "Go _back") false (fun () -> dispatch GoBack)
              if model.Tab > 0 then
                  match List.tryItem (model.Tab - 1) model.Tables with
                  | Some source -> paneAction "M4.5,4.5 L11.5,11.5 M11.5,4.5 L4.5,11.5" "Close this table's tab" false (fun () -> dispatch (CloseTable source.Table.Name))
                  | None -> ()
              elif model.Shown > 0 then
                  paneAction "M4.5,4.5 L11.5,11.5 M11.5,4.5 L4.5,11.5" "Close this source" false (fun () -> dispatch (CloseSource model.Shown))
              else
                  match model.Path with
                  | Some front when (openScripts model).Length > 1 ->
                      paneAction "M4.5,4.5 L11.5,11.5 M11.5,4.5 L4.5,11.5" "Close this script" false (fun () -> dispatch (CloseScript front))
                  | _ -> () ]

    // Named, so that a drag of it in the figure's own window can be told from a click.
    let figureHeader =
        Border.create [
            Border.dock Dock.Top
            Border.name "figure header"
            Border.child (
                paneHeader
                    [ paneTab "Figure" None None true ignore ]
                    []
                    [ paneAction "M2,4.5 H14 M2,11.5 H14 M5.5,2.75 V6.25 M10.5,9.75 V13.25" (tipOf "Show or hide the figure's actions" "_Actions") model.ActionsOpen (fun () -> dispatch ToggleActions)
                      if model.FigureWindow then
                          // A box with an arrow into its right side: back into the window.
                          paneAction "M9.5,2.5 H13.5 V13.5 H9.5 M2.5,8 H10.5 M7.5,5 L10.5,8 L7.5,11" (tipOf "Dock the figure back into the window (or drag this header onto it)" "_Dock figure") false (fun () -> dispatch ToggleFigureWindow)
                      else
                          paneAction "M6.5,4 L10.5,8 L6.5,12" (tipOf "Collapse the figure to its stripe" "Fi_gure") false (fun () -> dispatch ToggleFigure)
                          // A box with an arrow out of its top right: into a window of its own.
                          paneAction "M7,3.5 H3 V13 H12.5 V9 M9,2.5 H13.5 V7 M13.5,2.5 L7.5,8.5" (tipOf "Figure in a window of its own" "Figure in a _window") false (fun () -> dispatch ToggleFigureWindow)
                      paneAction "M8,1.75 A6.25,6.25 0 1 1 7.99,1.75 Z M8,7.25 V11.25 M8,4.8 V4.81" "Drag to zoom · Shift+drag pans · double-click resets" false ignore
                      if model.FigureWindow then ()
                      elif model.FullView then
                          paneAction "M6,2.5 V6 H2.5 M10,2.5 V6 H13.5 M13.5,10 H10 V13.5 M2.5,10 H6 V13.5" (tipOf "Leave the full view" "F_ull view") true (fun () -> dispatch ToggleFullView)
                      else
                          paneAction "M2.5,6 V2.5 H6 M10,2.5 H13.5 V6 M13.5,10 V13.5 H10 M6,13.5 H2.5 V10" (tipOf "Full view" "F_ull view") false (fun () -> dispatch ToggleFullView) ]
            )
        ]

    /// Find action: a field and the commands it finds, over the window under the toolbar.
    let findPopup : IView =
        let query = model.Finding |> Option.defaultValue ""
        let found = if model.Finding.IsSome then matchingCommands query |> List.truncate FindShown else []
        let run (c: Command) = dispatch (FindRun((if c.Enabled model then Some c.Msg else None), plainName c.Header))

        let row (i: int) (c: Command) : IView =
            let enabled = c.Enabled model
            let keys = gesturesOf c |> List.tryHead |> Option.map PreferencesView.shownGesture |> Option.defaultValue ""

            Button.create [
                Button.focusable false
                Button.horizontalAlignment HorizontalAlignment.Stretch
                Button.horizontalContentAlignment HorizontalAlignment.Stretch
                Button.minHeight Tokens.Height.row
                Button.background (if i = model.FoundIndex then brush look.Roles.AccentSubtle :> IBrush else Brushes.Transparent)
                Button.cornerRadius (CornerRadius Tokens.Radius.sm)
                Button.padding (Thickness(Tokens.Space.s2, 0.0))
                Button.onClick ((fun _ -> run c), SubPatchOptions.Always)
                Button.content (
                    DockPanel.create [
                        DockPanel.children [
                            TextBlock.create [
                                DockPanel.dock Dock.Right
                                TextBlock.text keys
                                TextBlock.fontSize Tokens.Type.small
                                TextBlock.foreground (brush look.Dim)
                                TextBlock.verticalAlignment VerticalAlignment.Center
                            ]
                            TextBlock.create [
                                DockPanel.dock Dock.Right
                                TextBlock.text (plainName c.Menu)
                                TextBlock.fontSize Tokens.Type.small
                                TextBlock.foreground (brush look.Roles.Faint)
                                TextBlock.margin (Thickness(Tokens.Space.s3, 0.0))
                                TextBlock.verticalAlignment VerticalAlignment.Center
                            ]
                            TextBlock.create [
                                TextBlock.text (plainName c.Header)
                                TextBlock.foreground (brush (if enabled then look.Text else look.Roles.Faint))
                                TextBlock.verticalAlignment VerticalAlignment.Center
                                TextBlock.textTrimming TextTrimming.CharacterEllipsis
                            ]
                        ]
                    ]
                )
            ]

        Popup.create [
            DockPanel.dock Dock.Top
            Primitives.Popup.isOpen model.Finding.IsSome
            Primitives.Popup.placement PlacementMode.AnchorAndGravity
            Primitives.Popup.placementAnchor Avalonia.Controls.Primitives.PopupPositioning.PopupAnchor.Top
            Primitives.Popup.placementGravity Avalonia.Controls.Primitives.PopupPositioning.PopupGravity.Bottom
            Primitives.Popup.verticalOffset (Tokens.Height.toolbar + Tokens.Space.s4)
            Primitives.Popup.isLightDismissEnabled true
            Primitives.Popup.onClosed ((fun _ -> if model.Finding.IsSome then dispatch FindClose), SubPatchOptions.Always)
            Primitives.Popup.onOpened (
                (fun (p: Primitives.Popup) ->
                    if not (isNull p.Child) then
                        p.Child.GetVisualDescendants()
                        |> Seq.tryPick (function :? TextBox as t -> Some t | _ -> None)
                        |> Option.iter (fun t -> Dispatcher.UIThread.Post(fun () -> t.Focus() |> ignore))),
                SubPatchOptions.Always
            )
            Primitives.Popup.child (
                Border.create [
                    Border.width Tokens.Width.find
                    Border.background (brush look.Raised)
                    Border.borderBrush (brush look.Line)
                    Border.borderThickness (Thickness Tokens.border)
                    Border.cornerRadius (CornerRadius Tokens.Radius.lg)
                    Border.padding (Thickness Tokens.Space.s2)
                    Border.boxShadow ((BoxShadow(OffsetX = fst Tokens.shadowOffset, OffsetY = snd Tokens.shadowOffset, Blur = Tokens.shadowBlur, Color = look.Roles.Shadow)))
                    Border.child (
                        DockPanel.create [
                            DockPanel.children [
                                TextBox.create [
                                    DockPanel.dock Dock.Top
                                    TextBox.name "find action"
                                    TextBox.placeHolderText "Type an action's name"
                                    TextBox.margin (Thickness(0.0, 0.0, 0.0, Tokens.Space.s2))
                                    TextBox.text query
                                    TextBox.onTextChanged ((fun t -> if model.Finding.IsSome && t <> query then dispatch (FindTyped t)), SubPatchOptions.Always)
                                    TextBox.onKeyDown (
                                        (fun e ->
                                            match e.Key with
                                            | Key.Down ->
                                                e.Handled <- true
                                                dispatch (FindStep(1, found.Length))
                                            | Key.Up ->
                                                e.Handled <- true
                                                dispatch (FindStep(-1, found.Length))
                                            | Key.Enter ->
                                                e.Handled <- true
                                                found |> List.tryItem model.FoundIndex |> Option.iter run
                                            | _ -> ()),
                                        SubPatchOptions.Always
                                    )
                                    // The field takes Escape's press itself; its release closes.
                                    TextBox.onKeyUp ((fun e -> if e.Key = Key.Escape then dispatch FindClose), SubPatchOptions.Always)
                                ]
                                TextBlock.create [
                                    DockPanel.dock Dock.Top
                                    TextBlock.isVisible (found.IsEmpty && model.Finding.IsSome)
                                    TextBlock.text "No action has that name."
                                    TextBlock.foreground (brush look.Dim)
                                    TextBlock.margin (Thickness(Tokens.Space.s2))
                                ]
                                StackPanel.create [ StackPanel.children (found |> List.mapi row) ]
                            ]
                        ]
                    )
                ]
            )
        ]

    /// One tool window's button on a stripe: its icon, lit while it is open.
    let stripeButton (data: string) (header: string) (name: string) (on: bool) (enabled: bool) (msg: Msg) : IView =
        Button.create [
            Button.width Tokens.Height.control
            Button.height Tokens.Height.control
            Button.minHeight 0.0
            Button.padding (Thickness 0.0)
            Button.margin (Thickness(0.0, Tokens.Space.s1))
            Button.horizontalAlignment HorizontalAlignment.Center
            Button.horizontalContentAlignment HorizontalAlignment.Center
            Button.verticalContentAlignment VerticalAlignment.Center
            Button.cornerRadius (CornerRadius Tokens.Radius.md)
            Button.background (if on then brush look.Roles.AccentSubtle :> IBrush else Brushes.Transparent)
            Button.isEnabled enabled
            Button.tip (tipOf name header)
            Button.onClick ((fun _ -> dispatch msg), SubPatchOptions.Always)
            Button.content (icon look data false (if on then look.Accent else look.Text) enabled)
        ]

    /// A stripe of tool window buttons along an edge of the window, as PyCharm's: those at the top
    /// open beside the script, those at the bottom under it.
    let stripe (dock: Dock) (top: IView list) (bottom: IView list) : IView =
        Border.create [
            DockPanel.dock dock
            Border.width Tokens.Width.stripe
            Border.background (brush look.Surface)
            Border.borderBrush (brush look.Line)
            Border.borderThickness (if dock = Dock.Left then Thickness(0.0, 0.0, Tokens.border, 0.0) else Thickness(Tokens.border, 0.0, 0.0, 0.0))
            Border.child (
                DockPanel.create [
                    DockPanel.margin (Thickness(0.0, Tokens.Space.s1))
                    DockPanel.children [
                        StackPanel.create [ DockPanel.dock Dock.Bottom; StackPanel.children bottom ]
                        StackPanel.create [ DockPanel.dock Dock.Top; StackPanel.children top ]
                    ]
                ]
            )
        ]

    let leftStripe =
        stripe
            Dock.Left
            [ stripeButton "M2,4.5 V12.5 H14 V6 H8 L6.5,4.5 Z" "_Files" "Files" (model.FilesOpen && model.Project.IsSome) model.Project.IsSome ToggleFiles ]
            [ stripeButton "M2.5,3 H13.5 V13 H2.5 Z M5,6.5 L7,8 L5,9.5 M8.5,10 H11" "_Output" "Output" (model.BottomOpen && model.BottomTab = 1) true (ToggleBottomTab 1)
              stripeButton "M8,1.75 A6.25,6.25 0 1 1 7.99,1.75 Z M8,4.75 V8.75 M8,11.2 V11.21" "_Problems" "Problems" (model.BottomOpen && model.BottomTab = 0) true (ToggleBottomTab 0)
              stripeButton "M3,3.5 H6 M3,8 H6 M3,12.5 H6 M8.5,3.5 H13 M8.5,8 H13 M8.5,12.5 H13" "_Variables" "Variables" (model.BottomOpen && model.BottomTab = 2) true (ToggleBottomTab 2) ]

    /// The figure's side: its header, the earlier picture's banner, the actions, the time controls,
    /// the figure list and the figure.
    let figureSide : IView =
        DockPanel.create [
            DockPanel.background (brush look.Surface)
            DockPanel.children [
                figureHeader
                // The figure, the right side's only content: the tables are in the editor area.
                DockPanel.create [
                    DockPanel.children [
                        earlierBanner
                        displayBanner
                        Border.create [
                            Border.dock Dock.Top
                            Border.isVisible (model.ActionsOpen && not covered)
                            Border.borderBrush (brush look.Line)
                            Border.borderThickness (Thickness(0.0, 0.0, 0.0, Tokens.border))
                            Border.child (actionsView model dispatch)
                        ]
                        StackPanel.create [
                            StackPanel.dock Dock.Bottom
                            StackPanel.isVisible (not covered)
                            StackPanel.children (model.Controls |> Array.mapi (fun i c -> controlView dispatch i c (model.Playing.Contains i)) |> List.ofArray)
                        ]
                        figureList
                        // The figure as a card, with the same margin on every side.
                        Border.create [
                            Border.margin (Thickness Tokens.Space.s4)
                            Border.borderBrush (brush look.Line)
                            Border.borderThickness (Thickness Tokens.border)
                            Border.cornerRadius (CornerRadius Tokens.Radius.md)
                            Border.clipToBounds true
                            Border.child (
                                Grid.create [
                                    Grid.children [
                                        Pane.create [
                                            Visual.isVisible (not covered)
                                            Pane.picture model.Picture
                                            Pane.readout model.Readout
                                            Pane.marks model.Marks
                                            Pane.onInput (Input >> dispatch)
                                            Pane.onPicked (Pick >> dispatch)
                                        ]
                                        Border.create [
                                            Border.isVisible viewing.IsSome
                                            Border.child earlierView
                                        ]
                                        Border.create [
                                            Border.isVisible displayed.IsSome
                                            Border.child displayView
                                        ]
                                    ]
                                ]
                            )
                        ]
                    ]
                ]
            ]
        ]

    let rightStripe =
        stripe
            Dock.Right
            [ stripeButton "M2.5,13.5 H13.5 M2.5,13.5 V2.5 M4.5,11 L7,7.5 L9.5,9 L13,4.5" "Fi_gure" "Figure" (model.FigureOpen || model.FigureWindow) true ToggleFigure
              stripeButton listGlyph "Figure _list" "Figure list" ((model.FigureOpen || model.FigureWindow) && model.FiguresOpen) true ToggleFigures ]
            []

    DockPanel.create [
        DockPanel.background (brush look.Surface)
        DockPanel.children [
            toolbar
            statusBar
            findPopup
            leftStripe
            rightStripe
            // Always in its place, hidden rather than left out: a child left out moves the ones
            // after it, and the editor would be made anew.
            match model.Project with
            | Some dir -> Border.create [ DockPanel.dock Dock.Left; Border.isVisible (model.FilesOpen && not model.FullView); Border.child (filesPanel dir) ]
            | None -> Border.create [ DockPanel.dock Dock.Left; Border.isVisible false ]
            Grid.create [
                // The full view gives the right side the whole width.
                // Collapsed, the figure's side gives the editor area the whole width.
                Grid.columnDefinitions (
                    if model.FigureWindow then "*,0,0"
                    elif model.FullView then "0,0,*"
                    elif not model.FigureOpen then "*,0,0"
                    else $"{inv split}*,{Tokens.border},{inv (1.0 - split)}*"
                )
                Grid.children [
                    Grid.create [
                        Grid.column 0
                        Grid.rowDefinitions (if model.BottomOpen then $"*,{Tokens.border},{inv model.Bottom}" else "*,0,0")
                        Grid.children [
                            DockPanel.create [
                                Grid.row 0
                                DockPanel.children [
                                    // The editor area's tabs: scripts, tables, sources.
                                    Border.create [
                                        DockPanel.dock Dock.Top
                                        Border.child sourcesHeader
                                    ]
                                    Grid.create [
                                        Grid.children [
                                            Editor.create [
                                                Visual.isVisible (model.Shown = 0 && model.Tab = 0)
                                                Editor.text model.Script
                                                Editor.path (scriptPath model)
                                                Editor.language env.Language
                                                Editor.goTo model.GoTo
                                                Editor.onEdited (Edited >> dispatch)
                                                Editor.onProblemsChanged (Problems >> dispatch)
                                                Editor.onCaretMoved (Caret >> dispatch)
                                                Editor.onFixed (Fixed >> dispatch)
                                                Editor.onDefined (Define >> dispatch)
                                            ]
                                            // The source shown, read-only, while any is open. Last,
                                            // so leaving it out moves nothing before it.
                                            if not model.Sources.IsEmpty then
                                                Editor.create [
                                                    Visual.isVisible (model.Shown > 0 && model.Tab = 0)
                                                    Editor.readOnly true
                                                    // Its path before its text: the language service
                                                    // checks it by its path, Marey's in its project.
                                                    Editor.path (if model.Shown > 0 then model.Sources.[model.Shown - 1].File else null)
                                                    Editor.text (if model.Shown > 0 then model.Sources.[model.Shown - 1].Text else "")
                                                    Editor.language env.Language
                                                    Editor.goTo model.SourceGoTo
                                                    Editor.onDefined (Define >> dispatch)
                                                ]
                                            // The table in front, in place of the script. Last, as
                                            // the source is.
                                            match List.tryItem (model.Tab - 1) model.Tables with
                                            | Some source when model.Tab > 0 ->
                                                Border.create [ Border.name "table area"; Border.child (tableView model dispatch source.Table) ]
                                            | _ -> ()
                                        ]
                                    ]
                                ]
                            ]
                            Border.create [ Grid.row 1; Border.background (brush look.Line) ]
                            GridSplitter.create [
                                Grid.row 1
                                GridSplitter.isVisible model.BottomOpen
                                GridSplitter.resizeDirection GridResizeDirection.Rows
                                GridSplitter.background Brushes.Transparent
                                GridSplitter.margin (Thickness(0.0, -Tokens.Space.s1))
                                Visual.zIndex 1
                                Primitives.Thumb.onDragCompleted dragged
                            ]
                            DockPanel.create [
                                Grid.row 2
                                DockPanel.isVisible model.BottomOpen
                                DockPanel.children [ bottomHeader; bottomPanel ]
                            ]
                        ]
                    ]
                    // A rule of one pixel, grabbed a little either side of it.
                    Border.create [ Grid.column 1; Border.background (brush look.Line) ]
                    GridSplitter.create [
                        Grid.column 1
                        GridSplitter.resizeDirection GridResizeDirection.Columns
                        GridSplitter.background Brushes.Transparent
                        GridSplitter.margin (Thickness(-Tokens.Space.s1, 0.0))
                        Visual.zIndex 1
                        Primitives.Thumb.onDragCompleted dragged
                    ]
                    DockPanel.create [
                      Grid.column 2
                      // Collapsed, nothing of it is drawn: the figure list has a width of its own. Out
                      // in its own window, it is drawn there instead.
                      DockPanel.isVisible ((model.FigureOpen || model.FullView) && not model.FigureWindow)
                      DockPanel.children [
                        if not model.FigureWindow then figureSide
                      ]
                    ]
                ]
            ]
        ]
    ], figureSide


/// The worker's replies, the keys, the clock of a playing time control, the script's file on
/// disk, and the window's title.
let private subscriptions (host: Control) (figureHost: Control) (titled: string -> unit) (expose: (Msg -> unit) -> unit) (model: Model) : Sub<Msg> =
    // Each open script's workers, read for as long as the script is open: what they say goes to
    // their script, in front or not.
    let replies (workers: LazyWorkers) (dispatch: Msg -> unit) : IDisposable =
        let cts = new CancellationTokenSource()

        task {
            try
                while true do
                    let! reply = workers.Replies.ReadAsync(cts.Token).AsTask()
                    dispatch (FromWorkers(workers.Id, reply))
            with _ ->
                ()
        }
        |> ignore

        { new IDisposable with
            member _.Dispose() = cts.Cancel() }

    // The commands' keys, wherever in the window the focus is, while this workspace is the one
    // shown, and in the figure's own window while it is out. A command that cannot be taken now
    // leaves its key to the focused control (Escape to a popup, Ctrl+Z to a text box).
    let keysIn (anchor: Control) (away: bool) (dispatch: Msg -> unit) : IDisposable =
        let mutable top: TopLevel = null

        // From the figure's window, Find action opens in the main window, which is brought forward
        // to take the typing.
        let dispatch (msg: Msg) =
            match msg with
            | FindAction when away ->
                match TopLevel.GetTopLevel host with
                | :? Window as w -> w.Activate()
                | _ -> ()
            | _ -> ()

            dispatch msg
        // Shift pressed and let go with nothing between, and when: a second press soon after opens
        // Find action, as PyCharm's double Shift opens its search.
        let mutable shiftAlone = false
        let mutable shiftDown = DateTime.MinValue
        let mutable shiftUp = DateTime.MinValue
        let isShift (k: Key) = k = Key.LeftShift || k = Key.RightShift

        let released =
            EventHandler<KeyEventArgs>(fun _ e ->
                if isShift e.Key && shiftAlone then
                    // A tap, not Shift held for a while.
                    if (DateTime.UtcNow - shiftDown).TotalMilliseconds < DoubleShift then shiftUp <- DateTime.UtcNow
                    shiftAlone <- false)

        let handler =
            EventHandler<KeyEventArgs>(fun _ e ->
                if isShift e.Key && shiftAlone then
                    // A held key repeats its press.
                    ()
                elif isShift e.Key then
                    let twice = (DateTime.UtcNow - shiftUp).TotalMilliseconds < DoubleShift
                    shiftUp <- DateTime.MinValue
                    shiftAlone <- not twice && e.KeyModifiers = KeyModifiers.Shift
                    shiftDown <- DateTime.UtcNow

                    if twice && host.IsEffectivelyVisible && Preferences.Live.Current.Keymap = Preferences.PyCharm then
                        e.Handled <- true
                        dispatch FindAction
                else
                    shiftAlone <- false
                    shiftUp <- DateTime.MinValue

                let inGrid () =
                    match top.FocusManager with
                    | null -> false
                    | f ->
                        match f.GetFocusedElement() with
                        | :? Visual as v -> v :? TableGrid || v.GetVisualAncestors() |> Seq.exists (fun a -> a :? TableGrid)
                        | _ -> false

                let inEditor () =
                    match top.FocusManager with
                    | null -> false
                    | f ->
                        match f.GetFocusedElement() with
                        | :? Visual as v -> v :? ScriptEditor || v.GetVisualAncestors() |> Seq.exists (fun a -> a :? ScriptEditor)
                        | _ -> false

                if host.IsEffectivelyVisible then
                    match commandFor e.Key e.KeyModifiers with
                    | Some c when c.Enabled model && (not c.InGrid || inGrid ()) && (not c.InEditor || inEditor ()) ->
                        e.Handled <- true
                        dispatch c.Msg
                    | _ when e.KeyModifiers = KeyModifiers.Alt && not away ->
                        // Under ☰, Alt and a menu's letter opens that menu, as the bar's access
                        // keys would.
                        let main =
                            host.GetVisualDescendants() |> Seq.tryPick (function :? MenuItem as m when m.Name = "main menu" -> Some m | _ -> None)

                        match main, menuWithLetter e.Key with
                        | Some main, Some name ->
                            e.Handled <- true
                            main.IsSubMenuOpen <- true

                            Dispatcher.UIThread.Post(fun () ->
                                main.Items
                                |> Seq.tryPick (function :? MenuItem as m when string m.Header = name -> Some m | _ -> None)
                                |> Option.iter (fun m ->
                                    m.IsSubMenuOpen <- true
                                    m.Focus() |> ignore))
                        | _ -> ()
                    | _ -> ())

        let detach () =
            if not (isNull top) then
                top.RemoveHandler(InputElement.KeyDownEvent, handler)
                top.RemoveHandler(InputElement.KeyUpEvent, released)
                top <- null

        let attach () =
            detach ()
            top <- TopLevel.GetTopLevel anchor
            // The figure's host in the window's own tree is the window's keys' already.
            if away && obj.ReferenceEquals(top, TopLevel.GetTopLevel host) then top <- null

            if not (isNull top) then
                top.AddHandler(InputElement.KeyDownEvent, handler, RoutingStrategies.Tunnel) |> ignore
                top.AddHandler(InputElement.KeyUpEvent, released, RoutingStrategies.Tunnel, true) |> ignore

        let attached = EventHandler<VisualTreeAttachmentEventArgs>(fun _ _ -> attach ())
        let detached = EventHandler<VisualTreeAttachmentEventArgs>(fun _ _ -> detach ())
        anchor.AttachedToVisualTree.AddHandler attached
        anchor.DetachedFromVisualTree.AddHandler detached
        attach ()

        { new IDisposable with
            member _.Dispose() =
                anchor.AttachedToVisualTree.RemoveHandler attached
                anchor.DetachedFromVisualTree.RemoveHandler detached
                detach () }

    let keys (dispatch: Msg -> unit) : IDisposable =
        let inWindow = keysIn host false dispatch
        let inFigure = keysIn figureHost true dispatch

        { new IDisposable with
            member _.Dispose() =
                inWindow.Dispose()
                inFigure.Dispose() }

    let clock (dispatch: Msg -> unit) : IDisposable =
        let started = Diagnostics.Stopwatch.StartNew()
        let mutable last = 0.0

        let timer =
            DispatcherTimer.Run(
                (fun () ->
                    let now = started.Elapsed.TotalSeconds
                    dispatch (Tick(now - last))
                    last <- now
                    true),
                TimeSpan.FromSeconds(1.0 / 30.0)
            )

        timer

    /// Someone else's change to the script's file, a moment after it settles.
    let watch (path: string) (dispatch: Msg -> unit) : IDisposable =
        let watcher = new FileSystemWatcher(Path.GetDirectoryName path, Path.GetFileName path)
        watcher.NotifyFilter <- NotifyFilters.LastWrite ||| NotifyFilters.Size ||| NotifyFilters.FileName
        let mutable changes = 0

        let changed _ =
            let change = Interlocked.Increment &changes
            Task.Delay(200).ContinueWith(fun (_: Task) -> if change = changes then dispatch DiskChanged) |> ignore

        watcher.Changed.Add changed
        watcher.Created.Add changed
        watcher.Renamed.Add changed
        watcher.EnableRaisingEvents <- true
        watcher :> IDisposable

    /// Scripts added, removed or renamed in the project directory, a moment after they settle.
    let watchFiles (dir: string) (dispatch: Msg -> unit) : IDisposable =
        let watcher = new FileSystemWatcher(dir, "*.fsx")
        watcher.NotifyFilter <- NotifyFilters.FileName
        let mutable changes = 0

        let changed _ =
            let change = Interlocked.Increment &changes
            Task.Delay(200).ContinueWith(fun (_: Task) -> if change = changes then dispatch FilesChanged) |> ignore

        watcher.Created.Add changed
        watcher.Deleted.Add changed
        watcher.Renamed.Add changed
        watcher.EnableRaisingEvents <- true
        watcher :> IDisposable

    let retitle (text: string) (_: Msg -> unit) : IDisposable =
        titled text
        { new IDisposable with member _.Dispose() = () }

    /// The look the workspace is drawn in, now and whenever its theme changes.
    let look (dispatch: Msg -> unit) : IDisposable =
        let changed = EventHandler(fun _ _ -> dispatch (LookChanged(Palette.forVariant host.ActualThemeVariant)))
        host.ActualThemeVariantChanged.AddHandler changed
        dispatch (LookChanged(Palette.forVariant host.ActualThemeVariant))
        { new IDisposable with member _.Dispose() = host.ActualThemeVariantChanged.RemoveHandler changed }

    let exposed (dispatch: Msg -> unit) : IDisposable =
        expose dispatch
        { new IDisposable with member _.Dispose() = () }

    // A script's tab dragged along the editor area's tabs and let go on another's: it goes there.
    // Seen before the tab's own button takes the press, and after it has handled the release.
    let tabDrag (dispatch: Msg -> unit) : IDisposable =
        let scriptOf (c: obj) =
            match c with
            | :? Visual as v ->
                Seq.append [ v ] (v.GetVisualAncestors())
                |> Seq.tryPick (function
                    | :? Control as c when (match c.Tag with :? string as t -> t.StartsWith "script:" | _ -> false) -> Some c
                    | _ -> None)
            | _ -> None

        let mutable from: (string * Point) option = None

        let pressed =
            EventHandler<PointerPressedEventArgs>(fun _ e ->
                from <-
                    if e.GetCurrentPoint(host).Properties.IsLeftButtonPressed then
                        scriptOf e.Source |> Option.map (fun c -> (string c.Tag).Substring 7, e.GetPosition host)
                    else
                        None)

        let released =
            EventHandler<PointerReleasedEventArgs>(fun _ e ->
                match from with
                | Some(path, start) ->
                    from <- None
                    let at = e.GetPosition host

                    if abs (at.X - start.X) > 8.0 then
                        // The tab under the pointer: the release goes to the pressed one.
                        host.GetVisualDescendants()
                        |> Seq.tryPick (function
                            | :? Control as c when c.IsEffectivelyVisible && (match c.Tag with :? string as t -> t.StartsWith "script:" | _ -> false) ->
                                let o = c.TranslatePoint(Point(0.0, 0.0), host)

                                if o.HasValue && at.X >= o.Value.X && at.X < o.Value.X + c.Bounds.Width && at.Y >= o.Value.Y && at.Y < o.Value.Y + c.Bounds.Height then
                                    Some((string c.Tag).Substring 7)
                                else
                                    None
                            | _ -> None)
                        |> Option.filter ((<>) path)
                        |> Option.iter (fun target -> dispatch (MoveScriptTo(path, target)))
                | None -> ())

        host.AddHandler(InputElement.PointerPressedEvent, pressed, RoutingStrategies.Tunnel, true) |> ignore
        host.AddHandler(InputElement.PointerReleasedEvent, released, RoutingStrategies.Tunnel ||| RoutingStrategies.Bubble, true) |> ignore

        { new IDisposable with
            member _.Dispose() =
                host.RemoveHandler(InputElement.PointerPressedEvent, pressed)
                host.RemoveHandler(InputElement.PointerReleasedEvent, released) }

    [ [ "tab drag" ], tabDrag
      [ "replies"; string model.Workers.Id ], replies model.Workers
      for p in model.Parked.Values do
          [ "replies"; string p.Workers.Id ], replies p.Workers
      [ "preferences" ], (fun dispatch -> Preferences.Live.Changed.Subscribe(fun _ -> dispatch PreferencesChanged))
      // Made again when what can be taken changes, as the keys read it.
      [ "keys"; commands |> List.map (fun c -> if c.Enabled model then "1" else "0") |> String.concat "" ], keys
      [ "post" ], exposed
      [ "look" ], look
      [ "title"; title model ], retitle (title model)
      match model.Path with
      | Some path when Directory.Exists(Path.GetDirectoryName path) -> [ "watch"; path ], watch path
      | _ -> ()
      match model.Project with
      | Some dir when Directory.Exists dir -> [ "files"; dir ], watchFiles dir
      | _ -> ()
      if not model.Playing.IsEmpty then [ "clock" ], clock ]

/// Asks what to do with what is unsaved, by name: Save, Don't save, or Cancel, which keeps it.
let askToSave (owner: Window) (look: Palette.Look) (names: string list) : Task<Unsaved> =
    let answer = TaskCompletionSource<Unsaved>()

    let listed =
        match names with
        | [ one ] -> one
        | _ -> String.Join(", ", names |> List.take (names.Length - 1)) + " and " + List.last names

    let text =
        TextBlock(
            Text = $"Save {listed}?\n\nWhat is not saved is lost.",
            TextWrapping = TextWrapping.Wrap,
            Foreground = SolidColorBrush look.Text
        )

    let save = Button(Content = "Save", IsDefault = true)
    let discard = Button(Content = "Don't save")
    let keep = Button(Content = "Cancel", IsCancel = true)
    let buttons = StackPanel(Orientation = Orientation.Horizontal, Spacing = Tokens.Space.s2, HorizontalAlignment = HorizontalAlignment.Right)
    buttons.Children.Add discard
    buttons.Children.Add keep
    buttons.Children.Add save
    let panel = StackPanel(Spacing = Tokens.Space.s3, Margin = Thickness Tokens.Space.s4)
    panel.Children.Add text
    panel.Children.Add buttons

    let window =
        Window(Title = "Unsaved changes", Width = 440.0, SizeToContent = SizeToContent.Height, CanResize = false, Content = panel, WindowStartupLocation = WindowStartupLocation.CenterOwner)

    let choose (a: Unsaved) =
        answer.TrySetResult a |> ignore
        window.Close()

    save.Click.Add(fun _ -> choose SaveIt)
    discard.Click.Add(fun _ -> choose Discard)
    keep.Click.Add(fun _ -> choose Keep)
    window.Closed.Add(fun _ -> answer.TrySetResult Keep |> ignore)
    window.ShowDialog owner |> ignore
    answer.Task

/// Asks for a name, the current one given and selected: OK takes it, Cancel or closing does not.
let askForName (owner: Window) (title: string) (current: string) : Task<string option> =
    let answer = TaskCompletionSource<string option>()
    let box = TextBox(Text = current, SelectionStart = 0, SelectionEnd = current.Length)
    let ok = Button(Content = "OK", IsDefault = true)
    let cancel = Button(Content = "Cancel", IsCancel = true)
    let buttons = StackPanel(Orientation = Orientation.Horizontal, Spacing = Tokens.Space.s2, HorizontalAlignment = HorizontalAlignment.Right)
    buttons.Children.Add cancel
    buttons.Children.Add ok
    let panel = StackPanel(Spacing = Tokens.Space.s3, Margin = Thickness Tokens.Space.s4)
    panel.Children.Add box
    panel.Children.Add buttons

    let window =
        Window(Title = title, Width = 380.0, SizeToContent = SizeToContent.Height, CanResize = false, Content = panel, WindowStartupLocation = WindowStartupLocation.CenterOwner)

    ok.Click.Add(fun _ ->
        answer.TrySetResult(Some box.Text) |> ignore
        window.Close())

    cancel.Click.Add(fun _ -> window.Close())
    window.Closed.Add(fun _ -> answer.TrySetResult None |> ignore)
    window.Opened.Add(fun _ -> box.Focus() |> ignore)
    window.ShowDialog owner |> ignore
    answer.Task

/// Asks to delete files for good, naming each: Delete, or Cancel, the default.
let confirmDeleting (owner: Window) (look: Palette.Look) (files: string list) : Task<bool> =
    let answer = TaskCompletionSource<bool>()

    let text =
        TextBlock(
            Text = "Delete these for good? They do not go to the bin.\n\n" + String.Join("\n", files),
            TextWrapping = TextWrapping.Wrap,
            Foreground = SolidColorBrush look.Text
        )

    let delete = Button(Content = "Delete")
    let cancel = Button(Content = "Cancel", IsDefault = true, IsCancel = true)
    let buttons = StackPanel(Orientation = Orientation.Horizontal, Spacing = Tokens.Space.s2, HorizontalAlignment = HorizontalAlignment.Right)
    buttons.Children.Add delete
    buttons.Children.Add cancel
    let panel = StackPanel(Spacing = Tokens.Space.s3, Margin = Thickness Tokens.Space.s4)
    panel.Children.Add text
    panel.Children.Add buttons

    let window =
        Window(Title = "Delete", Width = 480.0, SizeToContent = SizeToContent.Height, CanResize = false, Content = panel, WindowStartupLocation = WindowStartupLocation.CenterOwner)

    delete.Click.Add(fun _ ->
        answer.TrySetResult true |> ignore
        window.Close())

    cancel.Click.Add(fun _ -> window.Close())
    window.Closed.Add(fun _ -> answer.TrySetResult false |> ignore)
    window.Opened.Add(fun _ -> cancel.Focus() |> ignore)
    window.ShowDialog owner |> ignore
    answer.Task

/// Asks a question with two answers: the yes, the default, or the no, as is closing it.
let askToConfirm (owner: Window) (look: Palette.Look) (question: string) (yes: string) (no: string) : Task<bool> =
    let answer = TaskCompletionSource<bool>()
    let text = TextBlock(Text = question, TextWrapping = TextWrapping.Wrap, Foreground = SolidColorBrush look.Text)
    let yesButton = Button(Content = yes, IsDefault = true)
    let noButton = Button(Content = no, IsCancel = true)
    let buttons = StackPanel(Orientation = Orientation.Horizontal, Spacing = Tokens.Space.s2, HorizontalAlignment = HorizontalAlignment.Right)
    buttons.Children.Add noButton
    buttons.Children.Add yesButton
    let panel = StackPanel(Spacing = Tokens.Space.s3, Margin = Thickness Tokens.Space.s4)
    panel.Children.Add text
    panel.Children.Add buttons

    let window =
        Window(Title = "Tambour", Width = 440.0, SizeToContent = SizeToContent.Height, CanResize = false, Content = panel, WindowStartupLocation = WindowStartupLocation.CenterOwner)

    yesButton.Click.Add(fun _ ->
        answer.TrySetResult true |> ignore
        window.Close())

    noButton.Click.Add(fun _ -> window.Close())
    window.Closed.Add(fun _ -> answer.TrySetResult false |> ignore)
    window.ShowDialog owner |> ignore
    answer.Task

/// Asks which table to take, each named with its tab, its rows and columns; none where it was
/// cancelled.
let askForTable (owner: Window) (look: Palette.Look) (choices: (string * Tambour.Data.Table) list) : Task<Tambour.Data.Table option> =
    let answer = TaskCompletionSource<Tambour.Data.Table option>()
    let text = TextBlock(Text = "Copy which table into this workspace?", Foreground = SolidColorBrush look.Text)

    let row (tab: string, t: Tambour.Data.Table) =
        let line = DockPanel()
        let size = TextBlock(Text = $"{tab} · {t.Rows} × {t.Columns.Length}", FontSize = Tokens.Type.small, Foreground = SolidColorBrush look.Dim, VerticalAlignment = VerticalAlignment.Center)
        DockPanel.SetDock(size, Dock.Right)
        line.Children.Add size
        line.Children.Add(TextBlock(Text = t.Name, Foreground = SolidColorBrush look.Text, VerticalAlignment = VerticalAlignment.Center))
        line

    let list = ListBox(ItemsSource = [ for c in choices -> row c ], SelectedIndex = 0, MaxHeight = 320.0)
    let yesButton = Button(Content = "Copy", IsDefault = true)
    let noButton = Button(Content = "Cancel", IsCancel = true)
    let buttons = StackPanel(Orientation = Orientation.Horizontal, Spacing = Tokens.Space.s2, HorizontalAlignment = HorizontalAlignment.Right)
    buttons.Children.Add noButton
    buttons.Children.Add yesButton
    let panel = StackPanel(Spacing = Tokens.Space.s3, Margin = Thickness Tokens.Space.s4)
    panel.Children.Add text
    panel.Children.Add list
    panel.Children.Add buttons

    let window =
        Window(Title = "Tambour", Width = 440.0, SizeToContent = SizeToContent.Height, CanResize = false, Content = panel, WindowStartupLocation = WindowStartupLocation.CenterOwner)

    let take () =
        match List.tryItem list.SelectedIndex choices with
        | Some(_, t) -> answer.TrySetResult(Some t) |> ignore
        | None -> ()

        window.Close()

    yesButton.Click.Add(fun _ -> take ())
    list.DoubleTapped.Add(fun _ -> take ())
    noButton.Click.Add(fun _ -> window.Close())
    window.Closed.Add(fun _ -> answer.TrySetResult None |> ignore)
    window.ShowDialog owner |> ignore
    answer.Task

/// A workspace: everything a window held before there were tabs. Its script or project, figure,
/// tables, history and layout, run by its own program on its own workers, which end when it is
/// disposed. The language service is the window's, shared by its workspaces. It opens `path` once
/// started, if one is given, and `script` otherwise.
type Workspace(script: string, path: string option, language: LanguageService, tabs: Tabs) as this =
    inherit HostControl()

    // The window holding it, which changes when its tab is moved to another.
    let mutable owner = tabs

    let forwarded =
        { New = fun () -> owner.New()
          Open = fun p -> owner.Open p
          Close = fun () -> owner.Close()
          Cycle = fun step -> owner.Cycle step
          Opened = fun p -> owner.Opened p
          ForgetRecent = fun missingOnly -> owner.ForgetRecent missingOnly
          SaveAll = fun () -> owner.SaveAll()
          CloseProject = fun dir -> owner.CloseProject dir
          AskName = fun title current -> owner.AskName title current
          ConfirmDelete = fun files -> owner.ConfirmDelete files
          Confirm = fun question yes no -> owner.Confirm question yes no
          AskUnsaved = fun names -> owner.AskUnsaved names
          Renamed = fun before after -> owner.Renamed before after
          Deleted = fun files -> owner.Deleted files
          Detach = fun () -> owner.Detach()
          FigureWindow = fun out -> owner.FigureWindow out
          RaiseFigure = fun () -> owner.RaiseFigure()
          Preferences = fun () -> owner.Preferences()
          OtherTables = fun () -> owner.OtherTables()
          PickTable = fun choices -> owner.PickTable choices }

    let mutable dispatch: Msg -> unit = ignore
    /// The figure's side while it is out in a window of its own, which shows this host.
    let figureHost = HostControl()
    let mutable title = "Tambour"
    let titleChanged = Event<string>()
    let updated = Event<Msg>()
    let mutable latest: Model = Unchecked.defaultof<_>

    // A script's workers: started when first asked; given the workspace's tables each time they
    // start. Every script open in the workspace has its own.
    let newWorkers () =
        new LazyWorkers(
            Command.ofThisApp (),
            { References = [||]; Prelude = prelude; Skia = { Dpi = float Marey.Space.screenDpi; FontFiles = [||] } },
            fun () -> [ for s in latest.Tables -> Tables.request s.Table ]
        )

    let first = newWorkers ()

    /// Every open script's workers, the front one's first.
    let allWorkers () =
        if obj.ReferenceEquals(latest, null) then [ first ]
        else latest.Workers :: [ for p in latest.Parked.Values -> p.Workers ]

    let env =
        { NewWorkers = newWorkers
          Language = language
          Host = this
          Tabs = forwarded }

    // A tab in the background, its workers idle past the limit, gives them up and keeps its figure.
    // Looked at from a timer of the thread pool, on the UI thread, where the workspace's state is.
    let ui = Dispatcher.UIThread

    let idle =
        new Timer(
            TimerCallback(fun _ ->
                ui.Post(fun () ->
                    // The front script's while the tab is in the background; another script's
                    // whenever it is idle, as no one is looking at it.
                    if not (obj.ReferenceEquals(latest, null)) then
                        let front = latest.Workers

                        if front.Live && not this.IsEffectivelyVisible && not latest.Running && front.Idle > Workspace.IdleLimit then
                            front.Drop()

                        for p in latest.Parked.Values do
                            if p.Workers.Live && not p.Running && p.Workers.Idle > Workspace.IdleLimit then
                                p.Workers.Drop())),
            null,
            (Workspace.IdleCheck: TimeSpan),
            (Workspace.IdleCheck: TimeSpan)
        )

    let titled (text: string) =
        if text <> title then
            title <- text
            titleChanged.Trigger text

    do
        let init () =
            let model, cmd = init first script ()
            latest <- model
            model, (match path with Some p -> Cmd.batch [ cmd; Cmd.ofMsg (OpenPath p) ] | None -> cmd)

        let step (msg: Msg) (model: Model) =
            let next, cmd = update env msg model
            latest <- next
            updated.Trigger msg
            next, cmd

        // One view, drawn into two hosts: the window's, and the figure's own window's while the
        // figure is out.
        let setState (model: Model) (dispatch: Msg -> unit) =
            let main, side = views env model dispatch
            let outer = drawing
            drawing <- true

            try
                (this :> IViewHost).Update(Some main)
                (figureHost :> IViewHost).Update(if model.FigureWindow then Some side else None)
            finally
                drawing <- outer

        Program.mkProgram init step (views env)
        |> Program.withSetState setState
        |> Program.withSubscription (subscriptions this figureHost titled (fun d -> dispatch <- d))
        |> Program.withTermination (function Ended -> true | _ -> false) ignore
        // Messages from other threads (a task's result, a file watcher) go to the dispatcher the
        // workspace was made on. Avalonia's own sync dispatch reads `Dispatcher.UIThread` on the
        // calling thread, which, once a headless test's application is torn down, makes a new
        // dispatcher there and breaks the next test's start.
        |> Program.runWithDispatch (fun dispatch msg -> if ui.CheckAccess() then dispatch msg else ui.Post(fun () -> dispatch msg)) ()

    /// Sends the workspace's loop a message, as its own controls do.
    member _.Post(msg: Msg) = dispatch msg

    /// What the figure's own window shows of this workspace while the figure is out.
    member _.FigureHost: Control = figureHost

    /// The window's tabs it asks of, set when it moves to another window.
    member _.Owner
        with set (value: Tabs) = owner <- value

    /// How long a tab in the background keeps idle workers, and how often that is looked at.
    static member val IdleLimit = TimeSpan.FromMinutes 10.0 with get, set
    static member val IdleCheck = TimeSpan.FromSeconds 30.0 with get, set

    /// The workers' start, for whoever waits on it: nothing to wait for before they are asked.
    member _.Started = (if obj.ReferenceEquals(latest, null) then first else latest.Workers).Started

    /// Whether the workspace has workers now, for any of its scripts.
    member _.HasWorkers = allWorkers () |> List.exists (fun w -> w.Live)

    /// The script's name, marked while anything is unsaved, as the window's title shows it.
    member _.Title = title

    member _.TitleChanged = titleChanged.Publish

    /// Each message the workspace has taken, once its model is updated.
    member _.Updated = updated.Publish

    /// The workspace's model as it last stood.
    member _.Model = latest

    /// The script's name.
    member _.ScriptName = scriptName latest

    /// Its open scripts, in their order, the one in front among them.
    member _.Scripts = openScripts latest

    /// What its tab shows: the bundle's name where it is one, the script's otherwise.
    member _.TabName = workspaceName latest

    /// Its tables, as they are now.
    member _.Tables = [ for s in latest.Tables -> s.Table ]

    /// The text settings its figures are exported with: its project's, or the app's.
    member _.Skia = skiaOf latest

    /// What is unsaved in it, by name; empty when everything is on disk.
    member _.Unsaved = unsaved latest

    /// Where its script is, and its project directory, if it has them.
    member _.Path = latest.Path
    member _.Project = latest.Project

    /// The `.tambour` it was opened from, if it was.
    member _.Bundle = latest.Bundle

    /// Where it is kept, as the recent list and the next start name it: its bundle, or its script.
    member _.Location = latest.Bundle |> Option.orElse latest.Path

    /// Whether nothing has been done in it: no file, nothing typed, nothing in its history. Opening
    /// a file into such a tab takes it rather than leaving it empty beside a new one.
    member _.Untouched =
        latest.Path.IsNone && (unsaved latest).IsEmpty && latest.History.Done.IsEmpty && latest.Tables.IsEmpty

    /// Saves it: true once everything is on disk, false where the save failed or its file was not
    /// chosen.
    member _.SaveAsync() : Task<bool> =
        let result = TaskCompletionSource<bool>()
        let mutable watching: IDisposable = null

        watching <-
            updated.Publish.Subscribe(fun msg ->
                let finish (ok: bool) =
                    result.TrySetResult ok |> ignore
                    if not (isNull watching) then watching.Dispose()

                if (unsaved latest).IsEmpty then finish true
                else
                    match msg with
                    | Save when latest.Path.IsSome -> finish false
                    | Dismissed
                    | Failed _ -> finish false
                    | _ -> ())

        dispatch Save
        result.Task

    interface IDisposable with
        member _.Dispose() =
            dispatch Ended
            idle.Dispose()
            for w in allWorkers () do
                (w :> IDisposable).Dispose()
            // Written back if its settings changed since, and its cache removed.
            latest.Bundle |> Option.iter (fun file -> try Bundle.close file with _ -> ())

            if Directory.Exists latest.Draft then
                try
                    Directory.Delete(latest.Draft, true)
                with _ ->
                    ()

/// The windows a tab has been moved between, from one first window: the language service they
/// share, ended once the last of them closes, and the tabs they keep for the next start.
type WindowGroup() =
    let language = new LanguageService(Command.ofThisApp (), { References = [||]; Prelude = prelude })

    member _.Language = language
    member val Windows = ResizeArray<Window>()

    /// The tabs' scripts and the one shown, as last kept in the user's settings.
    member val Kept: string list * int = ([], 0) with get, set

    member this.Leave(window: Window) =
        this.Windows.Remove window |> ignore
        if this.Windows.Count = 0 then (language :> IDisposable).Dispose()

/// The figure's own window: the figure's side of each tab of one main window, the front tab's
/// shown, as the main window's deck shows its tabs. Its header dragged moves it, and tells where
/// the pointer is on the screen, so that the main window can take the figure back where it is let
/// go over the place the figure had.
[<AllowNullLiteral>]
type FigureWindow() as this =
    inherit Window()

    let deck = Avalonia.Controls.Grid()
    let dragged = Event<PixelPoint>()
    let dropped = Event<PixelPoint>()
    /// Where a press on the header was, on the screen, and the window's place then; set as a drag.
    let mutable pressed: (PixelPoint * PixelPoint) option = None
    let mutable dragging = false

    let onScreen (e: PointerEventArgs) = this.PointToScreen(e.GetPosition this)

    let inHeader (source: obj) =
        match source with
        | :? Visual as v ->
            let chain = Seq.append [ v ] (v.GetVisualAncestors()) |> List.ofSeq
            // The header's actions (each with its tip) are their own; the rest of it, its title
            // among it, is the handle.
            chain |> List.exists (fun a -> (match a with :? Control as c -> c.Name = "figure header" | _ -> false))
            && not (chain |> List.exists (fun a -> a :? Button && not (isNull (ToolTip.GetTip(a :?> Button)))))
        | _ -> false

    do
        this.Title <- "Figure"
        this.Width <- 640.0
        this.Height <- 720.0
        this.Content <- deck

        this.AddHandler(
            InputElement.PointerPressedEvent,
            EventHandler<PointerPressedEventArgs>(fun _ e ->
                if e.GetCurrentPoint(this).Properties.IsLeftButtonPressed && inHeader e.Source then
                    pressed <- Some(onScreen e, this.Position)
                    dragging <- false
                    e.Pointer.Capture this
                    e.Handled <- true),
            RoutingStrategies.Tunnel
        )
        |> ignore

        this.AddHandler(
            InputElement.PointerMovedEvent,
            EventHandler<PointerEventArgs>(fun _ e ->
                match pressed with
                | Some(start, at) ->
                    let now = onScreen e
                    let moved = PixelPoint(now.X - start.X, now.Y - start.Y)

                    if dragging || abs moved.X + abs moved.Y > int (Tokens.Space.s2 * this.RenderScaling) then
                        dragging <- true
                        // The window follows where the system lets it; the pointer is what counts.
                        this.Position <- PixelPoint(at.X + moved.X, at.Y + moved.Y)
                        dragged.Trigger now
                | None -> ()),
            RoutingStrategies.Tunnel
        )
        |> ignore

        this.AddHandler(
            InputElement.PointerReleasedEvent,
            EventHandler<PointerReleasedEventArgs>(fun _ e ->
                match pressed with
                | Some _ ->
                    let wasDragging = dragging
                    pressed <- None
                    dragging <- false
                    e.Pointer.Capture null

                    if wasDragging then
                        dropped.Trigger(onScreen e)
                | None -> ()),
            RoutingStrategies.Tunnel
        )
        |> ignore

        this.AddHandler(
            InputElement.PointerCaptureLostEvent,
            EventHandler<PointerCaptureLostEventArgs>(fun _ _ ->
                if dragging then dropped.Trigger(PixelPoint(Int32.MinValue, Int32.MinValue))
                pressed <- None
                dragging <- false)
        )
        |> ignore

    /// The pointer on the screen while the header is dragged.
    member _.Dragged = dragged.Publish

    /// Where the header was let go after a drag, on the screen.
    member _.Dropped = dropped.Publish

    /// A tab's figure side into the window, and out of it.
    member _.Add(host: Control) =
        if not (deck.Children.Contains host) then deck.Children.Add host

    member _.Remove(host: Control) = deck.Children.Remove host |> ignore

    /// Shows one tab's figure side, or none.
    member _.Show(host: Control) =
        for c in deck.Children do
            c.IsVisible <- obj.ReferenceEquals(c, host)

    /// The tabs' figure sides it holds.
    member _.Hosts = List.ofSeq deck.Children

/// A window placed where it was kept, as large, maximized if it was; a place on no screen now (one
/// unplugged since) left to the system, and no larger than the screen it lands on.
let private placeWindow (window: Window) (p: Preferences.Placement) =
    window.Width <- p.Width
    window.Height <- p.Height
    window.Position <- PixelPoint(p.X, p.Y)
    window.WindowStartupLocation <- WindowStartupLocation.Manual

    window.Opened.Add(fun _ ->
        let onScreen = window.Screens.All |> Seq.exists (fun s -> s.Bounds.Contains(PixelPoint(p.X + 16, p.Y + 16)))
        if not onScreen && window.Screens.All.Count > 0 then window.WindowStartupLocation <- WindowStartupLocation.CenterScreen

        match window.Screens.ScreenFromWindow window with
        | null -> ()
        | screen ->
            let area = screen.WorkingArea
            let scale = screen.Scaling
            let width = min window.Width (float area.Width / scale)
            let height = min window.Height (float area.Height / scale)

            if width < window.Width || height < window.Height then
                window.Width <- width
                window.Height <- height

            let x = Math.Clamp(window.Position.X, area.X, max area.X (area.Right - int (width * scale)))
            let y = Math.Clamp(window.Position.Y, area.Y, max area.Y (area.Bottom - int (height * scale)))
            if PixelPoint(x, y) <> window.Position then window.Position <- PixelPoint(x, y)

        if p.Maximized then window.WindowState <- WindowState.Maximized)

/// The place a window had last while neither maximized nor minimized, as it is to be kept.
type private Tracked(window: Window) =
    let mutable normal = (window.Position, window.Width, window.Height)

    let track () =
        if window.WindowState = WindowState.Normal then normal <- (window.Position, window.Width, window.Height)

    do
        window.PositionChanged.Add(fun _ -> track ())
        window.PropertyChanged.Add(fun e -> if e.Property = Window.ClientSizeProperty then track ())
        // Taken as closing begins: once closed, the window no longer knows where it was.
        window.Closing.Add(fun _ -> track ())

    member _.Placement: Preferences.Placement =
        let position, width, height = normal

        { X = position.X
          Y = position.Y
          Width = width
          Height = height
          Maximized = (window.WindowState = WindowState.Maximized) }

/// The main window: a tab per workspace, and the language service they share, which end when it
/// closes. Closing a tab or the window asks first about what is unsaved. It opens a tab for each
/// script or path given, and shows the start view while it has none. A tab dragged out of it, or
/// moved from its menu, goes to a window of its own in the same group, or into another of the
/// group's windows; a window made so closes with its last tab.
type MainWindow private (opening: (string * string option) list, group: WindowGroup, moved: bool) as this =
    inherit Window()

    // The editors' tooltips name the key Show fixes has now, as the preferences set it.
    do ScriptEditor.FixKey <- fun () -> gesturesOf (commandNamed "Show _fixes") |> List.tryHead |> Option.map PreferencesView.shownGesture |> Option.defaultValue ""

    let language = group.Language
    let workspaces = ResizeArray<Workspace>()
    let mutable active = -1
    let strip = StackPanel(Orientation = Orientation.Horizontal, Margin = Thickness(Tokens.Space.s2, 0.0))
    let deck = Avalonia.Controls.Grid()
    /// The start view, in the deck while no tab is open, and what it has to tell.
    let start = Border(IsVisible = false)
    let mutable startNote = ""
    let startView: (unit -> Control) ref = ref (fun () -> null)
    /// Each tab's subscriptions to its workspace, ended when the tab moves to another window.
    let links = Collections.Generic.Dictionary<Workspace, IDisposable list>()
    let mutable labels: string list = []
    /// Set once the window's unsaved work has been asked about, so that closing goes ahead.
    let mutable closing = false
    /// The figure's own window while the figure is out, and where it is; set as the main window
    /// closes, so that the figure is kept out for the next start.
    let mutable figure: FigureWindow option = None
    let mutable quitting = false
    /// Over the deck's right side while the figure's header is dragged there: where it docks.
    let dropTarget = Border(IsHitTestVisible = false, IsVisible = false, HorizontalAlignment = HorizontalAlignment.Right, ZIndex = 1)

    /// The scripts and projects opened, most recent first: kept in the user's settings, or for this
    /// run only where there are none (a test's).
    let mutable recent: string list =
        match App.SettingsDirectory with
        | null -> []
        | dir -> (Preferences.read dir).Recent

    let setRecent (next: string list) =
        recent <- next

        match App.SettingsDirectory with
        | null -> ()
        | dir ->
            try
                Preferences.write dir { Preferences.read dir with Recent = next }
            with _ ->
                ()

        for w in workspaces do
            w.Post(RecentChanged next)

        if start.IsVisible then start.Child <- startView.Value ()

    let mutable ask: string list -> Task<Unsaved> = fun _ -> Task.FromResult Keep
    let mutable askName: string -> string -> Task<string option> = fun _ _ -> Task.FromResult None
    let mutable confirmDelete: string list -> Task<bool> = fun _ -> Task.FromResult false
    let mutable confirm: string -> string -> string -> Task<bool> = fun _ _ _ -> Task.FromResult false
    let mutable pickTable: (string * Tambour.Data.Table) list -> Task<Tambour.Data.Table option> = fun _ -> Task.FromResult None
    /// The open scripts as last told to the tabs.
    let mutable told: Map<string, bool> = Map.empty

    let look () = Palette.forVariant this.ActualThemeVariant

    let labelOf (w: Workspace) = w.TabName + (if w.Unsaved.IsEmpty then "" else " •")

    let rec refresh (force: bool) =
        let now = [ for w in workspaces -> labelOf w ] @ [ string active ]

        // The tabs kept for the next start: those with a file in each of the group's windows, and
        // the one shown here.
        let tabs = [ for win in group.Windows do yield! (win :?> MainWindow).Paths ]

        let shown =
            match (if active >= 0 then workspaces.[active].Location else None) with
            | Some p -> List.findIndex ((=) p) tabs
            | None -> 0

        if (tabs, shown) <> group.Kept then
            group.Kept <- (tabs, shown)

            match App.SettingsDirectory with
            | null -> ()
            | dir ->
                try
                    Preferences.write dir { Preferences.read dir with Tabs = tabs; Shown = shown }
                with _ ->
                    ()

        let opened = Map.ofList [ for w in workspaces do match w.Path with Some p -> p, not w.Unsaved.IsEmpty | None -> () ]

        if opened <> told then
            told <- opened

            for w in workspaces do
                w.Post(TabsChanged opened)

        if force || now <> labels then
            labels <- now
            let look = look ()
            strip.Children.Clear()

            // A drawn mark: stroked, at the icon size, in a colour.
            let mark (data: string) (colour: Color) =
                Shapes.Path(
                    Data = Geometry.Parse data,
                    Width = Tokens.Height.icon,
                    Height = Tokens.Height.icon,
                    Stroke = SolidColorBrush colour,
                    StrokeThickness = 1.5,
                    StrokeLineCap = PenLineCap.Round
                )

            let quiet (content: Control) (tip: string) =
                let b =
                    Button(
                        Content = content,
                        Width = Tokens.Height.controlSm,
                        Height = Tokens.Height.controlSm,
                        MinHeight = 0.0,
                        Padding = Thickness 0.0,
                        HorizontalContentAlignment = HorizontalAlignment.Center,
                        VerticalContentAlignment = VerticalAlignment.Center,
                        VerticalAlignment = VerticalAlignment.Center,
                        Background = Brushes.Transparent
                    )

                ToolTip.SetTip(b, tip)
                b

            let tabHeight = Tokens.Height.tabs - Tokens.Space.s1

            workspaces
            |> Seq.iteri (fun i w ->
                let shown = i = active
                let name = TextBlock(Text = w.TabName, VerticalAlignment = VerticalAlignment.Center, Foreground = SolidColorBrush(if shown then look.Text else look.Dim))
                let close = quiet (mark "M4.5,4.5 L11.5,11.5 M11.5,4.5 L4.5,11.5" look.Dim) (tipOf "Close tab" "_Close tab")
                close.Click.Add(fun _ -> closeTab w |> ignore)
                let row = StackPanel(Orientation = Orientation.Horizontal, Spacing = Tokens.Space.s2)
                row.Children.Add name

                if not w.Unsaved.IsEmpty then
                    let dot = Shapes.Ellipse(Width = Tokens.Space.s2, Height = Tokens.Space.s2, Fill = SolidColorBrush(if shown then look.Text else look.Dim), VerticalAlignment = VerticalAlignment.Center)
                    ToolTip.SetTip(dot, "unsaved")
                    row.Children.Add dot

                row.Children.Add close

                // The shown tab on the bar's colour, open to it below: one piece with the bar.
                let tab =
                    Button(
                        Content = row,
                        Height = (if shown then tabHeight + Tokens.border else tabHeight),
                        MinHeight = 0.0,
                        VerticalAlignment = VerticalAlignment.Bottom,
                        VerticalContentAlignment = VerticalAlignment.Center,
                        Padding = Thickness(Tokens.Space.s3, 0.0, Tokens.Space.s1, 0.0),
                        CornerRadius = CornerRadius(Tokens.Radius.md, Tokens.Radius.md, 0.0, 0.0),
                        Background = (if shown then SolidColorBrush look.Surface :> IBrush else Brushes.Transparent),
                        BorderBrush = (if shown then SolidColorBrush look.Line :> IBrush else Brushes.Transparent),
                        BorderThickness = Thickness(Tokens.border, Tokens.border, Tokens.border, 0.0)
                    )

                ToolTip.SetTip(tab, (match w.Location with Some p -> p | None -> "not saved yet"))
                tab.Click.Add(fun _ -> show i)

                // Dragged and let go outside the window: into the group's window there, or a new one.
                let pressed = ref false

                tab.AddHandler(
                    InputElement.PointerPressedEvent,
                    EventHandler<PointerPressedEventArgs>(fun _ e -> pressed.Value <- e.GetCurrentPoint(tab).Properties.IsLeftButtonPressed),
                    RoutingStrategies.Tunnel,
                    true
                )
                |> ignore

                tab.AddHandler(
                    InputElement.PointerReleasedEvent,
                    EventHandler<PointerReleasedEventArgs>(fun _ e ->
                        if pressed.Value then
                            pressed.Value <- false
                            let at = e.GetPosition this

                            if not (Rect(this.ClientSize).Contains at) then
                                dropped w (this.PointToScreen at)),
                    RoutingStrategies.Tunnel,
                    true
                )
                |> ignore

                let menu = ContextMenu()

                tab.ContextRequested.Add(fun _ ->
                    let item (header: string) (enabled: bool) (act: unit -> unit) =
                        let m = MenuItem(Header = header, IsEnabled = enabled)
                        m.Click.Add(fun _ -> act ())
                        m

                    menu.Items.Clear()
                    menu.Items.Add(item "Move to a _new window" (workspaces.Count > 1) (fun () -> detach w None |> ignore)) |> ignore

                    for other in group.Windows do
                        if not (obj.ReferenceEquals(other, this)) then
                            menu.Items.Add(item $"Move to the window of {other.Title}" true (fun () -> give w (other :?> MainWindow))) |> ignore

                    menu.Items.Add(Separator()) |> ignore
                    menu.Items.Add(item "_Close tab" true (fun () -> closeTab w |> ignore)) |> ignore)

                tab.ContextMenu <- menu
                strip.Children.Add tab)

            let plus = quiet (mark "M8,3.5 V12.5 M3.5,8 H12.5" look.Dim) (tipOf "New script" "_New script")
            plus.Margin <- Thickness(Tokens.Space.s1, 0.0, 0.0, Tokens.Space.s1)
            plus.VerticalAlignment <- VerticalAlignment.Bottom
            plus.Click.Add(fun _ -> add "" None)
            strip.Children.Add plus

    and show (i: int) =
        if i >= 0 && i < workspaces.Count then
            start.IsVisible <- false
            active <- i
            workspaces |> Seq.iteri (fun j w -> w.IsVisible <- (j = i))
            this.Title <- workspaces.[i].Title
            showFigure ()
            refresh false

    /// The start view, in place of a tab while there is none.
    and showStart () =
        active <- -1
        this.Title <- "Tambour"
        start.Child <- startView.Value ()
        start.IsVisible <- true
        showFigure ()
        refresh true

    /// What the start view's menus and keys do, there being no tab to do it.
    and startCommand (msg: Msg) =
        match msg with
        | NewScript -> add "" None
        | ChooseOpen folder -> chooseOpen folder |> ignore
        | OpenPreferences -> openPreferences ()
        | Quit -> this.Close()
        | About -> (aboutWindow (look ())).ShowDialog this |> ignore
        | _ -> ()

    /// Asks for a script or a folder, and opens it in a tab.
    and chooseOpen (folder: bool) =
        task {
            match! pickOpen this folder with
            | Some p -> openPath p
            | None -> ()
        }
        |> ignore

    /// The tabs a workspace in this window asks of: this window's.
    and tabsFor (self: unit -> Workspace) : Tabs =
        { New = fun () -> add "" None
          Open = openPath
          Close = fun () -> closeTab (self ()) |> ignore
          Cycle = fun step -> if workspaces.Count > 0 then show ((active + step + workspaces.Count) % workspaces.Count)
          Opened = fun path -> setRecent (Preferences.opened Preferences.Live.Current.RecentKeep path recent)
          ForgetRecent =
            fun missingOnly ->
                setRecent (if missingOnly then recent |> List.filter (fun p -> File.Exists p || Directory.Exists p) else [])
          SaveAll = fun () -> saveAll () |> ignore
          CloseProject = fun dir -> closeProject dir |> ignore
          AskName = fun title current -> askName title current
          ConfirmDelete = fun files -> confirmDelete files
          Confirm = fun question yes no -> confirm question yes no
          AskUnsaved = fun names -> ask names
          // A script moved or deleted is followed in every window of the group.
          Renamed =
            fun before after ->
                for win in group.Windows do
                    for (w: Workspace) in (win :?> MainWindow).Workspaces do
                        if w.Path = Some before then w.Post(Renamed after)
                        elif List.contains before w.Scripts then w.Post(ScriptMoved(before, after))
          Deleted =
            fun files ->
                for win in List.ofSeq group.Windows do
                    for (w: Workspace) in (win :?> MainWindow).Workspaces do
                        let scripts = w.Scripts
                        let left = scripts |> List.filter (fun p -> not (List.contains p files))

                        match w.Path with
                        // Its only script, or all of them: the workspace goes.
                        | Some p when List.contains p files && left.IsEmpty -> (win :?> MainWindow).Forget w
                        | _ when left.Length < scripts.Length -> w.Post(ScriptsDeleted files)
                        | _ -> ()
          Detach = fun () -> if workspaces.Count > 1 then detach (self ()) None |> ignore
          FigureWindow = fun out -> if out then figureOut () else figureIn ()
          RaiseFigure = fun () -> figure |> Option.iter (fun f -> f.Activate())
          Preferences = fun () -> openPreferences ()
          OtherTables =
            fun () ->
                [ for win in List.ofSeq group.Windows do
                      for (w: Workspace) in (win :?> MainWindow).Workspaces do
                          if not (obj.ReferenceEquals(w, self ())) then
                              for t in w.Tables -> w.TabName, t ]
          PickTable = fun choices -> pickTable choices }

    /// The Preferences dialog, over this window, with the commands' shortcuts to show and change.
    and openPreferences () =
        let shortcuts: PreferencesView.Shortcut list =
            [ for c in commands ->
                  { Menu = c.Menu
                    Header = c.Header
                    Keys = Option.toList c.Gesture @ c.Also |> List.map string
                    PyCharmKeys = keymapKeys Preferences.PyCharm c |> List.map string
                    InGrid = c.InGrid
                    InEditor = c.InEditor } ]

        // The Project page edits the shown tab's project, where it has one.
        let project: PreferencesView.ProjectPage option =
            if active < 0 then None
            else
                let w = workspaces.[active]
                w.Project |> Option.map (fun dir -> { Name = folderName w.Bundle dir; Skia = w.Skia; Set = fun s -> w.Post(SetSkia s) })

        let dialog = PreferencesView.PreferencesWindow(shortcuts, openPath, project)
        dialog.ShowDialog this |> ignore

    and add (script: string) (path: string option) =
        let self = ref Unchecked.defaultof<Workspace>
        let w = new Workspace(script, path, language, tabsFor (fun () -> self.Value))
        self.Value <- w
        take w

    /// A workspace into a tab of this window, shown.
    and take (w: Workspace) =
        w.Owner <- tabsFor (fun () -> w)

        links.[w] <-
            [ w.TitleChanged.Subscribe(fun t -> if workspaces.IndexOf w = active then this.Title <- t)
              w.Updated.Subscribe(fun _ -> refresh false) ]

        workspaces.Add w
        deck.Children.Add w
        w.Post(RecentChanged recent)

        // Its figure where this window has it: in its own window, or here.
        match figure with
        | Some f ->
            f.Add w.FigureHost
            w.Post(FigureWindowSet true)
        | None -> w.Post(FigureWindowSet false)

        show (workspaces.Count - 1)

    /// A workspace's tab out of this window, the workspace kept: for another window to take, or
    /// ended by whoever took it out.
    and release (w: Workspace) =
        if workspaces.Contains w then
            // Unlinked first: taken out of the tree, its look changes, and its update would reach
            // this window mid-way.
            for link in links.[w] do
                link.Dispose()

            links.Remove w |> ignore
            let i = workspaces.IndexOf w
            workspaces.RemoveAt i
            deck.Children.Remove w |> ignore
            figure |> Option.iter (fun f -> f.Remove w.FigureHost)

            if workspaces.Count = 0 then emptied ()
            else show (min i (workspaces.Count - 1))

            refresh true

    /// No tab left: the start view, or for a window a tab was moved into, closing.
    and emptied () =
        if moved then
            active <- -1
            Dispatcher.UIThread.Post(fun () -> this.Close())
        else
            showStart ()

    /// A tab moved into another of the group's windows.
    and give (w: Workspace) (target: MainWindow) =
        if workspaces.Contains w && not (obj.ReferenceEquals(target, this)) then
            release w
            // This window's layout done first, which still has the tab's controls queued and
            // refuses them once they are in another window's tree.
            this.UpdateLayout()
            target.Take w
            target.Activate()

    /// A tab moved into a new window of the group, placed where it was let go if that is known.
    and detach (w: Workspace) (at: PixelPoint option) : MainWindow =
        let window = new MainWindow([], group, true)
        window.Width <- this.Width
        window.Height <- this.Height

        match at with
        | Some p -> window.Position <- PixelPoint(p.X - 60, p.Y - 15)
        | None -> window.Position <- PixelPoint(this.Position.X + 40, this.Position.Y + 40)

        window.Show()
        give w window
        window

    /// A tab let go at a place on the screen: into the group's window there, or a new one.
    and dropped (w: Workspace) (screen: PixelPoint) =
        let over =
            group.Windows
            |> Seq.cast<MainWindow>
            |> Seq.tryFind (fun o -> not (obj.ReferenceEquals(o, this)) && o.Covers screen)

        match over with
        | Some target -> give w target
        | None when workspaces.Count > 1 -> detach w (Some screen) |> ignore
        | None -> ()

    and openPath (path: string) =
        let full = Path.GetFullPath path
        let showing (w: Workspace) = w.Path = Some full || w.Project = Some full || w.Bundle = Some full

        match workspaces |> Seq.tryFindIndex showing with
        | Some i ->
            setRecent (Preferences.opened Preferences.Live.Current.RecentKeep full recent)
            show i
        | None when active >= 0 && workspaces.[active].Untouched -> workspaces.[active].Post(OpenPath full)
        | None -> add "" (Some full)

    /// Asks about a workspace's unsaved work: true once it may be dropped (saved, or not wanted).
    and settle (w: Workspace) : Task<bool> =
        task {
            match w.Unsaved with
            | [] -> return true
            | names ->
                show (workspaces.IndexOf w)

                match! ask names with
                | SaveIt -> return! w.SaveAsync()
                | Discard -> return true
                | Keep -> return false
        }

    /// Saves each tab with unsaved work in turn, showing it while its file is asked for.
    and saveAll () : Task =
        task {
            for w in List.ofSeq workspaces do
                if not w.Unsaved.IsEmpty then
                    show (workspaces.IndexOf w)
                    let! _ = w.SaveAsync()
                    ()
        }

    /// Closes the tabs of a project directory, asking about each one's unsaved work.
    and closeProject (dir: string) : Task =
        task {
            for w in List.ofSeq workspaces do
                if w.Project = Some dir then
                    do! closeTab w
        }

    /// Closes a tab without asking: what it showed is gone.
    and forget (w: Workspace) =
        if workspaces.Contains w then
            release w
            (w :> IDisposable).Dispose()

    and closeTab (w: Workspace) : Task =
        task {
            let! settled = settle w

            if settled && workspaces.Contains w then
                release w
                (w :> IDisposable).Dispose()
        }

    /// The front tab's figure side in the figure's window, and its name on the window.
    and showFigure () =
        match figure with
        | Some f when active >= 0 ->
            let w = workspaces.[active]
            f.Show w.FigureHost
            f.Title <- $"Figure · {w.TabName}"
        | Some f ->
            f.Show(null: Control)
            f.Title <- "Figure"
        | None -> ()

    /// Whether the figure is out, and where its window is, kept for the next start: the first
    /// window's, as its own place is; not a window a tab was moved into.
    and keepFigure (out: bool) (placement: Preferences.Placement option) =
        match App.SettingsDirectory with
        | null -> ()
        | _ when moved -> ()
        | dir ->
            try
                let p = Preferences.read dir
                Preferences.write dir { p with FigureOut = out; FigureWindow = placement |> Option.orElse p.FigureWindow }
            with _ ->
                ()

    /// Where the figure docks when its header is let go: the place its side has in the front tab,
    /// on the screen.
    and dropZone () : PixelRect option =
        if active < 0 || not this.IsVisible || this.WindowState = WindowState.Minimized then None
        else
            let size = deck.Bounds.Size
            let width = size.Width * (1.0 - Math.Clamp(workspaces.[active].Model.Split, 0.05, 0.95))
            let a = deck.PointToScreen(Point(size.Width - width, 0.0))
            let b = deck.PointToScreen(Point(size.Width, size.Height))
            Some(PixelRect(a, b))

    and overDrop (at: PixelPoint) =
        dropZone () |> Option.exists (fun r -> r.Contains at)

    /// The drop target shown, or not.
    and showDrop (on: bool) =
        if on then
            let look = look ()
            dropTarget.Width <- deck.Bounds.Width * (1.0 - Math.Clamp(workspaces.[active].Model.Split, 0.05, 0.95))
            dropTarget.Background <- SolidColorBrush look.Roles.Selected
            dropTarget.BorderBrush <- SolidColorBrush look.Accent
            dropTarget.BorderThickness <- Thickness(2.0 * Tokens.border)

        dropTarget.IsVisible <- on

    /// The figure into a window of its own, placed where it was last; brought forward if it is out.
    and figureOut () =
        match figure with
        | Some f -> f.Activate()
        | None ->
            let f = new FigureWindow()

            match (preferences ()).FigureWindow with
            | Some p -> placeWindow f p
            | None ->
                // Beside where the figure was, as tall as the window.
                f.Width <- max f.Width (this.Width * (1.0 - Math.Clamp((if active >= 0 then workspaces.[active].Model.Split else 0.5), 0.05, 0.95)))
                f.Height <- this.Height
                f.Position <- PixelPoint(this.Position.X + int (this.Width * this.RenderScaling) - int (f.Width * this.RenderScaling), this.Position.Y)

            let tracked = Tracked f
            figure <- Some f

            for w in workspaces do
                f.Add w.FigureHost
                w.Post(FigureWindowSet true)

            showFigure ()
            f.Dragged.Add(fun at -> showDrop (overDrop at))

            // Docked once the release that let go of it is over, not inside its handling.
            f.Dropped.Add(fun at ->
                showDrop false
                if overDrop at then Dispatcher.UIThread.Post(fun () -> figureIn ()))

            // Closed, by its own close button or by Dock: the figure comes back. As the main
            // window closes, it stays out for the next start.
            f.Closed.Add(fun _ ->
                showDrop false
                keepFigure quitting (Some tracked.Placement)

                for h in f.Hosts do
                    f.Remove h

                figure <- None

                if not quitting then
                    for w in workspaces do
                        w.Post(FigureWindowSet false)

                    this.Activate())

            f.Show()
            keepFigure true None

    /// The figure back into the window.
    and figureIn () =
        match figure with
        | Some f -> f.Close()
        | None -> ()

    do
        this.Title <- "Tambour"
        // A button that cannot be taken now shows dimmed, on no box of its own.
        this.Resources.["ButtonBackgroundDisabled"] <- Brushes.Transparent
        this.Resources.["ButtonBorderBrushDisabled"] <- Brushes.Transparent
        this.Width <- 1280.0
        this.Height <- 800.0

        // The window where it was last closed, as large, maximized if it was; not a window a tab
        // was moved into. A place on no screen now (one unplugged since) is left to the system.
        if not moved && group.Windows.Count = 0 then
            match (preferences ()).Window with
            | Some p ->
                this.Width <- p.Width
                this.Height <- p.Height
                this.Position <- PixelPoint(p.X, p.Y)
                this.WindowStartupLocation <- WindowStartupLocation.Manual

                this.Opened.Add(fun _ ->
                    let onScreen = this.Screens.All |> Seq.exists (fun s -> s.Bounds.Contains(PixelPoint(p.X + 16, p.Y + 16)))
                    if not onScreen && this.Screens.All.Count > 0 then this.WindowStartupLocation <- WindowStartupLocation.CenterScreen

                    // No larger than the screen it is on, nor past its edges: a screen's scaling
                    // may have grown since, which makes the same size larger.
                    match this.Screens.ScreenFromWindow this with
                    | null -> ()
                    | screen ->
                        let area = screen.WorkingArea
                        let scale = screen.Scaling
                        let width = min this.Width (float area.Width / scale)
                        let height = min this.Height (float area.Height / scale)

                        if width < this.Width || height < this.Height then
                            this.Width <- width
                            this.Height <- height

                        let x = Math.Clamp(this.Position.X, area.X, max area.X (area.Right - int (width * scale)))
                        let y = Math.Clamp(this.Position.Y, area.Y, max area.Y (area.Bottom - int (height * scale)))
                        if PixelPoint(x, y) <> this.Position then this.Position <- PixelPoint(x, y)

                    if p.Maximized then this.WindowState <- WindowState.Maximized)
            | None -> ()

            // The size and place it had last while neither maximized nor minimized, kept on close.
            let mutable normal = (this.Position, this.Width, this.Height)

            let track () =
                if this.WindowState = WindowState.Normal then normal <- (this.Position, this.Width, this.Height)

            this.PositionChanged.Add(fun _ -> track ())
            this.PropertyChanged.Add(fun e -> if e.Property = Window.ClientSizeProperty then track ())
            // Taken as closing begins: once closed, the window no longer knows where it was.
            this.Closing.Add(fun _ -> track ())

            this.Closed.Add(fun _ ->
                match App.SettingsDirectory with
                | null -> ()
                | dir ->
                    let position, width, height = normal

                    try
                        Preferences.write
                            dir
                            { Preferences.read dir with
                                Window =
                                    Some
                                        { X = position.X
                                          Y = position.Y
                                          Width = width
                                          Height = height
                                          Maximized = (this.WindowState = WindowState.Maximized) } }
                    with _ ->
                        ())
        ask <-
            fun names ->
                match App.AnswerUnsaved with
                | Some answer -> Task.FromResult answer
                | None -> askToSave this (look ()) names

        // A test run answers no dialog it did not mean to: no name, no delete.
        askName <-
            fun title current ->
                if App.AnswerUnsaved.IsSome then Task.FromResult None else askForName this title current

        confirmDelete <- fun files -> if App.AnswerUnsaved.IsSome then Task.FromResult false else confirmDeleting this (look ()) files

        confirm <-
            fun question yes no ->
                if App.AnswerUnsaved.IsSome then Task.FromResult false else askToConfirm this (look ()) question yes no

        pickTable <- fun choices -> if App.AnswerUnsaved.IsSome then Task.FromResult None else askForTable this (look ()) choices
        // The strip, with its rule along the bottom drawn under the tabs, so that the shown one
        // covers it.
        let rule = Border(Height = Tokens.border, VerticalAlignment = VerticalAlignment.Bottom)
        let tabsRow = Avalonia.Controls.Grid(Height = Tokens.Height.tabs)
        tabsRow.Children.Add rule
        tabsRow.Children.Add(ScrollViewer(Content = strip, HorizontalScrollBarVisibility = Primitives.ScrollBarVisibility.Auto, VerticalScrollBarVisibility = Primitives.ScrollBarVisibility.Disabled))

        // The strip's colours follow the theme.
        let paintStrip () =
            let look = look ()
            tabsRow.Background <- SolidColorBrush look.Raised
            rule.Background <- SolidColorBrush look.Line

        paintStrip ()
        this.ActualThemeVariantChanged.Add(fun _ -> paintStrip ())
        let layout = DockPanel()
        DockPanel.SetDock(tabsRow, Dock.Top)
        layout.Children.Add tabsRow
        layout.Children.Add deck
        deck.Children.Add start
        deck.Children.Add dropTarget
        this.Content <- layout
        group.Windows.Add this

        // New script, Open, Open folder, the example, and the recent list, what is gone dimmed.
        startView.Value <-
            fun () ->
                let look = look ()
                let brush (c: Color) = SolidColorBrush c

                let glyph (data: string) (colour: Color) =
                    Shapes.Path(
                        Data = Geometry.Parse data,
                        Width = Tokens.Height.icon,
                        Height = Tokens.Height.icon,
                        Stroke = brush colour,
                        StrokeThickness = 1.25,
                        StrokeJoin = PenLineJoin.Round,
                        StrokeLineCap = PenLineCap.Round,
                        VerticalAlignment = VerticalAlignment.Center
                    )

                let file = "M4,1.75 H9 L12,4.75 V14.25 H4 Z M9,1.75 V4.75 H12"
                let bundle = "M4,1.75 H9 L12,4.75 V14.25 H4 Z M9,1.75 V4.75 H12 M6,12 L7.5,9.5 L9,10.5 L10.5,8"
                let folder = "M1.75,4.25 A1,1 0 0 1 2.75,3.25 H5.75 L7.25,4.75 H13.25 A1,1 0 0 1 14.25,5.75 V12.25 A1,1 0 0 1 13.25,13.25 H2.75 A1,1 0 0 1 1.75,12.25 Z"

                /// A row: an icon, a name, and at its end a shortcut or where the file is.
                let entry (icon: string) (text: string) (fin: string) (there: bool) (act: unit -> unit) =
                    let row = DockPanel(Height = Tokens.Height.row)
                    let tail = TextBlock(Text = fin, FontSize = Tokens.Type.small, Foreground = brush (if there then look.Dim else look.Roles.Faint), TextTrimming = TextTrimming.CharacterEllipsis, VerticalAlignment = VerticalAlignment.Center, Margin = Thickness(Tokens.Space.s4, 0.0, 0.0, 0.0))
                    DockPanel.SetDock(tail, Dock.Right)
                    row.Children.Add tail
                    let name = StackPanel(Orientation = Orientation.Horizontal, Spacing = Tokens.Space.s2)
                    name.Children.Add(glyph icon (if there then look.Dim else look.Roles.Faint))
                    name.Children.Add(TextBlock(Text = text, Foreground = brush (if there then look.Text else look.Roles.Faint), TextTrimming = TextTrimming.CharacterEllipsis, VerticalAlignment = VerticalAlignment.Center))
                    row.Children.Add name

                    let b =
                        Button(
                            Content = row,
                            Background = Brushes.Transparent,
                            HorizontalAlignment = HorizontalAlignment.Stretch,
                            HorizontalContentAlignment = HorizontalAlignment.Stretch,
                            Padding = Thickness(Tokens.Space.s2, 0.0),
                            MinHeight = 0.0
                        )

                    b.Click.Add(fun _ -> act ())
                    b

                let section (title: string) =
                    let column = StackPanel()
                    column.Children.Add(TextBlock(Text = title, FontSize = Tokens.Type.small, FontWeight = FontWeight.SemiBold, Foreground = brush look.Dim, Height = Tokens.Height.row, Padding = Thickness(Tokens.Space.s2, Tokens.Space.s1 + Tokens.border, 0.0, 0.0)))
                    column

                // The list's own housekeeping, small and dim under it.
                let quiet (text: string) (act: unit -> unit) =
                    let b = Button(Content = text, Background = Brushes.Transparent, FontSize = Tokens.Type.small, Foreground = brush look.Dim, Padding = Thickness(Tokens.Space.s2, Tokens.Space.s1), MinHeight = 0.0)
                    b.Click.Add(fun _ -> act ())
                    b

                /// A recent file: its icon, its name, and under the name where it is.
                let recentEntry (icon: string) (text: string) (where: string) (there: bool) (act: unit -> unit) =
                    let row = StackPanel(Orientation = Orientation.Horizontal, Spacing = Tokens.Space.s2)
                    row.Children.Add(glyph icon (if there then look.Dim else look.Roles.Faint))
                    let lines = StackPanel(VerticalAlignment = VerticalAlignment.Center)
                    lines.Children.Add(TextBlock(Text = text, Foreground = brush (if there then look.Text else look.Roles.Faint), TextTrimming = TextTrimming.CharacterEllipsis))
                    lines.Children.Add(TextBlock(Text = where, FontSize = Tokens.Type.small, Foreground = brush (if there then look.Dim else look.Roles.Faint), TextTrimming = TextTrimming.CharacterEllipsis))
                    row.Children.Add lines

                    let b =
                        Button(
                            Content = row,
                            Background = Brushes.Transparent,
                            HorizontalAlignment = HorizontalAlignment.Stretch,
                            HorizontalContentAlignment = HorizontalAlignment.Left,
                            Padding = Thickness(Tokens.Space.s2, Tokens.Space.s1),
                            MinHeight = 0.0
                        )

                    b.Click.Add(fun _ -> act ())
                    b

                // In the middle of the window, a little above its centre, as a page is read.
                let panel =
                    StackPanel(
                        Spacing = Tokens.Space.s6,
                        Width = 720.0,
                        Margin = Thickness(Tokens.Space.s4, Tokens.Space.s5, Tokens.Space.s4, Tokens.Space.s7 * 2.0),
                        HorizontalAlignment = HorizontalAlignment.Center,
                        VerticalAlignment = VerticalAlignment.Center
                    )
                let title = StackPanel(Orientation = Orientation.Horizontal, Spacing = Tokens.Space.s3)

                // The app's icon, as tall as the name's line.
                try
                    use stream = Avalonia.Platform.AssetLoader.Open(Uri "avares://tambour/Assets/tambour.png")
                    let icon = Image(Name = "app icon", Source = new Avalonia.Media.Imaging.Bitmap(stream), Width = Tokens.Type.displayLine, Height = Tokens.Type.displayLine, VerticalAlignment = VerticalAlignment.Bottom)
                    // Drawn a tenth of its size: sampled smoothly, not every so many pixels.
                    RenderOptions.SetBitmapInterpolationMode(icon, Avalonia.Media.Imaging.BitmapInterpolationMode.HighQuality)
                    title.Children.Add icon
                with _ ->
                    ()

                title.Children.Add(TextBlock(Text = "Tambour", FontSize = Tokens.Type.display, FontWeight = FontWeight.SemiBold, Foreground = brush look.Text, VerticalAlignment = VerticalAlignment.Bottom))
                title.Children.Add(TextBlock(Text = "Measured data, figures and F# scripting", Foreground = brush look.Dim, VerticalAlignment = VerticalAlignment.Bottom, Margin = Thickness(0.0, 0.0, 0.0, Tokens.Space.s1)))
                panel.Children.Add title

                if startNote <> "" then
                    panel.Children.Add(TextBlock(Text = startNote, Foreground = brush look.Warning, TextWrapping = TextWrapping.Wrap))

                let columns = Avalonia.Controls.Grid(ColumnDefinitions = ColumnDefinitions $"280,{Tokens.Space.s7},*")
                let start = section "Start"
                start.Children.Add(entry "M4,1.75 H9 L12,4.75 V14.25 H4 Z M9,1.75 V4.75 H12 M8,7.5 V11.5 M6,9.5 H10" "New script" "Ctrl+N" true (fun () -> add "" None))
                start.Children.Add(entry file "Open…" "Ctrl+O" true (fun () -> chooseOpen false))
                start.Children.Add(entry folder "Open folder…" "Ctrl+Shift+O" true (fun () -> chooseOpen true))
                start.Children.Add(entry "M2.5,2.5 V13.5 H13.5 M5,10 L8,6.5 L10,8.5 L13.5,4.5" "The example figure" "" true (fun () -> add example None))
                columns.Children.Add start

                if not recent.IsEmpty then
                    let recentColumn = section "Recent"
                    Avalonia.Controls.Grid.SetColumn(recentColumn, 2)

                    for p in recent do
                        let there = File.Exists p || Directory.Exists p
                        let home = Environment.GetFolderPath Environment.SpecialFolder.UserProfile
                        let where = Path.GetDirectoryName p |> fun d -> if not (String.IsNullOrEmpty home) && d.StartsWith home then "~" + d.Substring home.Length else d
                        let icon = if Directory.Exists p then folder elif Bundle.isBundle p then bundle else file
                        let e = recentEntry icon (Path.GetFileName p) (if there then where else $"missing · {where}") there (fun () -> if there then openPath p)

                        // A bundle's tip shows the figure it was saved with, read from the file.
                        match (if there && Bundle.isBundle p then Bundle.thumbnail p else None) with
                        | Some png ->
                            let tip = StackPanel(Spacing = Tokens.Space.s2)

                            try
                                use stream = new MemoryStream(png)
                                tip.Children.Add(Image(Source = new Avalonia.Media.Imaging.Bitmap(stream), MaxWidth = 256.0, MaxHeight = 192.0))
                            with _ ->
                                ()

                            tip.Children.Add(TextBlock(Text = p))
                            ToolTip.SetTip(e, tip)
                        | None -> ToolTip.SetTip(e, (if there then p else $"{p}: no longer there"))
                        recentColumn.Children.Add e

                    let actions = StackPanel(Orientation = Orientation.Horizontal, Spacing = Tokens.Space.s1, Margin = Thickness(0.0, Tokens.Space.s2, 0.0, 0.0))
                    actions.Children.Add(quiet "Remove missing" (fun () -> setRecent (recent |> List.filter (fun p -> File.Exists p || Directory.Exists p))))
                    actions.Children.Add(quiet "Clear" (fun () -> setRecent []))
                    recentColumn.Children.Add actions
                    columns.Children.Add recentColumn

                panel.Children.Add columns

                // The menus that need no tab, as the tabs' bar has them.
                let item (header: string) (act: unit -> unit) =
                    let command = commandNamed header
                    let m = MenuItem(Header = header, InputGesture = (gesturesOf command |> List.tryHead |> Option.toObj))
                    m.Click.Add(fun _ -> act ())
                    m

                let top (header: string) (items: Control list) =
                    let m = MenuItem(Header = header)
                    for i in items do
                        m.Items.Add i |> ignore
                    m

                let recentItem = MenuItem(Header = "Open _recent", IsEnabled = not recent.IsEmpty)
                for p in recent do
                    let there = File.Exists p || Directory.Exists p
                    let m = MenuItem(Header = p, IsEnabled = there)
                    m.Click.Add(fun _ -> openPath p)
                    recentItem.Items.Add m |> ignore

                let menu = Menu(VerticalAlignment = VerticalAlignment.Center)
                menu.Items.Add(
                    top "_File" [ for h in [ "_New script"; "_Open…"; "Open _folder…" ] do
                                      yield item h (fun () -> startCommand (commandNamed h).Msg) :> Control
                                  yield recentItem
                                  yield Separator()
                                  yield item "_Quit" (fun () -> startCommand Quit) ]) |> ignore
                menu.Items.Add(top "_Edit" [ item "_Preferences…" (fun () -> startCommand OpenPreferences) ]) |> ignore
                menu.Items.Add(top "_Help" [ item "_About Tambour" (fun () -> startCommand About) ]) |> ignore

                let bar = Border(Child = menu, Height = Tokens.Height.toolbar, Padding = Thickness(Tokens.Space.s2, 0.0), Background = brush look.Surface, BorderBrush = brush look.Line, BorderThickness = Thickness(0.0, 0.0, 0.0, Tokens.border))
                let view = DockPanel()
                DockPanel.SetDock(bar, Dock.Top)
                view.Children.Add bar
                view.Children.Add(ScrollViewer(Content = panel))
                view :> Control

        // While no tab is open, the start view's keys: those of its menus, as the user has them.
        this.KeyDown.Add(fun e ->
            if workspaces.Count = 0 then
                match commandFor e.Key e.KeyModifiers with
                | Some c when (match c.Msg with NewScript | NewWorkspace | ChooseOpen _ | OpenPreferences | Quit | About -> true | _ -> false) ->
                    startCommand c.Msg
                    e.Handled <- true
                | _ -> ())

        if opening.IsEmpty then showStart ()
        else
            for script, path in opening do
                add script path

        this.ActualThemeVariantChanged.Add(fun _ ->
            refresh true
            if start.IsVisible then start.Child <- startView.Value ())

        // Closing asks about every workspace's unsaved work first, one at a time; Cancel on any
        // keeps the window open.
        this.Closing.Add(fun e ->
            if not closing && workspaces |> Seq.exists (fun w -> not w.Unsaved.IsEmpty) then
                e.Cancel <- true

                task {
                    let mutable settled = true

                    for w in List.ofSeq workspaces do
                        if settled then
                            let! ok = settle w
                            settled <- ok

                    // Closed again once this close has been cancelled and is over: a Close from
                    // inside its own Closing is not taken.
                    if settled then
                        closing <- true
                        Dispatcher.UIThread.Post(fun () -> this.Close())
                }
                |> ignore)

        // The figure out at the last start, out again, once there are tabs to show it.
        if not moved && group.Windows.Count = 1 && (preferences ()).FigureOut then
            this.Opened.Add(fun _ -> figureOut ())

        this.Closed.Add(fun _ ->
            quitting <- true
            figureIn ()

            for w in workspaces do
                (w :> IDisposable).Dispose()

            group.Leave this

            // The group's other windows keep their tabs for the next start.
            match Seq.tryHead group.Windows with
            | Some other -> (other :?> MainWindow).Keep()
            | None -> ())

    new(opening: (string * string option) list) = new MainWindow(opening, new WindowGroup(), false)
    new(script: string, path: string option) = new MainWindow([ script, path ])
    new() = new MainWindow(example, None)
    new(script: string) = new MainWindow(script, None)

    /// The window the app starts with: the tabs open when it last closed, those whose files are
    /// gone dropped with a note, and `path` if one is given; the start view where that is nothing.
    static member Start(path: string option) =
        let saved =
            match App.SettingsDirectory with
            | null -> Preferences.defaults
            | dir -> Preferences.read dir

        let there, gone = saved.Tabs |> List.partition File.Exists
        let window = new MainWindow([ for p in there -> "", Some p ])

        match List.tryItem saved.Shown saved.Tabs |> Option.bind (fun p -> List.tryFindIndex ((=) p) there) with
        | Some i -> window.ShowTab i
        | None -> ()

        match path with
        | Some p -> window.Open p
        | None -> ()

        if not gone.IsEmpty then
            let names = String.Join(", ", gone |> List.map Path.GetFileName)
            window.Tell $"Not opened again, as it is no longer there: {names}"

        window

    /// Shows a tab.
    member _.ShowTab(i: int) = show i

    /// Opens a script or a project directory in a tab: the one showing it, or a new one.
    member _.Open(path: string) = openPath path

    /// Tells something: in the tab shown, or on the start view.
    member _.Tell(text: string) =
        if active >= 0 then
            workspaces.[active].Post(Note text)
        else
            startNote <- text
            start.Child <- startView.Value ()

    /// Whether the start view is shown, there being no tab.
    member _.Starting = workspaces.Count = 0

    /// The scripts of its tabs that have one, in their order.
    member _.Paths = [ for w in workspaces do match w.Location with Some p -> p | None -> () ]

    /// Whether a place on the screen is inside it.
    member this.Covers(screen: PixelPoint) =
        this.IsVisible && Rect(this.ClientSize).Contains(this.PointToClient screen)

    /// Takes a workspace's tab from another window of its group, and shows it.
    member _.Take(w: Workspace) = take w

    /// Moves a tab into a new window of the group, which it returns.
    member _.MoveToNewWindow(w: Workspace) = detach w None

    /// The figure's own window while the figure is out, or null.
    member _.FigureWindow: FigureWindow = Option.toObj figure

    /// Whether the drop target is shown, where a dragged figure would dock.
    member _.DropShown = dropTarget.IsVisible

    /// Moves a tab into another window of the group.
    member _.MoveTo(w: Workspace, target: MainWindow) = give w target

    /// Writes the tabs kept for the next start again, as they are now.
    member _.Keep() = refresh true

    /// Closes a tab without asking, what it showed being gone.
    member _.Forget(w: Workspace) = forget w

    /// The workspaces, in their tabs' order, and the one shown.
    member _.Workspaces: Workspace list = List.ofSeq workspaces
    member _.Active = workspaces.[active]

    /// Sends the shown workspace's loop a message.
    member _.Post(msg: Msg) = workspaces.[active].Post msg

    /// The shown workspace's workers' start, for whoever waits on it.
    member _.Started = workspaces.[active].Started

    /// The language service's start.
    member _.LanguageReady = language.Ready

    /// The scripts and projects opened, most recent first.
    member _.Recent = recent

    /// What is asked for a new name, and before files are deleted; a test answers them itself.
    member _.AskName
        with get () = askName
        and set (value: string -> string -> Task<string option>) = askName <- value

    /// Asks which of the other tabs' tables to copy; a test's stands in for the dialog.
    member _.PickTable
        with get () = pickTable
        and set (value: (string * Tambour.Data.Table) list -> Task<Tambour.Data.Table option>) = pickTable <- value

    member _.ConfirmDelete
        with get () = confirmDelete
        and set (value: string list -> Task<bool>) = confirmDelete <- value

    /// What is asked where a question has two answers, as whether a renamed table's uses follow.
    member _.Confirm
        with get () = confirm
        and set (value: string -> string -> string -> Task<bool>) = confirm <- value

    /// What is asked before unsaved work is dropped; a test answers it itself.
    member _.Ask
        with get () = ask
        and set (value: string list -> Task<Unsaved>) = ask <- value
