/// Tabs, each a workspace, and the question before unsaved work is dropped (gate 15 (a), and of
/// (b) what needs no tables): in the window with real workers behind it.
[<Xunit.Collection("workers")>]
module Tambour.Tests.TabsTests

open System
open System.Diagnostics
open System.IO
open System.Linq
open System.Threading
open System.Threading.Tasks
open Avalonia.Controls
open Avalonia.Headless
open Avalonia.Headless.XUnit
open Avalonia.Input
open Avalonia.Threading
open Avalonia.VisualTree
open Tambour
open Xunit

let private pumpUntil (seconds: float) (what: string) (ready: unit -> bool) =
    // A shared runner is slower than a desk: three times the wait there.
    let seconds = if Environment.GetEnvironmentVariable "GITHUB_ACTIONS" = "true" then 3.0 * seconds else seconds
    let clock = Stopwatch.StartNew()

    while not (ready ()) do
        if clock.Elapsed.TotalSeconds > seconds then
            failwith $"{what} did not happen within {seconds} s"

        Dispatcher.UIThread.RunJobs()
        Thread.Sleep 10

let private press (window: Window) (key: Key) (modifiers: RawInputModifiers) =
    window.KeyPress(key, modifiers, PhysicalKey.None, null)
    window.KeyRelease(key, modifiers, PhysicalKey.None, null)
    Dispatcher.UIThread.RunJobs()

/// The editor of the workspace shown, once its tab is laid out.
let private editorOf (window: Shell.MainWindow) =
    pumpUntil 10.0 "the tab's editor" (fun () -> window.Active.GetVisualDescendants().OfType<ScriptEditor>().Any())
    window.Active.GetVisualDescendants().OfType<ScriptEditor>().Single()

let private typeInto (window: Shell.MainWindow) (text: string) =
    let editor = editorOf window
    editor.Editor.CaretOffset <- editor.Text.Length
    editor.Editor.TextArea.PerformTextInput text
    Dispatcher.UIThread.RunJobs()

/// Waits for the shown tab's run to end well; where it does not, says how it stands.
let private ran (seconds: float) (what: string) (window: Shell.MainWindow) =
    let texts () =
        window.Active.GetVisualDescendants().OfType<TextBlock>() |> Seq.map (fun b -> b.Text) |> Seq.filter (fun t -> not (String.IsNullOrEmpty t)) |> List.ofSeq

    try
        pumpUntil seconds what (fun () -> texts () |> List.exists (fun t -> t.StartsWith "ran in"))
    with e ->
        let status = texts () |> List.filter (fun t -> t.StartsWith "the script" || t.StartsWith "starting" || t.Contains "worker" || t.StartsWith "running") |> String.concat " | "
        failwith $"{e.Message}; the status: {status}"

/// Closes the window, answering Don't save, and waits until it has closed, workers and all.
let private closeAll (window: Shell.MainWindow) =
    let closed = ref false
    window.Closed.Add(fun _ -> closed.Value <- true)
    window.Ask <- fun _ -> Task.FromResult Discard
    window.Close()
    pumpUntil 5.0 "the window closed" (fun () -> closed.Value)

/// Answers the question before unsaved work is dropped, counting each time it is asked.
let private answering (window: Shell.MainWindow) (answer: Unsaved) =
    let asked = ref 0

    window.Ask <-
        fun names ->
            asked.Value <- asked.Value + 1
            Assert.NotEmpty names
            Task.FromResult answer

    asked

[<AvaloniaFact>]
let ``each tab is a workspace of its own, and switching keeps each as it was`` () =
    let window = new Shell.MainWindow("let first = 1\n")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)

    press window Key.N RawInputModifiers.Control
    Assert.Equal(2, window.Workspaces.Length)
    Assert.Same(window.Workspaces.[1], window.Active)
    Assert.Equal("", (editorOf window).Text)
    typeInto window "let second = 2\n"
    let caret = (editorOf window).Editor.CaretOffset

    // Ctrl+Tab round the ends, and back: each editor has its own text, and the caret stays.
    press window Key.Tab RawInputModifiers.Control
    Assert.Same(window.Workspaces.[0], window.Active)
    Assert.Equal("let first = 1\n", (editorOf window).Text)
    press window Key.Tab (RawInputModifiers.Control ||| RawInputModifiers.Shift)
    Assert.Same(window.Workspaces.[1], window.Active)
    Assert.Equal("let second = 2\n", (editorOf window).Text)
    Assert.Equal(caret, (editorOf window).Editor.CaretOffset)
    Assert.StartsWith("untitled •", window.Title)

    match Environment.GetEnvironmentVariable "TAMBOUR_CHECK_OUT" with
    | null
    | "" -> ()
    | dir ->
        use frame = window.CaptureRenderedFrame()
        frame.Save(Path.Combine(dir, "tabs.png"), Avalonia.Media.Imaging.PngBitmapEncoderOptions.Default)

    // A tab's history is its own: Undo here leaves the other tab's text alone.
    window.Post Shell.Undo
    Dispatcher.UIThread.RunJobs()
    Assert.Equal("", (editorOf window).Text)
    Assert.Equal("let first = 1\n", window.Workspaces.[0].GetVisualDescendants().OfType<ScriptEditor>().Single().Text)

    closeAll window

/// Gate 15 (a) for a tab: Ctrl+W on unsaved work asks; Cancel keeps the tab, its text and its
/// history; Don't save closes it; Save writes the file first.
[<AvaloniaFact>]
let ``closing a tab asks first, and Cancel keeps everything`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-tabs").FullName
    let file = Path.Combine(dir, "kept.fsx")
    File.WriteAllText(file, "let kept = 1\n")
    let window = new Shell.MainWindow("", Some file)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    pumpUntil 10.0 "the script" (fun () -> (editorOf window).Text = "let kept = 1\n")

    // Nothing unsaved: Ctrl+W closes without asking, and an empty tab takes its place.
    press window Key.N RawInputModifiers.Control
    let asked = answering window Keep
    press window Key.W RawInputModifiers.Control
    pumpUntil 5.0 "the tab closed" (fun () -> window.Workspaces.Length = 1)
    Assert.Equal(0, asked.Value)

    // Unsaved, and Cancel: the tab stays, as it was.
    typeInto window "// more\n"
    let text = (editorOf window).Text
    press window Key.W RawInputModifiers.Control
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(1, asked.Value)
    Assert.Equal(1, window.Workspaces.Length)
    Assert.Equal(text, (editorOf window).Text)
    window.Post Shell.Undo
    Dispatcher.UIThread.RunJobs()
    Assert.Equal("let kept = 1\n", (editorOf window).Text)
    window.Post Shell.Redo
    Dispatcher.UIThread.RunJobs()

    // Save: the file is written, then the tab goes.
    let asked = answering window SaveIt
    press window Key.W RawInputModifiers.Control
    pumpUntil 5.0 "the saved tab closed, the start view in its place" (fun () -> window.Starting)
    Assert.Equal(1, asked.Value)
    Assert.Equal(text, File.ReadAllText file)

    // Don't save: the tab goes, and the file keeps what was saved.
    window.Open file
    pumpUntil 10.0 "the script again" (fun () -> (editorOf window).Text = text)
    typeInto window "// dropped\n"
    let asked = answering window Discard
    press window Key.W RawInputModifiers.Control
    pumpUntil 5.0 "the tab dropped" (fun () -> window.Starting)
    Assert.Equal(1, asked.Value)
    Assert.Equal(text, File.ReadAllText file)
    closeAll window

/// Gate 15 (a) for the window: Quit and closing ask about each tab's unsaved work; Cancel keeps
/// the window open with its tabs as they were.
[<AvaloniaFact>]
let ``quitting asks about every unsaved tab, and Cancel keeps the window`` () =
    let window = new Shell.MainWindow("")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let closed = ref false
    window.Closed.Add(fun _ -> closed.Value <- true)
    typeInto window "let a = 1\n"
    press window Key.N RawInputModifiers.Control
    typeInto window "let b = 2\n"

    let asked = answering window Keep
    press window Key.Q RawInputModifiers.Control
    pumpUntil 5.0 "the question" (fun () -> asked.Value = 1)
    Dispatcher.UIThread.RunJobs()
    Assert.False closed.Value
    Assert.Equal(2, window.Workspaces.Length)
    Assert.Equal("let a = 1\n", window.Workspaces.[0].GetVisualDescendants().OfType<ScriptEditor>().Single().Text)

    // Don't save, asked once for each unsaved tab.
    let asked = answering window Discard
    window.Close()
    pumpUntil 5.0 "the window closed" (fun () -> closed.Value)
    Assert.Equal(2, asked.Value)

/// Opening a file goes to its tab where one shows it, takes an untouched tab, and otherwise opens
/// a new one.
[<AvaloniaFact>]
let ``opening takes an untouched tab, and finds a tab already showing the file`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-open").FullName
    let a = Path.Combine(dir, "a.fsx")
    let b = Path.Combine(dir, "b.fsx")
    File.WriteAllText(a, "let a = 1\n")
    File.WriteAllText(b, "let b = 2\n")
    let window = new Shell.MainWindow("")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)

    window.Post(Shell.OpenTab a)
    pumpUntil 10.0 "a in the untouched tab" (fun () -> window.Active.Path = Some a)
    Assert.Equal(1, window.Workspaces.Length)

    window.Post(Shell.OpenTab b)
    pumpUntil 10.0 "b in a tab of its own" (fun () -> window.Workspaces.Length = 2 && window.Active.Path = Some b)

    window.Post(Shell.OpenTab a)
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(2, window.Workspaces.Length)
    Assert.Equal(Some a, window.Active.Path)
    closeAll window

/// A closed window's tabs stop with it, their file watchers with them: a message posted to one
/// afterwards reaches neither it nor the closed window.
[<AvaloniaFact>]
let ``a closed window's tabs take nothing more`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-closed").FullName
    let a = Path.Combine(dir, "a.fsx")
    File.WriteAllText(a, "let a = 1\n")
    let window = new Shell.MainWindow("")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    window.Post(Shell.OpenTab a)
    pumpUntil 10.0 "a in the tab" (fun () -> window.Active.Path = Some a)
    let tab = window.Active
    closeAll window

    tab.Post(Shell.Renamed(Path.Combine(dir, "b.fsx")))
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(Some a, tab.Path)

let private trial (name: string) (column: string) : Tambour.Data.Table =
    { Name = name
      Columns = [ { Name = column; Unit = null; Values = Tambour.Data.Floats [| 1.0; 2.0 |]; Uncertainty = None } ] }

/// A workspace's directory: its script, its tables in `tables/`, and `workspace.json`. It opens
/// with those tables, its prelude reads them from there, and saving keeps them there.
[<AvaloniaFact>]
let ``a workspace keeps its tables in tables/ and its settings in workspace.json`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-workspace").FullName
    Project.makeWorkspace dir
    Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", "runs.csv")) (trial "runs" "auc")
    File.WriteAllText(Path.Combine(dir, "figure.fsx"), "let n = runs.Length\n")
    let window = new Shell.MainWindow("", Some dir)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    pumpUntil 10.0 "the script" (fun () -> (editorOf window).Text.Contains "runs.Length")

    let prelude = File.ReadAllText(Path.Combine(dir, "prelude.fsx"))
    Assert.Contains("\"tables/runs.csv\"", prelude)
    Assert.False(File.Exists(Path.Combine(dir, "runs.csv")))

    typeInto window "// saved\n"
    press window Key.S RawInputModifiers.Control
    pumpUntil 10.0 "the save" (fun () -> window.Active.Unsaved.IsEmpty)
    Assert.True(File.Exists(Path.Combine(dir, Project.WorkspaceFile)))
    Assert.False(File.Exists(Path.Combine(dir, Project.FileName)))
    Assert.True(File.Exists(Path.Combine(dir, "tables", "runs.csv")))
    Assert.False(File.Exists(Path.Combine(dir, "runs.csv")))
    closeAll window

/// A new tab given a table is saved as a workspace of its own: a directory named as its script.
[<AvaloniaFact>]
let ``a new workspace with a table saves as a directory of its own`` () =
    let parent = (Directory.CreateTempSubdirectory "tambour-new").FullName
    let window = new Shell.MainWindow("")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    window.Post Shell.NewTable
    pumpUntil 10.0 "the table" (fun () -> not window.Active.Unsaved.IsEmpty)
    window.Post(Shell.SaveAs(Path.Combine(parent, "paper.fsx")))
    let dir = Path.Combine(parent, "paper")
    pumpUntil 10.0 "the save" (fun () -> window.Active.Unsaved.IsEmpty)
    Assert.Equal(Some(Path.Combine(dir, "paper.fsx")), window.Active.Path)
    Assert.True(File.Exists(Path.Combine(dir, "paper.fsx")))
    Assert.True(File.Exists(Path.Combine(dir, "tables", "table.csv")))
    Assert.True(File.Exists(Path.Combine(dir, Project.WorkspaceFile)))
    Assert.Contains("\"tables/table.csv\"", File.ReadAllText(Path.Combine(dir, "prelude.fsx")))
    closeAll window

/// A workspace not saved yet has its tables in scope as one saved has: checked, and run.
[<AvaloniaFact>]
let ``a new workspace's tables are in scope before it is saved`` () =
    let window = new Shell.MainWindow("")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    window.Post Shell.NewTable
    pumpUntil 10.0 "the table" (fun () -> not window.Active.Unsaved.IsEmpty)
    typeInto window "let n = table.Length\nlet m = nowhere\n"
    let editor = editorOf window
    pumpUntil 60.0 "the check" (fun () -> editor.Problems.Length > 0)
    Assert.All(editor.Problems, fun d -> Assert.Equal(2, d.StartLine))

    // A row's columns complete.
    let script = "let r = table.[0]\n"
    editor.Text <- script
    editor.Editor.CaretOffset <- script.Length
    editor.Editor.TextArea.PerformTextInput "r"
    editor.Editor.TextArea.PerformTextInput "."
    pumpUntil 30.0 "the completion list" (fun () -> editor.Completions.Length > 0)
    Assert.Contains("x", editor.Completions)
    Assert.Contains("y", editor.Completions)

    // And the script runs with them: its output, which no run before had.
    window.Post(Shell.ShowBottom 1)
    editor.Editor.Document.Text <- "printfn \"%d rows\" table.Length\n"
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)

    let output () =
        window.GetVisualDescendants().OfType<TextBox>() |> Seq.map (fun b -> b.Text) |> Seq.filter (fun t -> not (isNull t)) |> String.concat " | "

    (try
        pumpUntil 30.0 "the run's output" (fun () -> (output ()).Contains "10 rows")
     with e ->
        failwith $"{e.Message}: {output ()}")

    closeAll window

/// Gate 15 (b): two tabs with different tables; each script compiles against its own, and a name
/// from the other's tables is not in scope.
[<AvaloniaFact>]
let ``two tabs each compile against their own tables only`` () =
    let workspace (name: string) (table: Tambour.Data.Table) (script: string) =
        let dir = Path.Combine((Directory.CreateTempSubdirectory "tambour-two").FullName, name)
        Directory.CreateDirectory dir |> ignore
        Project.makeWorkspace dir
        Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", table.Name + ".csv")) table
        File.WriteAllText(Path.Combine(dir, "figure.fsx"), script)
        dir

    let a = workspace "a" (trial "alpha" "x") "let n = alpha.Length\nlet m = beta.Length\n"
    let b = workspace "b" (trial "beta" "y") "let n = beta.Length\nlet m = alpha.Length\n"
    let window = new Shell.MainWindow("", Some a)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    window.Post(Shell.OpenTab b)
    pumpUntil 10.0 "the second tab" (fun () -> window.Workspaces.Length = 2)

    let problems () =
        let editor = editorOf window
        pumpUntil 60.0 "the check" (fun () -> editor.Problems.Length > 0)
        editor.Problems

    // Each knows its own table (line 1), given it with no line of the script's, and not the
    // other's (line 2): b's tab is shown first, then a's.
    for other in [ "alpha"; "beta" ] do
        let found = problems ()
        Assert.All(found, fun p -> Assert.Equal(2, p.StartLine))
        Assert.Contains(found, fun p -> p.Message.Contains other)
        press window Key.Tab RawInputModifiers.Control

    closeAll window

/// A table copied from another tab: the other tabs' tables offered, the one picked added to this
/// workspace as one step that an undo takes back, and the tab it came from left as it was.
[<AvaloniaFact>]
let ``a table is copied from another tab into this one`` () =
    let workspace (name: string) (table: Tambour.Data.Table) =
        let dir = Path.Combine((Directory.CreateTempSubdirectory "tambour-copy").FullName, name)
        Directory.CreateDirectory dir |> ignore
        Project.makeWorkspace dir
        Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", table.Name + ".csv")) table
        File.WriteAllText(Path.Combine(dir, "figure.fsx"), "let n = 1\n")
        dir

    let a = workspace "a" (trial "alpha" "x")
    let b = workspace "b" (trial "beta" "y")
    let window = new Shell.MainWindow("", Some a)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    pumpUntil 10.0 "the first tab's table" (fun () -> window.Active.Tables |> List.exists (fun t -> t.Name = "alpha"))
    window.Post(Shell.OpenTab b)
    pumpUntil 10.0 "the second tab" (fun () -> window.Workspaces.Length = 2 && window.Active.Tables |> List.exists (fun t -> t.Name = "beta"))
    let first = window.Workspaces.[0]

    let mutable offered = []
    window.PickTable <- fun choices ->
        offered <- [ for _, t in choices -> t.Name ]
        Task.FromResult(choices |> List.tryPick (fun (_, t) -> if t.Name = "alpha" then Some t else None))

    window.Post Shell.ChooseCopyTable
    pumpUntil 5.0 "the copy" (fun () -> window.Active.Tables |> List.exists (fun t -> t.Name = "alpha"))
    Assert.Equal<string list>([ "alpha" ], offered)
    let copy = window.Active.Tables |> List.find (fun t -> t.Name = "alpha")
    Assert.Equal<Tambour.Data.Column list>((first.Tables |> List.find (fun t -> t.Name = "alpha")).Columns, copy.Columns)
    Assert.Equal<string list>([ "alpha" ], [ for t in first.Tables -> t.Name ])

    window.Post Shell.Undo
    pumpUntil 5.0 "the copy undone" (fun () -> window.Active.Tables |> List.forall (fun t -> t.Name <> "alpha"))
    closeAll window

/// Gate 15 (b): fifteen open tabs hold no workers until one runs, and then only that one; workers
/// start when a tab first runs.
[<AvaloniaFact>]
let ``fifteen tabs hold workers only where something ran`` () =
    let window = new Shell.MainWindow("let a = 1\n")
    window.Show()

    for _ in 2..15 do
        press window Key.N RawInputModifiers.Control

    Assert.Equal(15, window.Workspaces.Length)
    Assert.All(window.Workspaces, fun w -> Assert.False w.HasWorkers)

    typeInto window "let b = 2\n"
    press window Key.F5 RawInputModifiers.None
    pumpUntil 30.0 "the run" (fun () -> window.Active.HasWorkers && window.Active.Started.IsCompleted)
    Assert.Equal(1, window.Workspaces |> List.filter (fun w -> w.HasWorkers) |> List.length)
    closeAll window

/// A tab in the background gives its workers up once they are idle past the limit, and keeps its
/// figure; its next run starts them again with its tables, so a script that reads one still runs.
[<AvaloniaFact>]
let ``a tab in the background drops idle workers, and its next run has its tables again`` () =
    let limit, check = Shell.Workspace.IdleLimit, Shell.Workspace.IdleCheck
    Shell.Workspace.IdleLimit <- TimeSpan.FromMilliseconds 300.0
    Shell.Workspace.IdleCheck <- TimeSpan.FromMilliseconds 100.0

    try
        let dir = (Directory.CreateTempSubdirectory "tambour-idle").FullName
        Project.makeWorkspace dir
        Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", "runs.csv")) (trial "runs" "auc")

        let script =
            "let fig =\n    plot runs {\n        x U.one (fun r -> r.auc)\n        y U.one (fun r -> r.auc)\n        layer GeomPoint\n    }\n"

        File.WriteAllText(Path.Combine(dir, "figure.fsx"), script)
        let window = new Shell.MainWindow("", Some dir)
        window.Show()
        let pane () = window.Active.GetVisualDescendants().OfType<FigurePane>().Single()
        pumpUntil 60.0 "the figure" (fun () -> window.Active.HasWorkers && not (isNull (pane ()).Picture))
        let first = window.Active

        // In the background and idle: its workers go. Ctrl+N would make a script in this
        // workspace; Ctrl+Shift+N opens another.
        press window Key.N (RawInputModifiers.Control ||| RawInputModifiers.Shift)
        pumpUntil 5.0 "the workers dropped" (fun () -> not first.HasWorkers)

        // Shown again: the figure is still there, with no worker behind it.
        press window Key.Tab RawInputModifiers.Control
        Assert.Same(first, window.Active)
        pumpUntil 5.0 "the pane" (fun () -> window.Active.GetVisualDescendants().OfType<FigurePane>().Any())
        let kept = (pane ()).Picture
        Assert.NotNull kept
        Assert.False first.HasWorkers

        // Run again: started, given the table, and the script reads it.
        press window Key.F5 RawInputModifiers.None
        pumpUntil 30.0 "the figure redrawn" (fun () -> not (obj.ReferenceEquals((pane ()).Picture, kept)) && not (isNull (pane ()).Picture))
        Assert.True first.HasWorkers
        Assert.DoesNotContain("•", window.Title)
        closeAll window
    finally
        Shell.Workspace.IdleLimit <- limit
        Shell.Workspace.IdleCheck <- check

/// Gate 15 (d): what was opened is listed most recent first, kept in the user's settings for the
/// next start; the list drops what is gone from disk only when asked, and nothing still there.
[<AvaloniaFact>]
let ``the recent list is kept across starts and drops only what is gone`` () =
    let settings = (Directory.CreateTempSubdirectory "tambour-settings").FullName
    let before = App.SettingsDirectory
    App.SettingsDirectory <- settings

    try
        let dir = (Directory.CreateTempSubdirectory "tambour-recent").FullName
        let a = Path.Combine(dir, "a.fsx")
        let b = Path.Combine(dir, "b.fsx")
        File.WriteAllText(a, "let a = 1\n")
        File.WriteAllText(b, "let b = 2\n")
        let window = new Shell.MainWindow("")
        window.Show()
        window.Post(Shell.OpenTab a)
        window.Post(Shell.OpenTab b)
        window.Post(Shell.OpenTab a)
        pumpUntil 10.0 "both opened" (fun () -> window.Workspaces.Length = 2)
        Assert.Equal<string list>([ a; b ], window.Recent)
        closeAll window

        // The next start has them, and a file deleted since is dropped only on Remove missing.
        File.Delete b
        let again = new Shell.MainWindow("")
        again.Show()
        Assert.Equal<string list>([ a; b ], again.Recent)
        again.Post(Shell.ForgetRecent true)
        Assert.Equal<string list>([ a ], again.Recent)
        Assert.Equal<string list>([ a ], (Preferences.read settings).Recent)
        closeAll again
    finally
        App.SettingsDirectory <- before

/// Gate 15 (d): the open tabs come back at the next start, in their order with the one shown; a
/// script gone since is dropped with a note; with no tab open the start view is shown, and its
/// New script opens one.
[<AvaloniaFact>]
let ``the open tabs come back at the next start, and with none the start view`` () =
    let settings = (Directory.CreateTempSubdirectory "tambour-settings").FullName
    let before = App.SettingsDirectory
    App.SettingsDirectory <- settings

    try
        let a = Path.Combine((Directory.CreateTempSubdirectory "tambour-a").FullName, "a.fsx")
        let b = Path.Combine((Directory.CreateTempSubdirectory "tambour-b").FullName, "b.fsx")
        File.WriteAllText(a, "let a = 1\n")
        File.WriteAllText(b, "let b = 2\n")
        let window = new Shell.MainWindow("", Some a)
        window.Show()
        window.Open b
        pumpUntil 10.0 "both opened" (fun () -> window.Workspaces |> List.map (fun w -> w.Path) = [ Some a; Some b ])
        window.ShowTab 0
        Dispatcher.UIThread.RunJobs()
        closeAll window

        let again = Shell.MainWindow.Start None
        again.Show()
        pumpUntil 10.0 "the tabs again" (fun () -> again.Workspaces |> List.map (fun w -> w.Path) = [ Some a; Some b ])
        Assert.Equal(Some a, again.Active.Path)
        pumpUntil 10.0 "a's script" (fun () -> (editorOf again).Text = "let a = 1\n")
        closeAll again

        // b gone: a alone, and a note naming b.
        File.Delete b
        let third = Shell.MainWindow.Start None
        third.Show()
        pumpUntil 10.0 "a again" (fun () -> third.Workspaces |> List.map (fun w -> w.Path) = [ Some a ])
        let texts () = third.Active.GetVisualDescendants().OfType<TextBlock>() |> Seq.map (fun t -> t.Text) |> Seq.filter (fun t -> not (isNull t)) |> List.ofSeq
        pumpUntil 5.0 "the note" (fun () -> texts () |> List.exists (fun t -> t.Contains "no longer there: b.fsx"))

        // The last tab closed: the start view, kept so for the next start.
        press third Key.W RawInputModifiers.Control
        pumpUntil 5.0 "the start view" (fun () -> third.Starting)
        Assert.Empty((Preferences.read settings).Tabs)
        let shown () = third.GetVisualDescendants().OfType<TextBlock>() |> Seq.filter (fun t -> t.IsEffectivelyVisible) |> Seq.map (fun t -> t.Text) |> List.ofSeq
        pumpUntil 5.0 "its entries" (fun () -> [ "New script"; "Open…"; "Open folder…"; "a.fsx" ] |> List.forall (fun e -> List.contains e (shown ())))

        match Environment.GetEnvironmentVariable "TAMBOUR_CHECK_OUT" with
        | null
        | "" -> ()
        | out ->
            use frame = third.CaptureRenderedFrame()
            frame.Save(Path.Combine(out, "start.png"), Avalonia.Media.Imaging.PngBitmapEncoderOptions.Default)

        press third Key.N RawInputModifiers.Control
        pumpUntil 5.0 "a new tab" (fun () -> third.Workspaces.Length = 1 && not third.Starting)
        closeAll third

        let fourth = Shell.MainWindow.Start None
        Assert.True(fourth.Starting)
        fourth.Close()
    finally
        App.SettingsDirectory <- before

/// A tab moved to a window of its own keeps its script, its history and its run; moved back, the
/// window it went to closes with its last tab; and the language service they share outlives the
/// window the tab came from.
[<AvaloniaFact>]
let ``a tab moved to a window of its own keeps its work, and comes back`` () =
    let window = new Shell.MainWindow("let a = 1\n")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    typeInto window "// typed\n"
    let moved = window.Active
    let text = (editorOf window).Text
    press window Key.N RawInputModifiers.Control
    pumpUntil 5.0 "a second tab" (fun () -> window.Workspaces.Length = 2)
    window.ShowTab 0

    let other = window.MoveToNewWindow moved
    pumpUntil 5.0 "the move" (fun () -> other.Workspaces = [ moved ] && window.Workspaces.Length = 1)
    Assert.Equal(text, (editorOf other).Text)
    other.Post Shell.Undo
    pumpUntil 5.0 "its history, there" (fun () -> (editorOf other).Text = "let a = 1\n")
    other.Post Shell.Redo
    pumpUntil 5.0 "and again" (fun () -> (editorOf other).Text = text)
    let ran (w: Shell.MainWindow) () = w.Active.GetVisualDescendants().OfType<TextBlock>() |> Seq.exists (fun b -> not (isNull b.Text) && b.Text.StartsWith "ran in")
    other.Post Shell.Run
    pumpUntil 30.0 "a run in its new window" (ran other)

    // Back: the window it went to closes, as it has no tab left.
    let closed = ref false
    other.Closed.Add(fun _ -> closed.Value <- true)
    other.MoveTo(moved, window)
    pumpUntil 5.0 "the way back" (fun () -> closed.Value && window.Workspaces.Length = 2 && obj.ReferenceEquals(window.Active, moved))

    // Out again, and the first window closed: the language service still checks the moved script.
    let third = window.MoveToNewWindow moved
    pumpUntil 5.0 "the second move" (fun () -> third.Workspaces = [ moved ])
    closeAll window
    typeInto third "let wrong: int = \"text\"\n"
    let problems () = third.Active.GetVisualDescendants().OfType<TextBlock>() |> Seq.exists (fun b -> not (isNull b.Text) && b.Text.StartsWith "1 error")
    pumpUntil 30.0 "the error, found after the first window closed" problems
    closeAll third

/// A script in a project's directory, opened on its own, opens in its project, with its tables.
[<AvaloniaFact>]
let ``a script opened on its own in a workspace has its tables`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-inside").FullName
    Project.makeWorkspace dir
    Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", "runs.csv")) (trial "runs" "auc")
    let script = Path.Combine(dir, "second.fsx")
    File.WriteAllText(script, "let n = runs.Length\n")
    let window = new Shell.MainWindow("", Some script)
    window.Show()
    pumpUntil 10.0 "the script" (fun () -> (editorOf window).Text.Contains "runs.Length")
    Assert.Equal(Some dir, window.Active.Project)
    let ran () = window.Active.GetVisualDescendants().OfType<TextBlock>() |> Seq.exists (fun b -> not (isNull b.Text) && b.Text.StartsWith "ran in")
    pumpUntil 60.0 "a clean run against its tables" ran
    closeAll window

/// Save all saves every tab with unsaved work; Close project closes the tabs of that project and
/// leaves the others.
[<AvaloniaFact>]
let ``save all saves every tab, and close project closes only its tabs`` () =
    let project = (Directory.CreateTempSubdirectory "tambour-project").FullName
    File.WriteAllText(Path.Combine(project, "one.fsx"), "let one = 1\n")
    let other = Path.Combine((Directory.CreateTempSubdirectory "tambour-other").FullName, "other.fsx")
    File.WriteAllText(other, "let other = 1\n")
    let window = new Shell.MainWindow("", Some project)
    window.Show()
    pumpUntil 10.0 "the project" (fun () -> (editorOf window).Text = "let one = 1\n")
    typeInto window "// one\n"
    window.Post(Shell.OpenTab other)
    pumpUntil 10.0 "the other" (fun () -> window.Workspaces.Length = 2 && (editorOf window).Text = "let other = 1\n")
    typeInto window "// other\n"

    press window Key.S (RawInputModifiers.Control ||| RawInputModifiers.Alt)
    pumpUntil 10.0 "both saved" (fun () -> window.Workspaces |> List.forall (fun w -> w.Unsaved.IsEmpty))
    Assert.Equal("let one = 1\n// one\n", File.ReadAllText(Path.Combine(project, "one.fsx")))
    Assert.Equal("let other = 1\n// other\n", File.ReadAllText other)

    press window Key.Tab RawInputModifiers.Control
    Assert.Equal(Some project, window.Active.Project)
    window.Post Shell.CloseProject
    pumpUntil 5.0 "the project's tab closed" (fun () -> window.Workspaces.Length = 1)
    Assert.Equal(Some other, window.Active.Path)
    closeAll window

/// Save as puts the workspace in a directory of its own, named as the script, with its tables.
[<AvaloniaFact>]
let ``save as makes a new workspace of the tab, its tables with it`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-saveas").FullName
    Project.makeWorkspace dir
    Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", "runs.csv")) (trial "runs" "auc")
    File.WriteAllText(Path.Combine(dir, "figure.fsx"), "let x = 1\n")
    let parent = (Directory.CreateTempSubdirectory "tambour-saveas-to").FullName
    let window = new Shell.MainWindow("", Some dir)
    window.Show()
    pumpUntil 10.0 "the workspace" (fun () -> (editorOf window).Text = "let x = 1\n")
    window.Post(Shell.SaveAs(Path.Combine(parent, "copy.fsx")))
    let copy = Path.Combine(parent, "copy")
    pumpUntil 10.0 "the copy" (fun () -> File.Exists(Path.Combine(copy, "copy.fsx")))
    Assert.Equal("let x = 1\n", File.ReadAllText(Path.Combine(copy, "copy.fsx")))
    Assert.True(File.Exists(Path.Combine(copy, "tables", "runs.csv")))
    Assert.True(File.Exists(Path.Combine(dir, "tables", "runs.csv")))
    Assert.Equal(Some copy, window.Active.Project)
    closeAll window

/// The project's scripts in the file list, and what it does to them: duplicate, rename (the
/// project's settings and the tab showing it follow), and delete, which asks first, naming each
/// file; Cancel removes none, and Delete exactly those named, closing a tab that showed one.
[<AvaloniaFact>]
let ``the file list duplicates, renames and deletes a project's scripts`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-files").FullName
    let one = Path.Combine(dir, "one.fsx")
    File.WriteAllText(one, "let one = 1\n")
    File.WriteAllText(Path.Combine(dir, "two.fsx"), "let two = 2\n")
    Project.write dir (Project.defaults "one.fsx")
    let window = new Shell.MainWindow("", Some dir)
    window.Show()
    pumpUntil 10.0 "the project" (fun () -> (editorOf window).Text = "let one = 1\n")
    let listed () = window.Active.GetVisualDescendants().OfType<TextBlock>() |> Seq.map (fun t -> t.Text) |> Seq.filter (fun t -> not (isNull t)) |> List.ofSeq
    pumpUntil 5.0 "the list" (fun () -> listed () |> List.exists (fun t -> t.StartsWith "two.fsx"))

    // Duplicate: a copy beside it, listed.
    window.Post(Shell.DuplicateFile(Path.Combine(dir, "two.fsx")))
    pumpUntil 5.0 "the copy listed" (fun () -> listed () |> List.exists (fun t -> t.StartsWith "two copy.fsx"))
    Assert.Equal("let two = 2\n", File.ReadAllText(Path.Combine(dir, "two copy.fsx")))

    match Environment.GetEnvironmentVariable "TAMBOUR_CHECK_OUT" with
    | null
    | "" -> ()
    | out ->
        use frame = window.CaptureRenderedFrame()
        frame.Save(Path.Combine(out, "files.png"), Avalonia.Media.Imaging.PngBitmapEncoderOptions.Default)

    // Rename the shown script: moved, named so in the settings, and the tab follows it.
    window.AskName <- fun _ current -> Assert.Equal("one", current); Task.FromResult(Some "first")
    window.Post(Shell.RenameFile one)
    let first = Path.Combine(dir, "first.fsx")
    pumpUntil 5.0 "the tab following" (fun () -> window.Active.Path = Some first)
    Assert.False(File.Exists one)
    Assert.Equal("let one = 1\n", File.ReadAllText first)
    Assert.Equal("first.fsx", (Project.read dir).Value.Script)

    // Delete, cancelled: nothing goes.
    let asked = ref []
    window.ConfirmDelete <- fun files -> asked.Value <- files; Task.FromResult false
    window.Post(Shell.DeleteFile first)
    pumpUntil 5.0 "the question" (fun () -> not asked.Value.IsEmpty)
    Assert.Equal<string list>([ first ], asked.Value)
    Assert.True(File.Exists first)

    // Delete: exactly the file named goes, and its tab with it.
    window.ConfirmDelete <- fun _ -> Task.FromResult true
    window.Post(Shell.DeleteFile first)
    pumpUntil 5.0 "the tab closed" (fun () -> window.Starting)
    Assert.False(File.Exists first)
    Assert.Equal<string list>([ "two copy.fsx"; "two.fsx"; Project.FileName ], Directory.GetFiles dir |> Array.map Path.GetFileName |> Array.sort |> List.ofArray |> List.sortBy (fun f -> f.EndsWith ".json", f))
    closeAll window

/// Every file under a directory, by its path there, with its bytes.
let private filesUnder (dir: string) =
    Directory.GetFiles(dir, "*", SearchOption.AllDirectories)
    |> Array.map (fun f -> Path.GetRelativePath(dir, f), File.ReadAllBytes f)
    |> Array.sortBy fst
    |> List.ofArray

/// A table's uses in a script are its prelude binding and its rows' type, in code only.
[<Fact>]
let ``a table's uses are renamed in code, not in strings, comments or other records' fields`` () =
    let script = "let n = runs.Length\nlet r: Run = Prelude.runs.[0]\n// runs\nlet s = \"runs\"\nlet a = x.runs + reruns\n"
    let renamed, uses = Tables.renameUses script "runs" "trials"
    Assert.Equal(3, uses)
    Assert.Equal("let n = trials.Length\nlet r: Trial = Prelude.trials.[0]\n// runs\nlet s = \"runs\"\nlet a = x.runs + reruns\n", renamed)
    Assert.Equal(("let t = ``two words``\n", 1), Tables.renameUses "let t = runs\n" "runs" "two words")

/// Gate 15 (c), tables: a table renamed has its file moved on the next save, the prelude written
/// again and the script's uses renamed, as one entry; one undo takes it all back, and the files
/// saved then are byte for byte those before. A duplicate is a table of its own.
[<AvaloniaFact>]
let ``a table's rename follows into the prelude and the script, and one undo takes it back`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-tablename").FullName
    Project.makeWorkspace dir
    Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", "runs.csv")) (trial "runs" "auc")
    let script = "let n = runs.Length\n// runs, in a comment\nlet s = \"runs\"\n"
    File.WriteAllText(Path.Combine(dir, "figure.fsx"), script)
    let window = new Shell.MainWindow("", Some dir)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let editor = editorOf window
    pumpUntil 10.0 "the script" (fun () -> editor.Text = script)
    window.Post Shell.Save
    pumpUntil 10.0 "the first save" (fun () -> File.Exists(Path.Combine(dir, Project.WorkspaceFile)))
    let before = filesUnder dir

    let asked = ref ""
    window.AskName <- fun _ current -> Assert.Equal("runs", current); Task.FromResult(Some "trials")
    window.Confirm <- fun question _ _ -> asked.Value <- question; Task.FromResult true
    window.Post(Shell.RenameTable "runs")
    pumpUntil 10.0 "the uses renamed" (fun () -> editor.Text.Contains "trials.Length")
    Assert.Contains("1 place", asked.Value)
    Assert.Contains("// runs, in a comment", editor.Text)
    Assert.Contains("\"runs\"", editor.Text)
    let prelude () = File.ReadAllText(Path.Combine(dir, "prelude.fsx"))
    Assert.Contains("\"tables/trials.csv\"", prelude ())
    Assert.Contains("let mutable trials: Trial[]", prelude ())
    ran 30.0 "a clean run on the renamed table" window

    press window Key.S RawInputModifiers.Control
    pumpUntil 10.0 "the save" (fun () -> window.Active.Unsaved.IsEmpty)
    Assert.True(File.Exists(Path.Combine(dir, "tables", "trials.csv")))
    Assert.False(File.Exists(Path.Combine(dir, "tables", "runs.csv")))

    // One undo: the table's name and the script's use, both.
    window.Post Shell.Undo
    pumpUntil 10.0 "the undo" (fun () -> editor.Text = script)
    Assert.Contains("\"tables/runs.csv\"", prelude ())
    press window Key.S RawInputModifiers.Control
    pumpUntil 10.0 "the save after the undo" (fun () -> window.Active.Unsaved.IsEmpty)
    let after = filesUnder dir
    Assert.Equal<string list>(List.map fst before, List.map fst after)

    for (name, bytes), (_, again) in List.zip before after do
        Assert.True((bytes = again), $"{name} is not as it was")

    // A duplicate: a second table, shown in its own tab, its own file on saving.
    window.Post(Shell.DuplicateTable "runs")
    pumpUntil 10.0 "the duplicate" (fun () -> not window.Active.Unsaved.IsEmpty)
    press window Key.S RawInputModifiers.Control
    pumpUntil 10.0 "the duplicate saved" (fun () -> File.Exists(Path.Combine(dir, "tables", "runs_copy.csv")))
    Assert.Equal<byte[]>(File.ReadAllBytes(Path.Combine(dir, "tables", "runs.csv")), File.ReadAllBytes(Path.Combine(dir, "tables", "runs_copy.csv")))
    closeAll window

/// Gate 15 (c), undo: a script's rename and duplicate are on the history, and taken back to the
/// files before, byte for byte, the tab and the settings following. A copy changed since is not
/// deleted by an undo.
[<AvaloniaFact>]
let ``a script's rename and duplicate are undone to the files before`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-fileundo").FullName
    let one = Path.Combine(dir, "one.fsx")
    let copy = Path.Combine(dir, "two copy.fsx")
    File.WriteAllText(one, "let one = 1\n")
    File.WriteAllText(Path.Combine(dir, "two.fsx"), "let two = 2\n")
    Project.write dir (Project.defaults "one.fsx")
    let window = new Shell.MainWindow("", Some dir)
    window.Show()
    pumpUntil 10.0 "the project" (fun () -> (editorOf window).Text = "let one = 1\n")
    let before = filesUnder dir

    window.AskName <- fun _ _ -> Task.FromResult(Some "first")
    window.Post(Shell.RenameFile one)
    let first = Path.Combine(dir, "first.fsx")
    pumpUntil 5.0 "the rename" (fun () -> window.Active.Path = Some first)
    window.Post(Shell.DuplicateFile(Path.Combine(dir, "two.fsx")))
    pumpUntil 5.0 "the copy" (fun () -> File.Exists copy)

    window.Post Shell.Undo
    pumpUntil 5.0 "the copy taken back" (fun () -> not (File.Exists copy))
    window.Post Shell.Undo
    pumpUntil 5.0 "the rename taken back" (fun () -> window.Active.Path = Some one)
    let after = filesUnder dir
    Assert.Equal<string list>(List.map fst before, List.map fst after)

    for (name, bytes), (_, again) in List.zip before after do
        Assert.True((bytes = again), $"{name} is not as it was")

    // Done again, then the copy changed on disk: its undo is refused, and nothing goes.
    window.Post Shell.Redo
    pumpUntil 5.0 "the rename redone" (fun () -> window.Active.Path = Some first)
    window.Post Shell.Redo
    pumpUntil 5.0 "the copy redone" (fun () -> File.Exists copy)
    Assert.Equal("first.fsx", (Project.read dir).Value.Script)
    File.AppendAllText(copy, "// changed\n")
    window.Post Shell.Undo
    pumpUntil 5.0 "the refusal" (fun () -> window.Active.GetVisualDescendants().OfType<TextBlock>() |> Seq.exists (fun b -> not (isNull b.Text) && b.Text.Contains "not undone"))
    Assert.True(File.Exists copy)
    Assert.True(File.Exists first)
    closeAll window

/// A workspace's only script, deleted, takes the workspace with it, and the question names each
/// of its files.
[<AvaloniaFact>]
let ``deleting a workspace's only script names its tables, settings and prelude`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-only").FullName
    Project.makeWorkspace dir
    Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", "runs.csv")) (trial "runs" "auc")
    let script = Path.Combine(dir, "figure.fsx")
    File.WriteAllText(script, "let x = 1\n")
    Project.write dir (Project.defaults "figure.fsx")
    let window = new Shell.MainWindow("", Some dir)
    window.Show()
    pumpUntil 10.0 "the workspace" (fun () -> (editorOf window).Text = "let x = 1\n")
    let asked = ref []
    window.ConfirmDelete <- fun files -> asked.Value <- files; Task.FromResult false
    window.Post(Shell.DeleteFile script)
    pumpUntil 5.0 "the question" (fun () -> not asked.Value.IsEmpty)

    Assert.Equal<string list>(
        [ script
          Path.Combine(dir, "tables", "runs.csv")
          Path.Combine(dir, Project.WorkspaceFile)
          Path.Combine(dir, "prelude.fsx") ],
        asked.Value
    )

    Assert.True(File.Exists(Path.Combine(dir, "tables", "runs.csv")))
    closeAll window

/// Gate 16 (b), kept: a table's column layout is written to its workspace and back at the next
/// start; and the full view gives the figure the whole window until Escape.
[<AvaloniaFact>]
let ``a table's columns as laid out come back at the next start, and the full view leaves on Escape`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-layout").FullName
    Project.makeWorkspace dir
    Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", "runs.csv")) (trial "runs" "auc")
    File.WriteAllText(Path.Combine(dir, "figure.fsx"), "let n = runs.Length\n")
    let laid: GridLayout = { Widths = Map.ofList [ "auc", 150.0 ]; Hidden = Set.empty; Collapsed = set [ "auc" ] }

    let window = new Shell.MainWindow("", Some dir)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    pumpUntil 10.0 "the script" (fun () -> (editorOf window).Text.Contains "runs.Length")
    window.Post(Shell.SelectTab 1)
    window.Post(Shell.LaidOut("runs", laid))
    pumpUntil 5.0 "the layout written" (fun () -> File.ReadAllText(Path.Combine(dir, Project.WorkspaceFile)).Contains "Collapsed")

    // The full view, from the script: the editor area gets no width, the figure all of it, and
    // Escape gives it back.
    window.Post(Shell.SelectTab 0)
    let editor = editorOf window
    window.Post Shell.ToggleFullView
    pumpUntil 5.0 "the full view" (fun () -> window.CaptureRenderedFrame().Dispose(); editor.Bounds.Width = 0.0)
    // The editor itself stays: hidden, not made anew.
    Assert.Same(editor, editorOf window)
    // Escape cancels a run first; with none running it leaves the full view.
    ran 30.0 "the first run's end" window
    press window Key.Escape RawInputModifiers.None
    pumpUntil 5.0 "the full view left" (fun () -> window.CaptureRenderedFrame().Dispose(); editor.Bounds.Width > 0.0)
    closeAll window

    let again = new Shell.MainWindow("", Some dir)
    again.Show()
    pumpUntil 60.0 "the workers' start again" (fun () -> again.Started.IsCompleted)
    again.Post(Shell.SelectTab 1)
    pumpUntil 10.0 "the grid with its layout" (fun () ->
        again.Active.GetVisualDescendants().OfType<TableGrid>() |> Seq.exists (fun g -> g.Layout = laid))
    closeAll again

/// A table renamed keeps its column layout under the new name, in the grid and the workspace,
/// and an undo takes it back to the old name with the table.
[<AvaloniaFact>]
let ``a table's rename carries its column layout, and an undo brings it back`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-layout-rename").FullName
    Project.makeWorkspace dir
    Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", "runs.csv")) (trial "runs" "auc")
    File.WriteAllText(Path.Combine(dir, "figure.fsx"), "let n = 1\n")
    let laid: GridLayout = { Widths = Map.ofList [ "auc", 150.0 ]; Hidden = Set.empty; Collapsed = set [ "auc" ] }
    let workspace () = File.ReadAllText(Path.Combine(dir, Project.WorkspaceFile))

    let window = new Shell.MainWindow("", Some dir)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    pumpUntil 10.0 "the script" (fun () -> (editorOf window).Text.Contains "let n")
    window.Post(Shell.SelectTab 1)
    window.Post(Shell.LaidOut("runs", laid))
    pumpUntil 5.0 "the layout written" (fun () -> workspace().Contains "Collapsed")

    let grid () = window.Active.GetVisualDescendants().OfType<TableGrid>() |> Seq.tryHead
    window.Post(Shell.RenameTableNow("runs", "trials", false))
    pumpUntil 5.0 "the layout under the new name" (fun () -> workspace().Contains "\"trials\"" && not (workspace().Contains "\"runs\""))
    pumpUntil 5.0 "the grid with its layout" (fun () -> grid () |> Option.exists (fun g -> g.Layout = laid))

    window.Post Shell.Undo
    pumpUntil 5.0 "the layout back under the old name" (fun () -> workspace().Contains "\"runs\"" && not (workspace().Contains "\"trials\""))
    pumpUntil 5.0 "the grid with its layout again" (fun () -> grid () |> Option.exists (fun g -> g.Layout = laid))
    closeAll window

/// The window's place and size, and which panes are open, are kept in the settings and back at
/// the next start; a pane closed in one tab is closed in the next one opened.
[<AvaloniaFact>]
let ``the window's place, size and open panes come back at the next start`` () =
    let before = App.SettingsDirectory
    let settings = (Directory.CreateTempSubdirectory "tambour-place").FullName
    App.SettingsDirectory <- settings

    try
        let window = Shell.MainWindow.Start None
        window.Show()
        window.Width <- 900.0
        window.Height <- 600.0
        window.Position <- Avalonia.PixelPoint(120, 90)
        Dispatcher.UIThread.RunJobs()

        // The panel under the script closed in a tab: closed in the next tab too.
        press window Key.N RawInputModifiers.Control
        pumpUntil 5.0 "a tab" (fun () -> window.Workspaces.Length = 1)
        window.Post Shell.ToggleBottom
        Dispatcher.UIThread.RunJobs()
        Assert.False((Preferences.read settings).BottomOpen)
        press window Key.N RawInputModifiers.Control
        pumpUntil 5.0 "a second tab" (fun () -> window.Workspaces.Length = 2)
        let bottom () = window.Active.GetVisualDescendants().OfType<TabControl>() |> Seq.tryFind (fun t -> t.Items.OfType<TabItem>().Any(fun i -> string i.Header = "Output"))
        pumpUntil 5.0 "the second tab's panes" (fun () -> (bottom ()).IsSome)
        Assert.False((bottom ()).Value.IsVisible, "the panel closed in one tab is open in the next")
        closeAll window

        Assert.Equal(Some({ X = 120; Y = 90; Width = 900.0; Height = 600.0; Maximized = false }: Preferences.Placement), (Preferences.read settings).Window)

        let again = Shell.MainWindow.Start None
        again.Show()
        Dispatcher.UIThread.RunJobs()
        Assert.Equal((900.0, 600.0), (again.Width, again.Height))
        Assert.Equal(Avalonia.PixelPoint(120, 90), again.Position)
        again.Close()
    finally
        App.SettingsDirectory <- before

/// The dividers between the panes are rules of one pixel, and still taken by a drag a little to
/// either side of the rule.
[<AvaloniaFact>]
let ``a divider is a one-pixel rule that a drag beside it still moves`` () =
    let window = new Shell.MainWindow("let x = 1\n")
    window.Show()
    window.Width <- 1200.0
    window.Height <- 800.0
    editorOf window |> ignore
    Dispatcher.UIThread.RunJobs()

    let splitter =
        window.Active.GetVisualDescendants().OfType<GridSplitter>()
        |> Seq.find (fun s -> Grid.GetColumn s = 1 && s.IsVisible)

    let grid = splitter.Parent :?> Grid
    Assert.Equal(1.0, grid.ColumnDefinitions.[1].ActualWidth)
    let before = grid.ColumnDefinitions.[0].ActualWidth

    // Three pixels left of the rule: inside the grab, outside the line.
    let at = (Avalonia.VisualExtensions.TranslatePoint(splitter, Avalonia.Point(1.0, splitter.Bounds.Height / 2.0), window)).Value
    Assert.True(splitter.Bounds.Width > 4.0, $"the grab is {splitter.Bounds.Width} px wide")
    window.MouseMove at
    window.MouseDown(at, MouseButton.Left, RawInputModifiers.None)
    window.MouseMove(at + Avalonia.Point(100.0, 0.0), RawInputModifiers.LeftMouseButton)
    window.MouseUp(at + Avalonia.Point(100.0, 0.0), MouseButton.Left, RawInputModifiers.None)
    Dispatcher.UIThread.RunJobs()
    Assert.InRange(grid.ColumnDefinitions.[0].ActualWidth - before, 90.0, 110.0)
    Assert.Equal(1.0, grid.ColumnDefinitions.[1].ActualWidth)

    window.Ask <- fun _ -> Task.FromResult Discard
    window.Close()

/// The start view has the menus that need no tab: File with the recent list, Edit with the
/// preferences, and Help; its items and keys do what the tabs' do.
[<AvaloniaFact>]
let ``the start view has a menu bar of what needs no tab`` () =
    let window = Shell.MainWindow.Start None
    window.Show()
    Dispatcher.UIThread.RunJobs()
    Assert.True(window.Starting)

    let menu = window.GetVisualDescendants().OfType<Menu>() |> Seq.exactlyOne
    let rec leaves (items: obj seq) = [ for i in items do match i with :? MenuItem as m -> yield m; yield! leaves (m.Items |> Seq.cast) | _ -> () ]
    let headers = menu.Items |> Seq.cast<MenuItem> |> Seq.map (fun m -> string m.Header) |> List.ofSeq
    Assert.Equal<string list>([ "_File"; "_Edit"; "_Help" ], headers)
    let named = leaves (menu.Items |> Seq.cast) |> List.map (fun m -> string m.Header)
    for h in [ "_New script"; "_Open…"; "Open _folder…"; "Open _recent"; "_Quit"; "_Preferences…"; "_About Tambour" ] do
        Assert.Contains(h, named)
    let preferences = leaves (menu.Items |> Seq.cast) |> List.find (fun m -> string m.Header = "_Preferences…")
    Assert.Equal("Ctrl+OemComma", string preferences.InputGesture)

    // Ctrl+, opens the preferences over the start view.
    press window Key.OemComma RawInputModifiers.Control
    pumpUntil 5.0 "the preferences" (fun () -> window.OwnedWindows.Count = 1)
    window.OwnedWindows.[0].Close()
    Dispatcher.UIThread.RunJobs()

    // New script from the menu: a tab, and the start view gone.
    let fresh = leaves (menu.Items |> Seq.cast) |> List.find (fun m -> string m.Header = "_New script")
    fresh.RaiseEvent(Avalonia.Interactivity.RoutedEventArgs MenuItem.ClickEvent)
    pumpUntil 5.0 "a tab" (fun () -> window.Workspaces.Length = 1)
    Assert.False(window.Starting)
    closeAll window

/// A window kept larger than its screen now allows (its scaling grown since) comes back fitted
/// into the screen's working area.
[<AvaloniaFact>]
let ``a kept window larger than its screen comes back fitted to it`` () =
    let before = App.SettingsDirectory
    let settings = (Directory.CreateTempSubdirectory "tambour-fit").FullName
    App.SettingsDirectory <- settings

    try
        Preferences.write settings { Preferences.defaults with Window = Some { X = 0; Y = 0; Width = 20000.0; Height = 15000.0; Maximized = false } }
        let window = Shell.MainWindow.Start None
        window.Show()
        Dispatcher.UIThread.RunJobs()
        let screen = window.Screens.ScreenFromWindow window
        Assert.NotNull screen
        let area = screen.WorkingArea
        Assert.InRange(window.Width * screen.Scaling, 1.0, float area.Width)
        Assert.InRange(window.Height * screen.Scaling, 1.0, float area.Height)
        window.Close()
    finally
        App.SettingsDirectory <- before

/// The entries of a `.tambour`, read from the file.
let private entries (file: string) =
    use zip = System.IO.Compression.ZipFile.OpenRead file
    [ for e in zip.Entries -> e.FullName ] |> List.sort

/// Gate 17 (a), in the window: a new workspace saves as one `.tambour`, its tab named as it, and
/// opens again from it with its script and table; closing it removes its cache.
[<AvaloniaFact>]
let ``a new workspace saves as one file and opens again from it`` () =
    let parent = (Directory.CreateTempSubdirectory "tambour-bundle").FullName
    let file = Path.Combine(parent, "paper.tambour")
    let window = new Shell.MainWindow("")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    window.Post Shell.NewTable
    pumpUntil 10.0 "the table" (fun () -> not window.Active.Unsaved.IsEmpty)
    typeInto window "let x = 1\n"
    window.Post(Shell.SaveAs file)
    pumpUntil 10.0 "the save" (fun () -> window.Active.Unsaved.IsEmpty && File.Exists file)

    Assert.Equal(Some file, window.Active.Bundle)
    Assert.Equal<string list>([ file ], window.Paths)
    Assert.Equal("paper", window.Active.TabName)
    Assert.Contains("paper.fsx in paper.tambour", window.Title)
    // The files pane is headed by the file, not by the cache it is unpacked into.
    let shown = window.GetVisualDescendants().OfType<TextBlock>() |> Seq.map (fun t -> t.Text) |> List.ofSeq
    Assert.Contains("paper.tambour", shown)
    Assert.DoesNotContain(shown, fun t -> not (isNull t) && t.StartsWith "paper-")
    Assert.Equal<string list>([ "mimetype"; "paper.fsx"; Tambour.Data.Prelude.FileName; "tables/table.csv"; Project.WorkspaceFile ] |> List.sort, entries file)
    let cache = Bundle.cacheOf file
    Assert.True(Directory.Exists cache)
    closeAll window
    Assert.False(Directory.Exists cache)

    let again = new Shell.MainWindow("", Some file)
    again.Show()
    pumpUntil 10.0 "the bundle" (fun () -> again.Active.Bundle = Some file && (editorOf again).Text = "let x = 1\n")
    Assert.Equal<string list>([ "table" ], again.Active.Tables |> List.map (fun t -> t.Name))
    Assert.Equal(Some cache, again.Active.Project)

    // Opened again, it is found in its tab.
    again.Post(Shell.OpenTab file)
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(1, again.Workspaces.Length)
    closeAll again

/// Save as of a workspace of several scripts takes all of them (#21): the one in front under the new
/// name, the others under their own, open or not, each with its unsaved work, and the tables. The
/// file saved from is left as it was saved. A new name another script has already leaves the one in
/// front its own.
[<AvaloniaFact>]
let ``save as takes every script of the workspace with it`` () =
    let source = (Directory.CreateTempSubdirectory "tambour-saveas-all").FullName
    Project.makeWorkspace source
    Tambour.Data.Csv.writeFile (Path.Combine(source, "tables", "runs.csv")) (trial "runs" "auc")
    File.WriteAllText(Path.Combine(source, "calibration.fsx"), "let gain = 2.0\n")
    File.WriteAllText(Path.Combine(source, "analysis.fsx"), "let n = 1\n")
    File.WriteAllText(Path.Combine(source, "notes.fsx"), "let note = 0\n")
    Project.write source { Project.defaults "calibration.fsx" with Open = [| "calibration.fsx"; "analysis.fsx" |] }
    let parent = (Directory.CreateTempSubdirectory "tambour-saveas-all-out").FullName
    let old = Path.Combine(parent, "old.tambour")
    Bundle.pack source old
    let before = entries old

    let window = new Shell.MainWindow("", Some old)
    window.Show()
    let w = window.Active
    let at name = Path.Combine(Bundle.cacheOf old, name)
    pumpUntil 10.0 "the bundle" (fun () -> (editorOf window).Text = "let gain = 2.0\n")
    window.Post(Shell.Activate(at "analysis.fsx"))
    pumpUntil 10.0 "analysis in front" (fun () -> w.Model.Path = Some(at "analysis.fsx"))
    window.Post(Shell.Edited({ Offset = 0; Removed = ""; Inserted = "// tuned\n" }, "// tuned\nlet n = 1\n"))
    window.Post(Shell.Activate(at "calibration.fsx"))
    pumpUntil 10.0 "calibration in front" (fun () -> w.Model.Path = Some(at "calibration.fsx"))
    window.Post(Shell.Edited({ Offset = 0; Removed = ""; Inserted = "// set\n" }, "// set\nlet gain = 2.0\n"))
    Dispatcher.UIThread.RunJobs()

    let file = Path.Combine(parent, "new.tambour")
    window.Post(Shell.SaveAs file)
    pumpUntil 10.0 "the save" (fun () -> w.Unsaved.IsEmpty && File.Exists file)
    let at name = Path.Combine(Bundle.cacheOf file, name)
    Assert.Equal<string list>(
        [ "analysis.fsx"; "mimetype"; "new.fsx"; "notes.fsx"; Tambour.Data.Prelude.FileName; "tables/runs.csv"; Project.WorkspaceFile ] |> List.sort,
        entries file |> List.filter (fun e -> e <> Bundle.Thumbnail)
    )
    Assert.Equal<string list>([ at "new.fsx"; at "analysis.fsx" ], w.Scripts)
    Assert.Equal("// set\nlet gain = 2.0\n", File.ReadAllText(at "new.fsx"))
    Assert.Equal("// tuned\nlet n = 1\n", File.ReadAllText(at "analysis.fsx"))
    Assert.Equal("let note = 0\n", File.ReadAllText(at "notes.fsx"))
    // Packed here without the prelude the app writes at its open, which a save of it then holds.
    Assert.Equal<string list>(before, entries old |> List.filter ((<>) Tambour.Data.Prelude.FileName))

    // Saved as the name of another of its scripts: the one in front keeps its own.
    let clash = Path.Combine(parent, "analysis.tambour")
    window.Post(Shell.SaveAs clash)
    pumpUntil 10.0 "the second save" (fun () -> w.Unsaved.IsEmpty && File.Exists clash)
    Assert.Contains("new.fsx", entries clash)
    Assert.Contains("analysis.fsx", entries clash)
    closeAll window

    let again = new Shell.MainWindow("", Some file)
    again.Show()
    let w = again.Active
    let at name = Path.Combine(Bundle.cacheOf file, name)
    pumpUntil 10.0 "the new bundle" (fun () -> w.Model.Path = Some(at "new.fsx"))
    Assert.Equal<string list>([ at "new.fsx"; at "analysis.fsx" ], w.Scripts)
    Assert.Equal<string list>([ "runs" ], w.Tables |> List.map (fun t -> t.Name))
    closeAll again

/// Gate 17 (b), in the window: a file action in a bundle is written back at once, without a Save.
[<AvaloniaFact>]
let ``a file action in a bundle is written back to it`` () =
    let source = (Directory.CreateTempSubdirectory "tambour-bundle-files").FullName
    Project.makeWorkspace source
    File.WriteAllText(Path.Combine(source, "two.fsx"), "let two = 2\n")
    Project.write source (Project.defaults "two.fsx")
    let file = Path.Combine((Directory.CreateTempSubdirectory "tambour-bundle-files-out").FullName, "files.tambour")
    Bundle.pack source file
    let window = new Shell.MainWindow("", Some file)
    window.Show()
    pumpUntil 10.0 "the bundle" (fun () -> (editorOf window).Text = "let two = 2\n")

    let dir = Bundle.cacheOf file
    window.Post(Shell.DuplicateFile(Path.Combine(dir, "two.fsx")))
    pumpUntil 10.0 "the copy in the bundle" (fun () -> entries file |> List.contains "two copy.fsx")
    closeAll window

/// Gate 17 (c): Export as folder writes the saved workspace as a folder that opens with its script
/// and tables.
[<AvaloniaFact>]
let ``a bundle exported as a folder opens as a folder workspace`` () =
    let source = (Directory.CreateTempSubdirectory "tambour-bundle-export").FullName
    Project.makeWorkspace source
    Tambour.Data.Csv.writeFile (Path.Combine(source, "tables", "runs.csv")) (trial "runs" "auc")
    File.WriteAllText(Path.Combine(source, "figure.fsx"), "let x = 1\n")
    let file = Path.Combine((Directory.CreateTempSubdirectory "tambour-bundle-export-out").FullName, "exported.tambour")
    Bundle.pack source file
    let parent = (Directory.CreateTempSubdirectory "tambour-bundle-export-to").FullName
    let window = new Shell.MainWindow("", Some file)
    window.Show()
    pumpUntil 10.0 "the bundle" (fun () -> (editorOf window).Text = "let x = 1\n")
    window.Post(Shell.ExportFolder parent)
    let folder = Path.Combine(parent, "exported")
    pumpUntil 10.0 "the folder" (fun () -> File.Exists(Path.Combine(folder, "figure.fsx")))
    closeAll window

    let opened = new Shell.MainWindow("", Some folder)
    opened.Show()
    pumpUntil 10.0 "the folder workspace" (fun () -> (editorOf opened).Text = "let x = 1\n")
    Assert.Equal<string list>([ "runs" ], opened.Active.Tables |> List.map (fun t -> t.Name))
    Assert.Equal(None, opened.Active.Bundle)
    closeAll opened

/// Gate 17 (b), in the window: Save keeps the figure shown as the bundle's thumbnail, and a second
/// Save with nothing changed leaves the file as it is.
[<AvaloniaFact>]
let ``a bundle keeps its figure as a thumbnail, and an unchanged save leaves it be`` () =
    let file = Path.Combine((Directory.CreateTempSubdirectory "tambour-bundle-thumb").FullName, "thumb.tambour")
    let window = new Shell.MainWindow()
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    window.Post Shell.Run
    let pane = window.Active.GetVisualDescendants().OfType<FigurePane>().Single()
    pumpUntil 30.0 "the figure" (fun () -> not (isNull pane.Picture))
    window.Post(Shell.SaveAs file)
    pumpUntil 10.0 "the save" (fun () -> window.Active.Unsaved.IsEmpty && File.Exists file)

    match Bundle.thumbnail file with
    | None -> failwith "no thumbnail"
    | Some png ->
        use image = SkiaSharp.SKBitmap.Decode png
        Assert.True(image.Width > 0 && image.Width <= 512)

    let written = File.GetLastWriteTimeUtc file
    window.Post Shell.Save
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(written, File.GetLastWriteTimeUtc file)
    closeAll window
    Assert.Equal(written, File.GetLastWriteTimeUtc file)

/// Gate 20 (a) and (d): a `.tambour` of 0.3.0, one script and no open tabs named, opens with its
/// one script; given three scripts and two tables, saved and opened again it has the same open
/// scripts in their order, the same one in front, the same texts, its tables, and a table's tab
/// closed stays closed.
[<AvaloniaFact>]
let ``a bundle of several scripts and tables comes back with its tabs, and one from before opens`` () =
    let source = (Directory.CreateTempSubdirectory "tambour-bundle-scripts").FullName
    Project.makeWorkspace source
    Tambour.Data.Csv.writeFile (Path.Combine(source, "tables", "runs.csv")) (trial "runs" "auc")
    Tambour.Data.Csv.writeFile (Path.Combine(source, "tables", "dark.csv")) (trial "dark" "level")
    File.WriteAllText(Path.Combine(source, "calibration.fsx"), "let gain = 2.0\n")
    File.WriteAllText(Path.Combine(source, "analysis.fsx"), "let n = runs.Length\n")
    // workspace.json as 0.3.0 wrote it: no open tabs, no closed tables.
    let old =
        """{ "Script": "calibration.fsx", "Marey": "1.1.0", "Skia": { "Dpi": 96, "FontFiles": [] }, "Split": 0.5, "Bottom": 0, "Columns": [], "Uncertainty": [] }"""

    File.WriteAllText(Path.Combine(source, Project.WorkspaceFile), old)
    let file = Path.Combine((Directory.CreateTempSubdirectory "tambour-bundle-scripts-out").FullName, "experiment.tambour")
    Bundle.pack source file

    let window = new Shell.MainWindow("", Some file)
    window.Show()
    pumpUntil 10.0 "the bundle" (fun () -> (editorOf window).Text = "let gain = 2.0\n")
    let w = window.Active
    let dir = Bundle.cacheOf file
    let at name = Path.Combine(dir, name)
    Assert.Equal<string list>([ at "calibration.fsx" ], w.Scripts)
    Assert.Equal<string list>([ "dark"; "runs" ], w.Tables |> List.map (fun t -> t.Name) |> List.sort)

    window.Post(Shell.OpenTab(at "analysis.fsx"))
    pumpUntil 10.0 "analysis in front" (fun () -> w.Model.Path = Some(at "analysis.fsx"))
    window.Post(Shell.NewScriptNamed "figures")
    pumpUntil 10.0 "figures in front" (fun () -> w.Model.Path = Some(at "figures.fsx"))
    window.Post(Shell.Edited({ Offset = 0; Removed = ""; Inserted = "let title = \"dark\"\n" }, "let title = \"dark\"\n"))
    window.Post(Shell.MoveScript(at "figures.fsx", -1))
    window.Post(Shell.Activate(at "analysis.fsx"))
    let dark = w.Model.Tables |> List.findIndex (fun t -> t.Table.Name = "dark")
    window.Post(Shell.SelectTab(dark + 1))
    window.Post(Shell.CloseTable "dark")
    Dispatcher.UIThread.RunJobs()
    window.Post Shell.Save
    pumpUntil 10.0 "saved" (fun () -> w.Unsaved.IsEmpty)
    closeAll window

    let again = new Shell.MainWindow("", Some file)
    again.Show()
    let w = again.Active
    let dir = Bundle.cacheOf file
    let at name = Path.Combine(dir, name)
    pumpUntil 10.0 "analysis in front again" (fun () -> w.Model.Path = Some(at "analysis.fsx"))
    Assert.Equal<string list>([ at "calibration.fsx"; at "figures.fsx"; at "analysis.fsx" ], w.Scripts)
    Assert.Equal<Set<string>>(set [ "dark" ], w.Model.ClosedTables)
    again.Post(Shell.Activate(at "figures.fsx"))
    Dispatcher.UIThread.RunJobs()
    Assert.Equal("let title = \"dark\"\n", w.Model.Script)

    match Environment.GetEnvironmentVariable "TAMBOUR_CHECK_OUT" with
    | null
    | "" -> ()
    | out ->
        if not w.Model.FilesOpen then again.Post Shell.ToggleFiles
        again.Post(Shell.SelectTab((w.Model.Tables |> List.findIndex (fun t -> t.Table.Name = "runs")) + 1))
        Dispatcher.UIThread.RunJobs()
        again.Width <- 1280.0
        again.Height <- 800.0
        again.CaptureRenderedFrame().Dispose()
        use frame = again.CaptureRenderedFrame()
        frame.Save(Path.Combine(out, "workspace.png"), Avalonia.Media.Imaging.PngBitmapEncoderOptions.Default)

    closeAll again

/// The grid is one control that shows whichever table is in front, so what it reports has to
/// name that table: a column's header opened on the second table opens its editor, not the
/// first table's, and so does a table made new in the same tab.
[<AvaloniaFact>]
let ``a header opened on a table shown after another opens that table's column`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-header").FullName
    Project.makeWorkspace dir
    Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", "runs.csv")) (trial "runs" "auc")
    Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", "trials.csv")) (trial "trials" "p")
    File.WriteAllText(Path.Combine(dir, "figure.fsx"), "let n = runs.Length\n")

    let window = new Shell.MainWindow("", Some dir)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    pumpUntil 10.0 "the script" (fun () -> (editorOf window).Text.Contains "runs.Length")

    let gridShowing (name: string) =
        pumpUntil 10.0 $"the grid of {name}" (fun () ->
            window.Active.GetVisualDescendants().OfType<TableGrid>()
            |> Seq.exists (fun g -> g.IsVisible && g.Table |> Option.exists (fun t -> t.Name = name)))

        window.Active.GetVisualDescendants().OfType<TableGrid>()
        |> Seq.find (fun g -> g.IsVisible && g.Table |> Option.exists (fun t -> t.Name = name))

    let opensHeaderOf (name: string) =
        let grid = gridShowing name
        grid.Run GridCommand.RenameColumn
        pumpUntil 5.0 $"the header of {name}" (fun () -> window.Active.Model.Header.IsSome)
        Assert.Equal(Some(name, 0), window.Active.Model.Header)
        window.Post Shell.CloseHeader
        pumpUntil 5.0 "the header closed" (fun () -> window.Active.Model.Header.IsNone)

    let tabOf (name: string) = 1 + (window.Active.Model.Tables |> List.findIndex (fun s -> s.Table.Name = name))

    window.Post(Shell.SelectTab(tabOf "runs"))
    opensHeaderOf "runs"
    window.Post(Shell.SelectTab(tabOf "trials"))
    opensHeaderOf "trials"

    // A table made new is shown in the same grid.
    window.Post Shell.NewTable
    pumpUntil 10.0 "the new table" (fun () -> window.Active.Model.Tables.Length = 3)
    let fresh = (window.Active.Model.Tables |> List.last).Table.Name
    window.Post(Shell.SelectTab(tabOf fresh))
    opensHeaderOf fresh
    closeAll window

/// A column just made from the header dialog opens its editor on a double-click of its header,
/// as the pointer gives it.
[<AvaloniaFact>]
let ``a column just made opens its editor on a double-click of its header`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-header-new").FullName
    Project.makeWorkspace dir
    Tambour.Data.Csv.writeFile (Path.Combine(dir, "tables", "runs.csv")) (trial "runs" "auc")
    File.WriteAllText(Path.Combine(dir, "figure.fsx"), "let n = runs.Length\n")

    let window = new Shell.MainWindow("", Some dir)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    pumpUntil 10.0 "the script" (fun () -> (editorOf window).Text.Contains "runs.Length")
    window.Post(Shell.SelectTab 1)

    let grid () =
        window.Active.GetVisualDescendants().OfType<TableGrid>() |> Seq.tryFind (fun g -> g.IsVisible && g.Table.IsSome)

    pumpUntil 10.0 "the grid" (fun () -> (grid ()).IsSome)

    // A column at the end, as the toolbar's Column button makes one.
    window.Post(Shell.EditHeader("runs", -2))
    window.Post(Shell.Typed("header name", "loss"))
    window.Post Shell.ApplyHeader
    pumpUntil 5.0 "the column" (fun () -> (grid ()).Value.Table.Value.Columns.Length = 2 && window.Active.Model.Header.IsNone)

    let g = (grid ()).Value
    window.CaptureRenderedFrame().Dispose()
    let x = Seq.initInfinite (fun i -> float i) |> Seq.takeWhile (fun x -> x < g.Bounds.Width) |> Seq.find (fun x -> g.ColumnAt(Avalonia.Point(x, 4.0)) = Some 1)
    let at: Avalonia.Point = (Avalonia.VisualExtensions.TranslatePoint(g, Avalonia.Point(x + 10.0, 4.0), window)).Value

    for _ in 1..2 do
        window.MouseDown(at, MouseButton.Left, RawInputModifiers.None)
        window.MouseUp(at, MouseButton.Left, RawInputModifiers.None)

    Dispatcher.UIThread.RunJobs()
    pumpUntil 5.0 "the column's editor" (fun () -> window.Active.Model.Header.IsSome)
    Assert.Equal(Some("runs", 1), window.Active.Model.Header)
    closeAll window
