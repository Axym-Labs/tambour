/// Opening, saving, a change made on disk, and export, in the window with real workers behind it.
[<Xunit.Collection("workers")>]
module Tambour.Tests.FilesTests

open System
open System.Diagnostics
open System.IO
open System.Linq
open System.Threading
open Avalonia.Controls
open Avalonia.Headless
open Avalonia.Headless.XUnit
open Avalonia.Input
open Avalonia.Threading
open Avalonia.VisualTree
open Marey
open Marey.UnitsOfMeasure
open SkiaSharp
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

let private decay =
    "open Marey.UnitsOfMeasure\nlet t = Array.init 50 (fun i -> float i * 0.1<s>)\nlet fig = Chart.lineIn U.second U.metre t (t |> Array.map (fun t -> 1.0<m> * exp (-t / 2.0<s>)))\n"

/// The same figure, built here, for the export to be compared with.
let private decayFigure () =
    let t = Array.init 50 (fun i -> float i * 0.1<s>)
    Chart.lineIn U.second U.metre t (t |> Array.map (fun t -> 1.0<m> * exp (-t / 2.0<s>)))

[<AvaloniaFact>]
let ``a project opens, saves, takes a change from disk back, and exports what renderPng draws`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-project").FullName
    let script = Path.Combine(dir, "decay.fsx")
    File.WriteAllText(script, decay)
    File.WriteAllText(Path.Combine(dir, "another.fsx"), "let x = 1\n")

    Project.write dir { Project.defaults "decay.fsx" with Marey = "0.9.0" }

    let window = new Shell.MainWindow(Shell.example, Some dir)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let pane = window.GetVisualDescendants().OfType<FigurePane>().Single()
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    pumpUntil 30.0 "the project's figure" (fun () -> not (isNull pane.Picture) && editor.Text = decay)
    Assert.Equal("decay.fsx — Tambour", window.Title)
    Assert.True(window.GetVisualDescendants().OfType<TextBlock>().Any(fun t -> not (isNull t.Text) && t.Text.Contains "last run on Marey 0.9.0"))

    // Typed, the title marks it unsaved; saved, the file and the project say what is there now.
    editor.Editor.CaretOffset <- editor.Text.Length
    editor.Editor.TextArea.PerformTextInput "// saved\n"
    pumpUntil 10.0 "the unsaved mark" (fun () -> window.Title = "decay.fsx • — Tambour")
    window.KeyPress(Key.S, RawInputModifiers.Control, PhysicalKey.S, null)
    pumpUntil 10.0 "the save" (fun () -> File.ReadAllText script = decay + "// saved\n")
    pumpUntil 10.0 "the mark cleared" (fun () -> window.Title = "decay.fsx — Tambour")
    Assert.Equal(Project.mareyVersion, (Project.read dir).Value.Marey)

    // A change on disk is reloaded as one entry of the history, and taken back by Ctrl+Z.
    let saved = File.ReadAllText script
    File.WriteAllText(script, saved.Replace("2.0<s>", "4.0<s>"))
    pumpUntil 10.0 "the reload" (fun () -> editor.Text.Contains "4.0<s>")
    window.KeyPress(Key.Z, RawInputModifiers.Control, PhysicalKey.Z, null)
    pumpUntil 10.0 "the reload taken back" (fun () -> editor.Text = saved)

    // Exported, the figure is what Marey's own PNG export draws of it, once the run that the undo
    // started has drawn it: exported until it is, rather than waiting on a scene that may already
    // have arrived.
    let extent = Chart.size 640.0 400.0
    use measurer = new SkiaTextMeasurer()
    use expected = SKBitmap.Decode(SkiaBackend.renderPng extent (Chart.toSceneWith measurer extent (decayFigure ())))
    let clock = Stopwatch.StartNew()
    let mutable worst = Int32.MaxValue
    let mutable attempt = 0

    while worst <> 0 && clock.Elapsed.TotalSeconds < 30.0 do
        attempt <- attempt + 1
        let png = Path.Combine(dir, $"decay-{attempt}.png")
        window.Post(Shell.ExportTo(png, "png", 640.0, 400.0))
        pumpUntil 30.0 "the export" (fun () -> File.Exists png && (try File.ReadAllBytes(png).Length > 0 with _ -> false))
        use exported = SKBitmap.Decode(File.ReadAllBytes png)
        worst <- (PaneCheck.compare exported expected).Worst
        if worst <> 0 then Thread.Sleep 200

    Assert.Equal(0, worst)
    window.Close()

/// An export shows that it is under way and is cancelled like a run: Cancel ends it, nothing is
/// written, and the next export is.
[<AvaloniaFact>]
let ``an export shows its progress and Cancel ends it`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-export-cancel").FullName
    let script = Path.Combine(dir, "decay.fsx")
    File.WriteAllText(script, decay)

    let window = new Shell.MainWindow("", Some dir)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let pane = window.GetVisualDescendants().OfType<FigurePane>().Single()
    pumpUntil 30.0 "the figure" (fun () -> not (isNull pane.Picture))
    let status (text: string) = window.GetVisualDescendants().OfType<TextBlock>().Any(fun t -> not (isNull t.Text) && t.Text = text)
    let busy () = window.GetVisualDescendants().OfType<ProgressBar>().Any(fun b -> b.IsVisible && b.IsIndeterminate)

    // Cancel straight after: no reply can have been taken yet, as they come on this thread.
    let cancelled = Path.Combine(dir, "cancelled.png")
    window.Post(Shell.ExportTo(cancelled, "png", 640.0, 400.0))
    Assert.True(status "exporting cancelled.png…", "no word of the export under way")
    Assert.True(busy (), "no sign of the export under way")
    window.Post Shell.Cancel
    Assert.True(status "export cancelled")
    Assert.False(busy ())
    // Its reply, if it was already on the way, is let go.
    pumpUntil 30.0 "the figure again" (fun () -> not (isNull pane.Picture))
    Thread.Sleep 500
    Dispatcher.UIThread.RunJobs()
    Assert.False(File.Exists cancelled)

    // The worker is back for the next one, which is written.
    let after = Path.Combine(dir, "after.png")
    window.Post(Shell.ExportTo(after, "png", 640.0, 400.0))
    pumpUntil 30.0 "the next export" (fun () -> File.Exists after && (try File.ReadAllBytes(after).Length > 0 with _ -> false))
    pumpUntil 5.0 "the status" (fun () -> status "exported after.png" && not (busy ()))
    window.Close()

/// The tabs on the right: the figure's, then one per table.
/// What the editor area shows: 0 the script, then each table by its place.
let private sheets (window: Shell.MainWindow) =
    {| SelectedIndex = window.Workspaces.[0].Model.Tab |}

/// A table made, imported or copied is the one shown: the first of a workspace too, whose tab is
/// not there before it.
[<AvaloniaFact>]
let ``a new table is shown at once, the first one too`` () =
    let window = new Shell.MainWindow("let x = 1\n")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    Assert.Equal(0, (sheets window).SelectedIndex)

    for shown in [ 1; 2 ] do
        window.Post Shell.NewTable
        Dispatcher.UIThread.RunJobs()
        Assert.Equal(shown, (sheets window).SelectedIndex)
        pumpUntil 10.0 "the table's grid" (fun () -> window.GetVisualDescendants().OfType<TableGrid>().Any(fun g -> g.IsEffectivelyVisible))

    window.Close()

[<AvaloniaFact>]
let ``a table's edits run the figure again, rename a column in the prelude, undo, and save`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-tables").FullName
    let t = Array.init 30 (fun i -> float i * 0.1)

    let trials: Tambour.Data.Table =
        { Name = "trials"
          Columns =
            [ { Name = "Time"; Unit = "s"; Values = Tambour.Data.Floats t; Uncertainty = None }
              { Name = "Displacement"; Unit = "m"; Values = Tambour.Data.Floats(t |> Array.map (fun t -> 4.9 * t * t)); Uncertainty = None } ] }

    Tambour.Data.Csv.writeFile (Path.Combine(dir, "trials.csv")) trials
    let script = "#load \"prelude.fsx\"\nopen Prelude\n\nlet fig =\n    plot Tables.trials {\n        x U.second (fun r -> r.Time)\n        y U.metre (fun r -> r.Displacement)\n        layer GeomPoint\n    }\n"
    File.WriteAllText(Path.Combine(dir, "figure.fsx"), script)
    Project.write dir (Project.defaults "figure.fsx")

    let window = new Shell.MainWindow(Shell.example, Some dir)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let pane = window.GetVisualDescendants().OfType<FigurePane>().Single()
    pumpUntil 60.0 "the table's figure" (fun () -> not (isNull pane.Picture))
    Assert.Contains("Displacement: float<m>", File.ReadAllText(Path.Combine(dir, "prelude.fsx")))

    // A cell typed into, in the table's tab: the figure runs again and the title marks it.
    window.Post(Shell.SelectTab 1)
    pumpUntil 10.0 "the table's tab" (fun () -> window.GetVisualDescendants().OfType<TableGrid>().Any())
    let current () = window.GetVisualDescendants().OfType<TableGrid>().Single()
    let grid = current ()
    let drawn = pane.Picture
    grid.Select({ Column = 1; Row = 0 }, { Column = 1; Row = 0 })
    grid.TypeInto "100"
    pumpUntil 30.0 "the figure run with the new value" (fun () -> not (obj.ReferenceEquals(pane.Picture, drawn)))
    Assert.EndsWith("• — Tambour", window.Title)

    let value () =
        match grid.Table with
        | Some t ->
            match t.Columns.[1].Values with
            | Tambour.Data.Floats a -> a.[0]
            | _ -> nan
        | None -> nan

    Assert.Equal(100.0, value ())
    window.KeyPress(Key.Z, RawInputModifiers.Control, PhysicalKey.Z, null)
    pumpUntil 10.0 "the value taken back" (fun () -> value () = 0.0)

    // A column renamed: the prelude says so, and the script no longer compiles until it is taken back.
    window.Post(Shell.EditHeader("trials", 1))
    window.Post(Shell.Typed("header name", "Height"))
    window.Post(Shell.ApplyHeader)
    let prelude () = File.ReadAllText(Path.Combine(dir, "prelude.fsx"))
    pumpUntil 10.0 "the prelude written again" (fun () -> prelude().Contains "Height: float<m>")
    pumpUntil 30.0 "the script's error" (fun () -> window.GetVisualDescendants().OfType<TextBlock>().Any(fun b -> not (isNull b.Text) && b.Text = "the script does not compile"))
    window.KeyPress(Key.Z, RawInputModifiers.Control, PhysicalKey.Z, null)
    pumpUntil 10.0 "the rename taken back" (fun () -> prelude().Contains "Displacement: float<m>")

    // And the script runs again, against the prelude as it was.
    let output () =
        window.GetVisualDescendants().OfType<TextBox>()
        |> Seq.map (fun b -> b.Text)
        |> Seq.filter (fun t -> not (isNull t) && t.Contains "FS0039")
        |> String.concat " | "

    (try
        pumpUntil 30.0 "the script run cleanly again" (fun () ->
            window.GetVisualDescendants().OfType<TextBlock>().Any(fun b -> not (isNull b.Text) && b.Text.StartsWith "ran in") && output () = "")
     with e -> failwith $"{e.Message}: {output ()}")

    // Saved: the table's file holds the value typed again.
    // The grid is the one there before the header's form opened and closed.
    Assert.True(obj.ReferenceEquals(grid, current ()), "the grid was made again")
    grid.Select({ Column = 1; Row = 2 }, { Column = 1; Row = 2 })
    grid.TypeInto "7.25"
    pumpUntil 10.0 "the value" (fun () -> grid.Table.Value.Columns.[1].Values.Equals(Tambour.Data.Values.replace 2 (Tambour.Data.Floats [| 7.25 |]) trials.Columns.[1].Values))
    let status () = window.GetVisualDescendants().OfType<TextBlock>() |> Seq.map (fun b -> b.Text) |> Seq.filter (fun t -> not (isNull t) && (t.StartsWith "ran" || t.StartsWith "running" || t.Contains "compile")) |> String.concat " | "

    (try
        pumpUntil 30.0 "the edited table's run, clean" (fun () -> status().StartsWith "ran in" && output () = "")
     with e -> failwith $"{e.Message}: status {status ()}; {output ()}")

    window.KeyPress(Key.S, RawInputModifiers.Control, PhysicalKey.S, null)
    pumpUntil 10.0 "the save" (fun () -> not (window.Title.Contains "•"))

    (try
        pumpUntil 30.0 "the saved script run cleanly" (fun () ->
            window.GetVisualDescendants().OfType<TextBlock>().Any(fun b -> not (isNull b.Text) && b.Text.StartsWith "ran in") && output () = "")
     with e -> failwith $"{e.Message}: {output ()}")

    match Environment.GetEnvironmentVariable "TAMBOUR_CHECK_OUT" with
    | null | "" -> ()
    | out ->
        use frame = window.CaptureRenderedFrame()
        frame.Save(Path.Combine(out, "shell-table.png"), Avalonia.Media.Imaging.PngBitmapEncoderOptions.Default)

    match Tambour.Data.Csv.readFile (Path.Combine(dir, "trials.csv")) with
    | Ok back -> Assert.Equal(Tambour.Data.Values.replace 2 (Tambour.Data.Floats [| 7.25 |]) trials.Columns.[1].Values, back.Columns.[1].Values)
    | Error e -> failwith e

    // A table imported from elsewhere gets a tab of its own, and goes when removed.
    let outside = Path.Combine(Path.GetTempPath(), $"readings-{Guid.NewGuid():N}.csv")
    File.WriteAllText(outside, "a,b\n1,2\n3,4\n")
    window.Post(Shell.Import outside)
    let tables () = window.Workspaces.[0].Model.Tables
    pumpUntil 10.0 "the imported table's tab" (fun () -> (tables ()).Length = 2)
    let name = (List.last (tables ())).Table.Name
    Assert.StartsWith("readings", name)
    window.Post(Shell.RemoveTable name)
    pumpUntil 10.0 "the table removed" (fun () -> (tables ()).Length = 1)
    File.Delete outside
    window.Close()

[<AvaloniaFact>]
let ``two columns selected are plotted, and a row picked in the figure is marked in the grid`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-plotpick").FullName
    let t = Array.init 30 (fun i -> float i * 0.1)

    let trials: Tambour.Data.Table =
        { Name = "trials"
          Columns =
            [ { Name = "Time"; Unit = "s"; Values = Tambour.Data.Floats t; Uncertainty = None }
              { Name = "Height"; Unit = "m"; Values = Tambour.Data.Floats(t |> Array.map (fun t -> 50.0 - 4.9 * t * t)); Uncertainty = None } ] }

    Tambour.Data.Csv.writeFile (Path.Combine(dir, "trials.csv")) trials
    File.WriteAllText(Path.Combine(dir, "figure.fsx"), "// Figures of the trials.\n")
    Project.write dir (Project.defaults "figure.fsx")

    let window = new Shell.MainWindow(Shell.example, Some dir)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    pumpUntil 30.0 "the project's script" (fun () -> editor.Text.StartsWith "// Figures")

    // Both columns selected in the grid, then plotted: a block written, run, and shown.
    window.Post(Shell.SelectTab 1)
    pumpUntil 10.0 "the table's tab" (fun () -> window.GetVisualDescendants().OfType<TableGrid>().Any())
    let grid = window.GetVisualDescendants().OfType<TableGrid>().Single()
    grid.Select({ Column = 0; Row = 0 }, { Column = 1; Row = 0 })
    window.Post Shell.PlotSelected
    pumpUntil 10.0 "the block written" (fun () -> editor.Text.Contains "plot Tables.trials {")
    Assert.Contains("x U.second (fun r -> r.Time)", editor.Text)
    Assert.Contains("y U.metre (fun r -> r.Height)", editor.Text)
    let pane = window.GetVisualDescendants().OfType<FigurePane>().Single()
    pumpUntil 60.0 "the figure" (fun () -> not (isNull pane.Picture))

    // An area around the whole plot picks every row; each is ringed in the figure.
    window.Post(Shell.Pick(Avalonia.Rect(0.0, 0.0, float pane.Picture.Extent.Width, float pane.Picture.Extent.Height)))
    pumpUntil 30.0 "every row ringed" (fun () -> pane.Marks.Length = 30)

    // Ctrl+click on one ring picks its row alone, and the grid marks it.
    let ring = pane.Marks.[7]
    let at = (Avalonia.VisualExtensions.TranslatePoint(pane, ring, window)).Value
    window.MouseDown(at, MouseButton.Left, RawInputModifiers.Control)
    window.MouseUp(at, MouseButton.Left, RawInputModifiers.Control)
    pumpUntil 30.0 "the row picked" (fun () -> pane.Marks.Length = 1)
    window.Post(Shell.SelectTab 1)
    pumpUntil 10.0 "the grid shown again" (fun () -> window.GetVisualDescendants().OfType<TableGrid>().Any())
    Assert.Equal<Set<int>>(set [ 7 ], window.GetVisualDescendants().OfType<TableGrid>().Single().Marked)
    window.Close()

/// Columns with no unit, as a CSV from elsewhere has them, plotted: the block written for a float
/// and for an int column compiles and draws, as it does for columns with units.
[<AvaloniaFact>]
let ``columns without units are plotted, and the block compiles`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-unitless").FullName

    let runs: Tambour.Data.Table =
        { Name = "runs"
          Columns =
            [ { Name = "step"; Unit = null; Values = Tambour.Data.Ints(Array.init 20 id); Uncertainty = None }
              { Name = "auc"; Unit = null; Values = Tambour.Data.Floats(Array.init 20 (fun i -> 0.5 + 0.02 * float i)); Uncertainty = None }
              { Name = "loss"; Unit = null; Values = Tambour.Data.Floats(Array.init 20 (fun i -> 1.0 / float (i + 1))); Uncertainty = None } ] }

    Tambour.Data.Csv.writeFile (Path.Combine(dir, "runs.csv")) runs
    File.WriteAllText(Path.Combine(dir, "figure.fsx"), "// Figures of the runs.\n")
    Project.write dir (Project.defaults "figure.fsx")
    let window = new Shell.MainWindow("", Some dir)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let editor () = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    pumpUntil 30.0 "the project's script" (fun () -> (editor ()).Text.StartsWith "// Figures")
    let status () = window.GetVisualDescendants().OfType<TextBlock>() |> Seq.map (fun b -> b.Text) |> Seq.filter (fun t -> not (isNull t) && (t.StartsWith "ran in" || t.Contains "compile")) |> String.concat " | "
    let pane () = window.GetVisualDescendants().OfType<FigurePane>().Single()

    for columns, figure in [ [ 1; 2 ], "fig"; [ 0; 1 ], "fig2" ] do
        window.Post(Shell.SelectTab 1)
        pumpUntil 10.0 "the table's tab" (fun () -> window.GetVisualDescendants().OfType<TableGrid>().Any())
        let grid = window.GetVisualDescendants().OfType<TableGrid>().Single()
        grid.Select({ Column = List.head columns; Row = 0 }, { Column = List.last columns; Row = 0 })
        window.Post Shell.PlotSelected
        pumpUntil 10.0 "the block written" (fun () -> (editor ()).Text.Contains $"let {figure} =")

        (try
            pumpUntil 30.0 "a clean run" (fun () -> status().StartsWith "ran in")
         with e -> failwith $"{e.Message}: {status ()}; {(editor ()).Text}")

        pumpUntil 30.0 "the figure" (fun () -> not (isNull (pane ()).Picture))

    window.Close()

/// A project with tables but no script yet opens a new script, not the prelude Tambour wrote for
/// the tables; a project's own script is opened before it, whatever their names.
[<Fact>]
let ``a project opens its own script or a new one, never the prelude`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-noscript").FullName
    File.WriteAllText(Path.Combine(dir, "prelude.fsx"), "module Prelude\n")
    Assert.Equal(Path.Combine(dir, "figure.fsx"), (Project.resolve dir).Script)
    Assert.Empty(Project.scripts dir)

    File.WriteAllText(Path.Combine(dir, "zeta.fsx"), "let x = 1\n")
    Assert.Equal(Path.Combine(dir, "zeta.fsx"), (Project.resolve dir).Script)
    Assert.Equal<string[]>([| "zeta.fsx" |], Project.scripts dir)

/// Many tables: their tabs scroll in the pane's header rather than run under Add and the pane's
/// buttons, which stay where they are.
[<AvaloniaFact>]
let ``many tables' tabs scroll beside Add rather than under it`` () =
    let window = new Shell.MainWindow("let x = 1\n")
    window.Width <- 1280.0
    window.Height <- 800.0
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)

    for _ in 1..9 do
        window.Post Shell.NewTable
        Dispatcher.UIThread.RunJobs()

    window.Post(Shell.SelectTab 0)
    Dispatcher.UIThread.RunJobs()
    window.CaptureRenderedFrame().Dispose()
    let add = window.GetVisualDescendants().OfType<Button>().Single(fun b -> b.Name = "add table")
    let strip = add.GetVisualAncestors().OfType<DockPanel>().First().Children.OfType<ScrollViewer>().Single()
    let right (c: Avalonia.Controls.Control) = (Avalonia.VisualExtensions.TranslatePoint(c, Avalonia.Point(c.Bounds.Width, 0.0), window)).Value.X
    let left (c: Avalonia.Controls.Control) = (Avalonia.VisualExtensions.TranslatePoint(c, Avalonia.Point(0.0, 0.0), window)).Value.X
    Assert.True(strip.Extent.Width > strip.Viewport.Width, $"ten tabs fit in {strip.Viewport.Width} px, so this shows nothing")
    Assert.True(right strip <= left add, $"the tabs end at {right strip}, Add begins at {left add}")

    match Environment.GetEnvironmentVariable "TAMBOUR_CHECK_OUT" with
    | null
    | "" -> ()
    | dir ->
        use frame = window.CaptureRenderedFrame()
        frame.Save(Path.Combine(dir, "many-tables.png"), Avalonia.Media.Imaging.PngBitmapEncoderOptions.Default)

    // A table in front takes the editor's place; the figure keeps its side.
    window.Post(Shell.SelectTab 3)
    pumpUntil 10.0 "the table in the editor area" (fun () ->
        window.CaptureRenderedFrame().Dispose()
        let grid = window.GetVisualDescendants().OfType<TableGrid>() |> Seq.tryFind (fun g -> g.IsEffectivelyVisible)
        grid.IsSome && left grid.Value < left add)
    Assert.True(window.GetVisualDescendants().OfType<FigurePane>().Single().IsEffectivelyVisible)
    Assert.False(window.GetVisualDescendants().OfType<ScriptEditor>() |> Seq.exists (fun e -> e.IsEffectivelyVisible))

    match Environment.GetEnvironmentVariable "TAMBOUR_CHECK_OUT" with
    | null
    | "" -> ()
    | dir ->
        use frame = window.CaptureRenderedFrame()
        frame.Save(Path.Combine(dir, "table-in-editor.png"), Avalonia.Media.Imaging.PngBitmapEncoderOptions.Default)

    window.Close()

/// A workspace of several scripts: each opens beside the others in one window tab, keeps its own
/// text and history, runs in its own workers, and the open scripts and the one in front come back
/// when the workspace opens again.
[<AvaloniaFact>]
let ``a workspace's scripts open as its own tabs, each with its history, and come back in order`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-scripts").FullName
    Project.makeWorkspace dir
    let file name = Path.Combine(dir, name)
    File.WriteAllText(file "a.fsx", decay)
    File.WriteAllText(file "b.fsx", "let b = 2\n")
    File.WriteAllText(file "c.fsx", "let c = 3\n")
    Project.write dir (Project.defaults "a.fsx")

    let window = new Shell.MainWindow(Shell.example, Some dir)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let workspace = window.Workspaces.[0]
    pumpUntil 30.0 "a.fsx open" (fun () -> workspace.Model.Path = Some(file "a.fsx"))

    // b opens beside a, in the same window tab.
    window.Post(Shell.OpenTab(file "b.fsx"))
    pumpUntil 10.0 "b in front" (fun () -> workspace.Model.Path = Some(file "b.fsx"))
    Assert.Equal(1, window.Workspaces.Length)
    Assert.Equal("let b = 2\n", workspace.Model.Script)
    let aWorkers = workspace.Model.Parked.[file "a.fsx"].Workers
    Assert.NotEqual(aWorkers.Id, workspace.Model.Workers.Id)

    // Typed into b: b's history has it, a's has not.
    window.Post(Shell.Edited({ Offset = 0; Removed = ""; Inserted = "// typed\n" }, "// typed\nlet b = 2\n"))
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(1, workspace.Model.History.Done.Length)
    Assert.Contains("b.fsx", Shell.unsaved workspace.Model)

    // a's run, begun when the workspace opened, answers to a, wherever it is.
    pumpUntil 60.0 "a's run done" (fun () ->
        match workspace.Model.Parked.TryFind(file "a.fsx") with
        | Some a -> not a.Running && a.Figures.Length = 1
        | None -> false)
    Assert.Empty(workspace.Model.Figures)
    window.Post(Shell.Activate(file "a.fsx"))
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(decay, workspace.Model.Script)
    Assert.Equal("fig", workspace.Model.Figures.[0].Name)
    Assert.Empty(workspace.Model.History.Done)
    // b's change waits, and is still unsaved.
    Assert.Contains("b.fsx", Shell.unsaved workspace.Model)

    // Undo in a takes nothing of b's.
    window.Post Shell.Undo
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(decay, workspace.Model.Script)

    window.Post(Shell.OpenTab(file "c.fsx"))
    pumpUntil 10.0 "c in front" (fun () -> workspace.Model.Path = Some(file "c.fsx"))
    window.Post(Shell.Activate(file "b.fsx"))
    Dispatcher.UIThread.RunJobs()
    window.Post Shell.Save
    pumpUntil 10.0 "everything saved" (fun () -> (Shell.unsaved workspace.Model).IsEmpty)
    Assert.Equal("// typed\nlet b = 2\n", File.ReadAllText(file "b.fsx"))
    let settings = (Project.read dir).Value
    Assert.Equal<string[]>([| "a.fsx"; "b.fsx"; "c.fsx" |], settings.Open)
    Assert.Equal("b.fsx", settings.Script)
    window.Close()

    // Opened again: the same tabs, b in front, a and c read when chosen.
    let again = new Shell.MainWindow(Shell.example, Some dir)
    again.Show()
    let w = again.Workspaces.[0]
    pumpUntil 30.0 "b open" (fun () -> w.Model.Path = Some(file "b.fsx"))
    Assert.Equal<string list>([ file "a.fsx"; file "b.fsx"; file "c.fsx" ], Shell.openScripts w.Model)
    again.Post(Shell.Activate(file "c.fsx"))
    Dispatcher.UIThread.RunJobs()
    Assert.Equal("let c = 3\n", w.Model.Script)

    // Closing one leaves the others.
    again.Post(Shell.CloseScript(file "a.fsx"))
    Dispatcher.UIThread.RunJobs()
    Assert.Equal<string list>([ file "b.fsx"; file "c.fsx" ], Shell.openScripts w.Model)
    again.Close()

/// Inside a workspace: New script makes one of its own beside the others; a script put aside
/// follows a rename and closes when deleted, the workspace staying; closing one with changes asks,
/// and saves it when told to.
[<AvaloniaFact>]
let ``a workspace makes, renames, deletes and closes its scripts in place`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-scripts").FullName
    Project.makeWorkspace dir
    let file name = Path.Combine(dir, name)
    File.WriteAllText(file "a.fsx", "let a = 1\n")
    Project.write dir (Project.defaults "a.fsx")

    let window = new Shell.MainWindow(Shell.example, Some dir)
    window.Show()
    let w = window.Workspaces.[0]
    pumpUntil 30.0 "a.fsx open" (fun () -> w.Model.Path = Some(file "a.fsx"))

    window.Post(Shell.NewScriptNamed "b")
    pumpUntil 10.0 "b made and in front" (fun () -> w.Model.Path = Some(file "b.fsx"))
    Assert.True(File.Exists(file "b.fsx"))
    Assert.Equal(1, window.Workspaces.Length)
    window.Post(Shell.NewScriptNamed "a")
    Dispatcher.UIThread.RunJobs()
    Assert.Contains("is there already", w.Model.Status)

    // a, put aside, renamed on disk: it follows, its text and place kept.
    window.Post(Shell.RenameTo(file "a.fsx", "first"))
    pumpUntil 10.0 "a renamed" (fun () -> List.contains (file "first.fsx") w.Scripts)
    Assert.Equal<string list>([ file "first.fsx"; file "b.fsx" ], w.Scripts)
    window.Post(Shell.Activate(file "first.fsx"))
    Dispatcher.UIThread.RunJobs()
    Assert.Equal("let a = 1\n", w.Model.Script)

    // b, put aside, deleted: it closes, and the workspace stays with first.
    window.Post(Shell.DeleteNow [ file "b.fsx" ])
    pumpUntil 10.0 "b closed" (fun () -> w.Scripts = [ file "first.fsx" ])
    Assert.Equal(1, window.Workspaces.Length)

    // A changed script closed: asked, and saved when told to.
    window.Post(Shell.NewScriptNamed "c")
    pumpUntil 10.0 "c in front" (fun () -> w.Model.Path = Some(file "c.fsx"))
    window.Post(Shell.Edited({ Offset = 0; Removed = ""; Inserted = "let c = 3\n" }, "let c = 3\n"))
    window.Post(Shell.Activate(file "first.fsx"))
    Dispatcher.UIThread.RunJobs()
    let before = App.AnswerUnsaved

    try
        App.AnswerUnsaved <- Some SaveIt
        window.Post(Shell.CloseScript(file "c.fsx"))
        pumpUntil 10.0 "c closed" (fun () -> w.Scripts = [ file "first.fsx" ])
    finally
        App.AnswerUnsaved <- before

    Assert.Equal("let c = 3\n", File.ReadAllText(file "c.fsx"))
    window.Close()

/// A script's tab dragged onto another's goes to its place; a press without a drag moves nothing.
[<AvaloniaFact>]
let ``a script's tab dragged onto another's takes its place`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-drag").FullName
    Project.makeWorkspace dir
    let file name = Path.Combine(dir, name)

    for n in [ "a"; "b"; "c" ] do
        File.WriteAllText(file (n + ".fsx"), $"let {n} = 1\n")

    let settings = { Project.defaults "a.fsx" with Open = [| "a.fsx"; "b.fsx"; "c.fsx" |] }
    Project.write dir settings
    let window = new Shell.MainWindow(Shell.example, Some dir)
    window.Width <- 1280.0
    window.Height <- 800.0
    window.Show()
    let w = window.Workspaces.[0]
    pumpUntil 30.0 "the three tabs" (fun () -> w.Scripts.Length = 3)
    window.CaptureRenderedFrame().Dispose()

    let centre (path: string) =
        let tab =
            window.GetVisualDescendants().OfType<Avalonia.Controls.Control>()
            |> Seq.find (fun c -> c.Tag = box ("script:" + path))

        let o = Avalonia.VisualExtensions.TranslatePoint(tab, Avalonia.Point(tab.Bounds.Width / 2.0, tab.Bounds.Height / 2.0), window)
        o.Value

    let drag (from: Avalonia.Point) (onto: Avalonia.Point) =
        window.MouseDown(from, MouseButton.Left, RawInputModifiers.None)
        window.MouseMove(onto, RawInputModifiers.LeftMouseButton)
        window.MouseUp(onto, MouseButton.Left, RawInputModifiers.None)
        Dispatcher.UIThread.RunJobs()

    drag (centre (file "c.fsx")) (centre (file "a.fsx"))
    pumpUntil 5.0 "c moved first" (fun () -> w.Scripts = [ file "c.fsx"; file "a.fsx"; file "b.fsx" ])
    window.CaptureRenderedFrame().Dispose()
    // A click, not a drag: the order stays.
    let b = centre (file "b.fsx")
    drag b (Avalonia.Point(b.X + 2.0, b.Y))
    Assert.Equal<string list>([ file "c.fsx"; file "a.fsx"; file "b.fsx" ], w.Scripts)
    Assert.Equal<string[]>([| "c.fsx"; "a.fsx"; "b.fsx" |], (Project.read dir).Value.Open)
    window.Close()

/// A script just saved and another of the workspace: switching goes both ways, the editor showing
/// whichever is in front once each has run: their values, of other names, are drawn anew.
[<AvaloniaFact>]
let ``a script just saved and another switch both ways`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-switch").FullName
    Project.makeWorkspace dir
    let file name = Path.Combine(dir, name)
    File.WriteAllText(file "a.fsx", decay)
    File.WriteAllText(file "b.fsx", "let b = 2\n")
    Project.write dir (Project.defaults "a.fsx")

    let window = new Shell.MainWindow(Shell.example, Some dir)
    window.Show()
    let w = window.Workspaces.[0]
    pumpUntil 30.0 "a.fsx open" (fun () -> w.Model.Path = Some(file "a.fsx"))
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().First()
    pumpUntil 10.0 "a in the editor" (fun () -> editor.Text = decay)

    editor.Editor.CaretOffset <- editor.Text.Length
    editor.Editor.TextArea.PerformTextInput "// saved\n"
    window.KeyPress(Key.S, RawInputModifiers.Control, PhysicalKey.S, null)
    pumpUntil 10.0 "the save" (fun () -> File.ReadAllText(file "a.fsx") = decay + "// saved\n")

    for _ in 1..3 do
        window.Post(Shell.OpenTab(file "b.fsx"))
        pumpUntil 10.0 "b in the editor" (fun () -> w.Model.Path = Some(file "b.fsx") && editor.Text = "let b = 2\n")
        // b's run, and a's, the save started, done while b is in front: their values differ.
        pumpUntil 60.0 "the runs done" (fun () ->
            not w.Model.Running
            && w.Model.Variables.Length > 0
            && (match w.Model.Parked.TryFind(file "a.fsx") with Some a -> not a.Running && a.Variables.Length > 0 | None -> false))
        window.Post(Shell.OpenTab(file "a.fsx"))
        pumpUntil 10.0 "a in the editor again" (fun () -> w.Model.Path = Some(file "a.fsx") && editor.Text = decay + "// saved\n")

    window.Close()

/// The script in front closed by the close button on its tab, another having run with values of
/// other names: the other comes to the front and the closed one goes, rather than the two being
/// asked for again and again.
[<AvaloniaFact>]
let ``closing the script in front leaves the other in front`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-close").FullName
    Project.makeWorkspace dir
    let file name = Path.Combine(dir, name)
    File.WriteAllText(file "a.fsx", decay)
    File.WriteAllText(file "b.fsx", "let b = 2\n")
    Project.write dir (Project.defaults "a.fsx")

    let window = new Shell.MainWindow(Shell.example, Some dir)
    window.Show()
    let w = window.Workspaces.[0]
    pumpUntil 30.0 "a.fsx open" (fun () -> w.Model.Path = Some(file "a.fsx"))
    window.Post(Shell.OpenTab(file "b.fsx"))
    pumpUntil 60.0 "b run" (fun () -> w.Model.Path = Some(file "b.fsx") && not w.Model.Running && w.Model.Variables.Length > 0)
    window.Post(Shell.Activate(file "a.fsx"))
    pumpUntil 60.0 "a run" (fun () -> w.Model.Path = Some(file "a.fsx") && not w.Model.Running && w.Model.Variables.Length > 0)

    // Closed by the close button on its own tab.
    let close =
        window.GetVisualDescendants().OfType<Button>()
        |> Seq.find (fun b -> ToolTip.GetTip b = box "Close a.fsx" && b.IsEffectivelyVisible)
    close.RaiseEvent(Avalonia.Interactivity.RoutedEventArgs Button.ClickEvent)
    pumpUntil 10.0 "a closed, b in front" (fun () -> w.Model.Path = Some(file "b.fsx") && Shell.openScripts w.Model = [ file "b.fsx" ])
    window.Close()

/// Another script of the workspace brought to the front draws its first figure at the pane's size:
/// its workers, new, are given the size the pane already has, which no change of it would send.
[<AvaloniaFact>]
let ``another script's first figure is laid out at the pane's size`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-size").FullName
    Project.makeWorkspace dir
    let file name = Path.Combine(dir, name)
    File.WriteAllText(file "a.fsx", decay)
    File.WriteAllText(file "b.fsx", decay.Replace("2.0<s>", "4.0<s>"))
    Project.write dir (Project.defaults "a.fsx")

    // The figure's actions hidden, which otherwise come and go with the switch and send the pane's
    // size again on their own.
    let settings = (Directory.CreateTempSubdirectory "tambour-settings").FullName
    Preferences.write settings { Preferences.defaults with ActionsOpen = false }
    let before = App.SettingsDirectory
    App.SettingsDirectory <- settings
    use _ = { new IDisposable with member _.Dispose() = App.SettingsDirectory <- before }
    let window = new Shell.MainWindow(Shell.example, Some dir)
    window.Width <- 1280.0
    window.Height <- 800.0
    window.Show()
    let w = window.Workspaces.[0]
    let pane = window.GetVisualDescendants().OfType<FigurePane>().Single()
    // The workspace runs a as it opens, which may be before the pane has said its size: its first
    // picture can be at the worker's default, laid out again at the pane's once the size arrives.
    pumpUntil 60.0 "a's figure at the pane's size" (fun () ->
        w.Model.Path = Some(file "a.fsx")
        && not (isNull pane.Picture)
        && abs (float pane.Picture.Extent.Width - pane.Bounds.Width) < 1.0)
    Assert.Equal(pane.Bounds.Width, float pane.Picture.Extent.Width, 1)

    window.Post(Shell.OpenTab(file "b.fsx"))
    pumpUntil 60.0 "b's figure" (fun () ->
        w.Model.Path = Some(file "b.fsx") && not (isNull pane.Picture) && w.Model.Figures.Length = 1 && not w.Model.Running)
    Assert.Equal(pane.Bounds.Width, float pane.Picture.Extent.Width, 1)
    Assert.Equal(pane.Bounds.Height, float pane.Picture.Extent.Height, 1)
    window.Close()
