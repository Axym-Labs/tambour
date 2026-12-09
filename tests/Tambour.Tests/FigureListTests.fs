/// The figure list beside the figure, as a user meets it, with real workers behind it.
[<Xunit.Collection("workers")>]
module Tambour.Tests.FigureListTests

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
open Tambour
open Xunit

let mutable private explain: unit -> string = fun () -> ""

let private pumpUntil (seconds: float) (what: string) (ready: unit -> bool) =
    let seconds = if Environment.GetEnvironmentVariable "GITHUB_ACTIONS" = "true" then 3.0 * seconds else seconds
    let clock = Stopwatch.StartNew()

    while not (ready ()) do
        if clock.Elapsed.TotalSeconds > seconds then
            failwith $"{what} did not happen within {seconds} s{explain ()}"

        Dispatcher.UIThread.RunJobs()
        Thread.Sleep 10

let private log (line: string) =
    TestContext.Current.TestOutputHelper.WriteLine line

let private save (window: Window) (name: string) =
    match Environment.GetEnvironmentVariable "TAMBOUR_CHECK_OUT" with
    | null
    | "" -> ()
    | dir ->
        use frame = window.CaptureRenderedFrame()
        frame.Save(Path.Combine(dir, name), Avalonia.Media.Imaging.PngBitmapEncoderOptions.Default)

/// Two figures, the second's slope `k`.
let private script (k: string) =
    "open Marey.UnitsOfMeasure\n"
    + "let t = Array.init 50 (fun i -> float i * 0.1<s>)\n"
    + "let decay = Chart.lineIn U.second U.metre t (t |> Array.map (fun t -> 1.0<m> * exp (-t / 2.0<s>)))\n"
    + $"let rise = Chart.lineIn U.second U.metre t (t |> Array.map (fun t -> {k} * 1.0<m/s> * t))\n"

let private entries (list: ListBox) =
    list.Items.OfType<Gallery.Listed>() |> Seq.map (fun l -> l.Entry) |> List.ofSeq

let private names (list: ListBox) =
    entries list |> List.map (fun e -> $"{e.Run}:{e.Name}")

/// Gate 19 (b) and (c): each run's figures listed newest first and kept when the script runs
/// again; an earlier one shown large as its picture, with the arrow keys moving through the list;
/// one deleted with Delete, all with the header's button; the picture copied; an unchanged run
/// listing nothing twice.
[<AvaloniaFact>]
let ``each run's figures are listed newest first, and an earlier one is shown as its picture`` () =
    let window = new Shell.MainWindow(script "2.0")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let pane = window.GetVisualDescendants().OfType<FigurePane>().Single()
    let list = window.GetVisualDescendants().OfType<ListBox>().Single(fun l -> l.Name = "figure list")
    Assert.True(list.IsEffectivelyVisible, "the figure list is not shown")
    explain <- fun () -> "; listed: " + String.Join(", ", entries list |> List.map (fun e -> $"{e.Run}:{e.Name} {e.Width}x{e.Height} {e.Png.Length}")) + $"; status: {window.Workspaces.[0].Model.Status}"
    let clock = Stopwatch.StartNew()
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "a figure" (fun () -> not (isNull pane.Picture))
    let scene = clock.Elapsed.TotalMilliseconds
    pumpUntil 30.0 "the run's two pictures" (fun () -> (entries list).Length = 2)
    let listed = clock.Elapsed.TotalMilliseconds
    log $"figure on screen after {scene:F0} ms, both listed after {listed:F0} ms"
    Assert.Equal<string list>([ "1:decay"; "1:rise" ], names list)
    // The live figure is the one selected in the list.
    Assert.Equal(0, list.SelectedIndex)

    let clear = window.GetVisualDescendants().OfType<Button>().Single(fun b -> string (ToolTip.GetTip b) = "Delete all figures from the list")
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "the second run's pictures" (fun () -> (entries list |> List.filter (fun e -> e.Run = 2)).Length = 2)
    // The list holds the last run alone; the history every run's, here the same two, as the
    // first run drew the same pictures (laid out at the list's own size) and gave way to these.
    Assert.Equal<string list>([ "2:decay"; "2:rise" ], names list)
    let history = window.GetVisualDescendants().OfType<Border>().Single(fun b -> b.Name = "figure history")
    (history.GetVisualDescendants().OfType<Button>().First()).RaiseEvent(Avalonia.Interactivity.RoutedEventArgs Button.ClickEvent)
    pumpUntil 5.0 "the history on" (fun () -> window.Workspaces.[0].Model.Gallery.History)
    Assert.Equal<string list>([ "2:decay"; "2:rise" ], names list)
    clear.RaiseEvent(Avalonia.Interactivity.RoutedEventArgs Button.ClickEvent)
    pumpUntil 5.0 "the list emptied" (fun () -> (entries list).IsEmpty)
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "the third run's pictures" (fun () -> names list = [ "3:decay"; "3:rise" ])

    // The script changed and run again: its figures on top, the first run's kept below.
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    let at = editor.Text.IndexOf "2.0 * 1.0<m/s>"
    editor.Editor.Document.Replace(at, 3, "5.0")
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    // `decay` drew the same, so its first picture gave way to the new one.
    pumpUntil 30.0 "the changed run's pictures" (fun () -> names list = [ "4:decay"; "4:rise"; "3:rise" ])
    // The chosen entry in the theme's subtle accent, not Fluent's full one.
    window.CaptureRenderedFrame().Dispose()
    let chosen =
        (list.ContainerFromIndex list.SelectedIndex).GetVisualDescendants().OfType<Avalonia.Controls.Presenters.ContentPresenter>()
        |> Seq.find (fun p -> p.Name = "PART_ContentPresenter")
    Assert.Equal(Some window.Workspaces.[0].Model.Look.Roles.AccentSubtle, (match chosen.Background with :? Avalonia.Media.ISolidColorBrush as b -> Some b.Color | _ -> None))

    // The live run's two say so; the earlier one gives its time.
    pumpUntil 5.0 "the live ones marked" (fun () ->
        window.CaptureRenderedFrame().Dispose()
        list.GetVisualDescendants().OfType<TextBlock>().Count(fun t -> t.Text = "now") = 2)
    save window "figure-list.png"

    // A change of theme draws every entry anew in it, the chosen one still chosen.
    let theme = App.Theme
    App.Choose Preferences.Dark
    let dark = Palette.dark

    pumpUntil 5.0 "the list in the dark theme" (fun () ->
        window.CaptureRenderedFrame().Dispose()
        let now = list.GetVisualDescendants().OfType<TextBlock>().Where(fun t -> t.Text = "now") |> List.ofSeq
        let presenter =
            match list.ContainerFromIndex list.SelectedIndex with
            | null -> None
            | c -> c.GetVisualDescendants().OfType<Avalonia.Controls.Presenters.ContentPresenter>() |> Seq.tryFind (fun p -> p.Name = "PART_ContentPresenter")
        now.Length = 2
        && now |> List.forall (fun t -> match t.Foreground with :? Avalonia.Media.ISolidColorBrush as b -> b.Color = dark.Text | _ -> false)
        && (match presenter |> Option.map (fun p -> p.Background) with Some(:? Avalonia.Media.ISolidColorBrush as b) -> b.Color = dark.Roles.AccentSubtle | _ -> false))

    App.Choose theme

    // An earlier figure, chosen in the list: its picture in place of the live pane, and the
    // export of the live figure not offered for it.
    list.SelectedIndex <- 2
    pumpUntil 5.0 "the earlier picture" (fun () -> not pane.IsEffectivelyVisible)
    pumpUntil 5.0 "the picture shown large" (fun () ->
        window.CaptureRenderedFrame().Dispose()
        window.GetVisualDescendants().OfType<Image>().Any(fun i -> i.IsEffectivelyVisible && i.Bounds.Width > 200.0))
    Assert.True(window.GetVisualDescendants().OfType<TextBlock>().Any(fun t -> not (isNull t.Text) && t.Text.StartsWith "rise, run 3 at"), "the banner does not say what is shown")
    let export = Shell.commands |> List.find (fun c -> c.Header = "_Export figure…")
    let workspace = window.Workspaces.[0]
    Assert.False(export.Enabled workspace.Model, "export is offered for an earlier run's picture")
    save window "figure-list-earlier.png"

    // The arrow keys move through the list: up to the live `rise`, which the pane drives again.
    // As a click leaves it: the entry's own container focused.
    (list.ContainerFromIndex list.SelectedIndex).Focus() |> ignore
    window.KeyPress(Key.Up, RawInputModifiers.None, PhysicalKey.ArrowUp, null)
    pumpUntil 10.0 "the live figure again" (fun () -> pane.IsEffectivelyVisible && workspace.Model.Selected = 1)
    pumpUntil 30.0 "its scene" (fun () -> not (isNull pane.Picture) && pane.Picture.Figure = 1)
    Assert.Equal(1, list.SelectedIndex)

    // Ctrl+C in the list copies the figure's picture.
    window.KeyPress(Key.C, RawInputModifiers.Control, PhysicalKey.C, "c")
    pumpUntil 10.0 "the copy" (fun () -> workspace.Model.Status = "copied the figure's image")

    // Delete takes it off the list, and the one that took its place is shown: the earlier `rise`.
    window.KeyPress(Key.Delete, RawInputModifiers.None, PhysicalKey.Delete, null)
    pumpUntil 10.0 "the figure deleted" (fun () -> names list = [ "4:decay"; "3:rise" ])
    pumpUntil 10.0 "the next one shown" (fun () -> list.SelectedIndex = 1 && not pane.IsEffectivelyVisible)

    // The same script run again lists nothing twice: its pictures replace the last run's.
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "the unchanged run's pictures" (fun () -> names list = [ "5:decay"; "5:rise"; "3:rise" ])
    Assert.True(pane.IsEffectivelyVisible, "a run does not show its own figure")

    // Delete all, from the list's header: the list is empty and the live figure stays.
    clear.RaiseEvent(Avalonia.Interactivity.RoutedEventArgs Button.ClickEvent)
    pumpUntil 5.0 "the list emptied" (fun () -> (entries list).IsEmpty)
    Assert.True(pane.IsEffectivelyVisible && not (isNull pane.Picture), "the live figure went with the list")
    window.Close()

/// The list is hidden and shown again from the View menu's command, and a script that throws
/// lists nothing.
[<AvaloniaFact>]
let ``the figure list hides from its command, and a run that fails adds nothing`` () =
    let window = new Shell.MainWindow(script "1.0")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let list = window.GetVisualDescendants().OfType<ListBox>().Single(fun l -> l.Name = "figure list")
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "the run's two pictures" (fun () -> (entries list).Length = 2)
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    editor.Editor.Document.Insert(editor.Text.Length, "let broken : int = \"text\"\n")
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "the failed run" (fun () -> window.Workspaces.[0].Model.Status = "the script does not compile")
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(2, (entries list).Length)
    let toggle = Shell.commands |> List.find (fun c -> c.Header = "Figure _list")
    window.Workspaces.[0].Post toggle.Msg
    pumpUntil 5.0 "the list hidden" (fun () -> not list.IsEffectivelyVisible)
    window.Workspaces.[0].Post toggle.Msg
    pumpUntil 5.0 "the list shown" (fun () -> list.IsEffectivelyVisible)
    window.Close()

/// The figure's side collapses to its stripe, and the editor area takes the width; the figure
/// list's button opens the side again with the list.
[<AvaloniaFact>]
let ``the figure's side collapses to its stripe and comes back`` () =
    let window = new Shell.MainWindow(script "2.0")
    window.Width <- 1280.0
    window.Height <- 800.0
    window.Show()
    let w = window.Workspaces.[0]
    let pane = window.GetVisualDescendants().OfType<FigurePane>().Single()
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    window.CaptureRenderedFrame().Dispose()
    let split = editor.Bounds.Width
    Assert.True(pane.IsEffectivelyVisible)

    window.Post Shell.ToggleFigure
    pumpUntil 5.0 "the side collapsed" (fun () -> window.CaptureRenderedFrame().Dispose(); not pane.IsEffectivelyVisible && editor.Bounds.Width > split + 300.0)
    Assert.False w.Model.FigureOpen
    let list = window.GetVisualDescendants().OfType<ListBox>().Single(fun l -> l.Name = "figure list")
    Assert.False(list.IsEffectivelyVisible, "the figure list is drawn over the editor")
    save window "figure-collapsed.png"

    // The list's stripe button brings the side back, with the list open.
    window.Post Shell.ToggleFigures
    pumpUntil 5.0 "the side back" (fun () -> window.CaptureRenderedFrame().Dispose(); pane.IsEffectivelyVisible && abs (editor.Bounds.Width - split) < 2.0)
    Assert.True(w.Model.FigureOpen && w.Model.FiguresOpen)
    window.Close()

/// A figure's binding taken out of the script and run again: the list holds the run's one figure,
/// the one taken out only in the history.
[<AvaloniaFact>]
let ``a figure whose binding is gone goes to the history`` () =
    let window = new Shell.MainWindow(script "2.0")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let list = window.GetVisualDescendants().OfType<ListBox>().Single(fun l -> l.Name = "figure list")
    explain <- fun () -> "; listed: " + String.Join(", ", names list) + $"; status: {window.Workspaces.[0].Model.Status}"
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "the run's two pictures" (fun () -> names list = [ "1:decay"; "1:rise" ])
    list.SelectedIndex <- 1
    pumpUntil 5.0 "rise on screen" (fun () -> window.Workspaces.[0].Model.Selected = 1)

    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    let at = editor.Text.IndexOf "let rise"
    editor.Editor.Document.Remove(at, editor.Text.Length - at)
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "the second run's picture" (fun () -> (entries list |> List.exists (fun e -> e.Run = 2)))
    let clock = Stopwatch.StartNew()
    while clock.Elapsed.TotalSeconds < 2.0 do
        Dispatcher.UIThread.RunJobs()
        Thread.Sleep 10
    log ("model: " + String.Join(", ", window.Workspaces.[0].Model.Gallery.Entries |> List.map (fun e -> $"{e.Run}:{e.Name}:{e.Figure}")))
    window.CaptureRenderedFrame().Dispose()
    let shown = list.GetVisualDescendants().OfType<TextBlock>() |> Seq.filter (fun t -> t.IsEffectivelyVisible) |> Seq.map (fun t -> t.Text) |> List.ofSeq
    log ("shown: " + String.Join(" | ", shown))
    Assert.Equal<string list>([ "2:decay" ], names list)
    Assert.DoesNotContain("rise", shown)
    window.Close()

/// A run stopped after a figure's binding was taken out: the figure chosen afterwards has the last
/// good script run again for the new worker, which is no new run of the list's, so the figure
/// taken out does not come back as one.
[<AvaloniaFact>]
let ``the run made again after a stop adds no figures to the list`` () =
    let window = new Shell.MainWindow(script "2.0")
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let w = window.Workspaces.[0]
    let list = window.GetVisualDescendants().OfType<ListBox>().Single(fun l -> l.Name = "figure list")
    explain <- fun () -> "; listed: " + String.Join(", ", names list) + $"; status: {w.Model.Status}"
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "the run's two pictures" (fun () -> names list = [ "1:decay"; "1:rise" ])

    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    let at = editor.Text.IndexOf "let rise"
    editor.Editor.Document.Replace(at, editor.Text.Length - at, "while true do ()\n")
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 10.0 "running" (fun () -> w.Model.Running)
    Thread.Sleep 500
    window.Post Shell.Cancel
    pumpUntil 10.0 "stopped" (fun () -> not w.Model.Running)

    // The other figure chosen: the old script, with `rise`, runs again first, unheard.
    window.Post(Shell.Select 1)
    pumpUntil 30.0 "rise on screen" (fun () -> not (isNull w.Model.Picture) && w.Model.Picture.Figure = 1)
    let clock = Stopwatch.StartNew()
    while clock.Elapsed.TotalSeconds < 2.0 do
        Dispatcher.UIThread.RunJobs()
        Thread.Sleep 10
    Assert.Equal<string list>([ "1:decay"; "1:rise" ], names list)
    Assert.Equal(1, w.Model.Gallery.Run)
    window.Close()

/// Six figures, each its own slope.
let private many (prefix: string) =
    "open Marey.UnitsOfMeasure\n"
    + "let t = Array.init 20 (fun i -> float i * 0.1<s>)\n"
    + String.concat "" [ for i in 0 .. 5 -> $"let {prefix}{i} = Chart.lineIn U.second U.metre t (t |> Array.map (fun t -> {i + 1}.0 * 1.0<m/s> * t))\n" ]

/// The figure list and the figure's menu both show which figure is on screen. Two choices of
/// figure waiting together (as a switch of script can leave them) once drew each other back in
/// turn, and the window hung; each is now drawn once and the loop goes quiet.
[<AvaloniaFact>]
let ``two figure selections queued together settle`` () =
    let dir = (Directory.CreateTempSubdirectory "tambour-selections").FullName
    Project.makeWorkspace dir
    let a = Path.Combine(dir, "a.fsx")
    File.WriteAllText(a, many "fa")
    let window = new Shell.MainWindow("", Some a)
    window.Show()
    let w = window.Active
    let list () = window.GetVisualDescendants().OfType<ListBox>().Single(fun l -> l.Name = "figure list")
    pumpUntil 60.0 "a's figures" (fun () -> (entries (list ())).Length = 6)
    let mutable fired = false
    let mutable count = 0
    w.Updated.Add(fun msg ->
        count <- count + 1
        if count > 2000 then failwith "the selections never settle"
        match msg with
        | Shell.Msg.ToggleBottomTab _ when not fired ->
            fired <- true
            window.Post(Shell.Select 3)
            window.Post(Shell.Select 4)
        | _ -> ())
    let before = count
    window.Post(Shell.ToggleBottomTab 0)
    Dispatcher.UIThread.RunJobs()
    log $"messages after the two selections: {count - before}"
    Assert.True(count - before < 50, $"{count - before} messages")
    window.Ask <- fun _ -> System.Threading.Tasks.Task.FromResult Discard
    window.Close()
