/// The figure in a window of its own, beside the main one: taken out and back, its keys, its theme,
/// the tab it follows, the place it is kept at, and docked again by dragging its header back.
[<Xunit.Collection("workers")>]
module Tambour.Tests.FigureWindowTests

open System
open System.Diagnostics
open System.IO
open System.Linq
open System.Threading
open Avalonia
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

let private script (points: int) =
    "open Marey.UnitsOfMeasure\n"
    + $"let t = Array.init {points} (fun i -> float i * 0.001<s>)\n"
    + "let decay = Chart.scatterIn U.second U.metre t (t |> Array.map (fun t -> 1.0<m> * exp (-t / 2.0<s>)))\n"

let private panes (w: Visual) = w.GetVisualDescendants().OfType<FigurePane>() |> List.ofSeq

let private figureList (w: Visual) =
    w.GetVisualDescendants().OfType<ListBox>() |> Seq.tryFind (fun l -> l.Name = "figure list")

let private press (w: Window) (key: Key) (modifiers: RawInputModifiers) =
    w.KeyPress(key, modifiers, PhysicalKey.None, null)
    w.KeyRelease(key, modifiers, PhysicalKey.None, null)

/// Gate 21 (a)–(c): out into a window of its own with the list and the live figure, which paints
/// and is laid out at its new size; nothing of it left in the main window; a change of theme
/// reaching it; Run's key and Find action's pressed there; closed, it is back in the main window.
[<AvaloniaFact>]
let ``the figure goes into a window of its own and back`` () =
    let window = new Shell.MainWindow(script 50)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let model () = window.Workspaces.[0].Model
    explain <- fun () -> $"; status: {(model ()).Status}"
    press window Key.F5 RawInputModifiers.None
    pumpUntil 30.0 "a figure" (fun () -> not (isNull (model ()).Picture))

    window.Post Shell.ToggleFigureWindow
    pumpUntil 5.0 "the figure's window" (fun () -> not (isNull window.FigureWindow) && window.FigureWindow.IsVisible)
    let out = window.FigureWindow
    pumpUntil 5.0 "the pane in the figure's window" (fun () -> (panes out).Length = 1)
    Assert.True((model ()).FigureWindow)
    Assert.Empty(panes window)
    Assert.True((figureList out).IsSome, "the figure list did not go with the figure")
    Assert.True((figureList window).IsNone, "the figure list stayed in the main window")
    Assert.Equal("Figure · " + window.Workspaces.[0].TabName, out.Title)

    // Live there: painted, and laid out by the worker at the pane's new size.
    let pane = (panes out).Single()
    let mutable painted = None
    use _ = pane.Painted.Subscribe(fun r -> painted <- Some r)

    pumpUntil 30.0 "the figure laid out at its new size" (fun () ->
        out.CaptureRenderedFrame().Dispose()
        not (isNull pane.Picture) && abs (float pane.Picture.Extent.Width - pane.Bounds.Width) < 1.0 && pane.Bounds.Width > 0.0)

    match painted with
    | Some(Painted _) -> ()
    | other -> failwith $"the pane did not paint: {other}"

    // The main window's right side gives the editor the width.
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    Assert.True(editor.Bounds.Width > window.Bounds.Width * 0.8, $"the editor is {editor.Bounds.Width} of {window.Bounds.Width}")

    // A change of theme reaches it.
    let theme = App.Theme

    try
        App.Choose Preferences.Dark

        pumpUntil 5.0 "the figure's window in the dark theme" (fun () ->
            out.CaptureRenderedFrame().Dispose()
            out.ActualThemeVariant = Styling.ThemeVariant.Dark
            && out.GetVisualDescendants().OfType<DockPanel>()
            |> Seq.exists (fun d -> match d.Background with :? Media.ISolidColorBrush as b -> b.Color = Palette.dark.Surface | _ -> false))
    finally
        App.Choose theme

    // The commands' keys, pressed in the figure's window.
    let run = (model ()).Gallery.Run
    press out Key.F5 RawInputModifiers.None
    pumpUntil 30.0 "a run from the figure's window" (fun () -> (model ()).Gallery.Run > run)
    press out Key.F1 RawInputModifiers.None
    pumpUntil 5.0 "Find action from the figure's window" (fun () -> (model ()).Finding.IsSome)
    window.Post Shell.FindClose

    // Closed, the figure is back, live.
    out.Close()
    pumpUntil 5.0 "the figure docked" (fun () -> isNull window.FigureWindow && (panes window).Length = 1)
    Assert.False((model ()).FigureWindow)
    Assert.True((figureList window).IsSome)
    let back = (panes window).Single()
    pumpUntil 10.0 "the figure painted in the main window" (fun () ->
        window.CaptureRenderedFrame().Dispose()
        not (isNull back.Picture) && back.IsEffectivelyVisible)

    // Out again, and back by Dock.
    window.Post Shell.ToggleFigureWindow
    pumpUntil 5.0 "out again" (fun () -> not (isNull window.FigureWindow))
    window.Post Shell.ToggleFigureWindow
    pumpUntil 5.0 "docked by Dock" (fun () -> isNull window.FigureWindow && (panes window).Length = 1)
    window.Close()

/// Gate 21 (f) in part: a figure past the GPU path's threshold, out in its own window, is drawn by
/// that path there; the pane it left gives its GL context back.
[<AvaloniaFact>]
let ``a GPU-path figure is drawn in the figure's window, and the pane it left lets its renderer go`` () =
    let window = new Shell.MainWindow(script 20000)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let model () = window.Workspaces.[0].Model
    explain <- fun () -> $"; status: {(model ()).Status}"
    press window Key.F5 RawInputModifiers.None
    let docked = (panes window).Single()
    pumpUntil 60.0 "a figure" (fun () -> not (isNull docked.Picture))
    window.CaptureRenderedFrame().Dispose()
    Assert.Equal(Some Gpu, docked.PaintPath)
    log $"docked: GPU {docked.GpuRenderer}, failure {docked.GpuFailure}"

    window.Post Shell.ToggleFigureWindow
    pumpUntil 5.0 "the figure's window" (fun () -> not (isNull window.FigureWindow) && (panes window.FigureWindow).Length = 1)
    let pane = (panes window.FigureWindow).Single()
    pumpUntil 30.0 "the figure drawn there" (fun () -> window.FigureWindow.CaptureRenderedFrame().Dispose(); not (isNull pane.Picture))
    Assert.Equal(Some Gpu, pane.PaintPath)
    log $"out: GPU {pane.GpuRenderer}, failure {pane.GpuFailure}"
    Assert.Equal(docked.GpuFailure.IsNone, pane.GpuFailure.IsNone)
    Assert.Equal(None, docked.GpuRenderer)
    window.Close()

/// Gate 21 (d): with two tabs, the figure's window shows the front tab's figure side, and a new tab
/// opened while it is out has its figure there too.
[<AvaloniaFact>]
let ``the figure's window shows the front tab's figure`` () =
    let window = new Shell.MainWindow([ script 50, None; "let x = 1\n", None ])
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    window.Post Shell.ToggleFigureWindow
    pumpUntil 5.0 "the figure's window" (fun () -> not (isNull window.FigureWindow))
    let out = window.FigureWindow
    let shown () = out.GetVisualDescendants().OfType<FigurePane>().Where(fun p -> p.IsEffectivelyVisible) |> List.ofSeq
    pumpUntil 5.0 "both tabs out" (fun () -> window.Workspaces |> List.forall (fun w -> w.Model.FigureWindow))
    Assert.Equal(2, out.Hosts.Length)

    let front () = window.Active
    pumpUntil 5.0 "the front tab's figure shown" (fun () -> shown().Length = 1)
    Assert.Same(front().FigureHost, (shown().Single()).GetVisualAncestors().OfType<Control>().First(fun c -> obj.ReferenceEquals(c, front().FigureHost)))
    window.ShowTab 0
    pumpUntil 5.0 "the other tab's figure shown" (fun () ->
        shown().Length = 1 && (shown().Single()).GetVisualAncestors().Contains(window.Workspaces.[0].FigureHost))
    Assert.StartsWith("Figure · ", out.Title)

    window.Post Shell.NewWorkspace
    pumpUntil 5.0 "a third tab, its figure out" (fun () -> window.Workspaces.Length = 3 && window.Workspaces.[2].Model.FigureWindow)
    pumpUntil 5.0 "its figure shown" (fun () -> shown().Length = 1 && (shown().Single()).GetVisualAncestors().Contains(window.Workspaces.[2].FigureHost))
    window.Close()

/// Gate 21 (e): the figure out, its window's place and size, kept in settings.json as the main
/// window closes, and the next start opens it out there; docked, the next start keeps it docked.
[<AvaloniaFact>]
let ``the figure's window is kept for the next start`` () =
    let dir = Path.Combine(Path.GetTempPath(), $"tambour-figure-window-{Guid.NewGuid():N}")
    Directory.CreateDirectory dir |> ignore
    let before = App.SettingsDirectory
    App.SettingsDirectory <- dir

    try
        let file = Path.Combine(dir, "a.fsx")
        File.WriteAllText(file, "let x = 1\n")
        let window = Shell.MainWindow.Start(Some file)
        window.Show()
        pumpUntil 5.0 "a tab" (fun () -> not window.Workspaces.IsEmpty)
        window.Post Shell.ToggleFigureWindow
        pumpUntil 5.0 "the figure's window" (fun () -> not (isNull window.FigureWindow))
        let out = window.FigureWindow
        out.Position <- PixelPoint(300, 120)
        out.Width <- 500.0
        out.Height <- 400.0
        Dispatcher.UIThread.RunJobs()
        window.Close()
        Assert.True(out.PlatformImpl = null || not out.IsVisible, "the figure's window outlived the main one")

        let kept = Preferences.read dir
        Assert.True(kept.FigureOut, "not kept as out")
        Assert.Equal(Some(300, 120, 500.0, 400.0), kept.FigureWindow |> Option.map (fun p -> p.X, p.Y, p.Width, p.Height))
        let text = File.ReadAllText(Path.Combine(dir, Preferences.FileName))
        Assert.Contains("\"figureWindow\"", text)

        let again = Shell.MainWindow.Start None
        again.Show()
        pumpUntil 5.0 "the figure out at the start" (fun () -> not (isNull again.FigureWindow) && again.FigureWindow.IsVisible)
        pumpUntil 5.0 "the tab's figure out" (fun () -> not again.Workspaces.IsEmpty && again.Workspaces.[0].Model.FigureWindow)
        Assert.Equal(PixelPoint(300, 120), again.FigureWindow.Position)
        Assert.Equal(500.0, again.FigureWindow.Width)

        // Docked by closing it, it stays docked at the next start.
        again.FigureWindow.Close()
        pumpUntil 5.0 "docked" (fun () -> isNull again.FigureWindow)
        again.Close()
        Assert.False((Preferences.read dir).FigureOut)

        let third = Shell.MainWindow.Start None
        third.Show()
        Dispatcher.UIThread.RunJobs()
        Assert.True(isNull third.FigureWindow)
        third.Close()
    finally
        App.SettingsDirectory <- before

        try
            Directory.Delete(dir, true)
        with _ ->
            ()

/// The figure out at the last start, and the only tab's script deleted since: the window opens on
/// the start view with the figure's window empty, where it used to throw as it opened.
[<AvaloniaFact>]
let ``the figure out at the start with no tab to show`` () =
    let dir = Path.Combine(Path.GetTempPath(), $"tambour-figure-no-tab-{Guid.NewGuid():N}")
    Directory.CreateDirectory dir |> ignore
    let before = App.SettingsDirectory
    App.SettingsDirectory <- dir

    try
        let file = Path.Combine(dir, "gone.fsx")
        File.WriteAllText(file, "let x = 1\n")
        let window = Shell.MainWindow.Start(Some file)
        window.Show()
        pumpUntil 5.0 "a tab" (fun () -> not window.Workspaces.IsEmpty)
        window.Post Shell.ToggleFigureWindow
        pumpUntil 5.0 "the figure's window" (fun () -> not (isNull window.FigureWindow))
        window.Close()
        Assert.True((Preferences.read dir).FigureOut, "not kept as out")
        File.Delete file

        let again = Shell.MainWindow.Start None
        again.Show()
        pumpUntil 5.0 "the figure out at the start" (fun () -> not (isNull again.FigureWindow) && again.FigureWindow.IsVisible)
        Assert.Empty(again.Workspaces)
        Assert.Equal("Figure", again.FigureWindow.Title)
        again.Close()
    finally
        App.SettingsDirectory <- before

        try
            Directory.Delete(dir, true)
        with _ ->
            ()

/// D229 (b): the figure's header dragged back over the main window's right side shows the drop
/// target there and docks the figure where it is let go; let go elsewhere, it stays out. The
/// header's buttons are not a handle.
[<AvaloniaFact>]
let ``the figure's header dragged onto the main window's right side docks it`` () =
    let window = new Shell.MainWindow(script 50)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    window.Post Shell.ToggleFigureWindow
    pumpUntil 5.0 "the figure's window" (fun () -> not (isNull window.FigureWindow))
    let out = window.FigureWindow
    out.CaptureRenderedFrame().Dispose()
    let header = out.GetVisualDescendants().OfType<Border>().Single(fun b -> b.Name = "figure header")
    // On its title, "Figure", at the left of the header.
    let grab = (header.TranslatePoint(Point(Tokens.Space.s4, header.Bounds.Height / 2.0), out)).Value
    let deck = window.GetVisualDescendants().OfType<Shell.Workspace>().Single().Parent :?> Visual
    let onMain (x: float) = deck.PointToScreen(Point(deck.Bounds.Width * x, deck.Bounds.Height / 2.0))
    let toOut (screen: PixelPoint) = out.PointToClient screen

    // Over the editor's half: no target, and let go there, still out.
    out.MouseDown(grab, MouseButton.Left, RawInputModifiers.None)
    out.MouseMove(Point(grab.X + 30.0, grab.Y + 30.0), RawInputModifiers.LeftMouseButton)
    out.MouseMove(toOut (onMain 0.2), RawInputModifiers.LeftMouseButton)
    Dispatcher.UIThread.RunJobs()
    Assert.False(window.DropShown, "the drop target shown over the editor")
    out.MouseUp(toOut (onMain 0.2), MouseButton.Left, RawInputModifiers.None)
    Dispatcher.UIThread.RunJobs()
    Assert.False(isNull window.FigureWindow, "docked where it was let go over the editor")

    // A press on one of the header's buttons drags nothing.
    let dock = header.GetVisualDescendants().OfType<Button>().First(fun b -> not (isNull (ToolTip.GetTip b)))
    let onButton = (dock.TranslatePoint(Point(dock.Bounds.Width / 2.0, dock.Bounds.Height / 2.0), out)).Value
    let position = out.Position
    out.MouseDown(onButton, MouseButton.Left, RawInputModifiers.None)
    out.MouseMove(Point(onButton.X + 40.0, onButton.Y + 40.0), RawInputModifiers.LeftMouseButton)
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(position, out.Position)
    out.MouseUp(Point(onButton.X + 40.0, onButton.Y + 40.0), MouseButton.Left, RawInputModifiers.None)
    Dispatcher.UIThread.RunJobs()

    // Over the figure's place: the target shown, and let go there, docked.
    let grab = (header.TranslatePoint(Point(Tokens.Space.s4, header.Bounds.Height / 2.0), out)).Value
    out.MouseDown(grab, MouseButton.Left, RawInputModifiers.None)
    out.MouseMove(Point(grab.X + 30.0, grab.Y + 30.0), RawInputModifiers.LeftMouseButton)
    out.MouseMove(toOut (onMain 0.85), RawInputModifiers.LeftMouseButton)
    Dispatcher.UIThread.RunJobs()
    Assert.True(window.DropShown, "no drop target over the figure's place")
    out.MouseUp(toOut (onMain 0.85), MouseButton.Left, RawInputModifiers.None)
    pumpUntil 5.0 "the figure docked" (fun () -> isNull window.FigureWindow && (panes window).Length = 1)
    Assert.False(window.DropShown)
    Assert.False(window.Workspaces.[0].Model.FigureWindow)
    window.Close()
