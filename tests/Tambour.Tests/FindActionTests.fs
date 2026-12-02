/// Find action, as PyCharm's: every command by name, with its menu and keys, done from the list.
[<Xunit.Collection("workers")>]
module Tambour.Tests.FindActionTests

open System
open System.Linq
open System.Threading
open Avalonia.Controls
open Avalonia.Headless
open Avalonia.Headless.XUnit
open Avalonia.Input
open Avalonia.Interactivity
open Avalonia.Threading
open Avalonia.VisualTree
open Tambour
open Xunit

let private names (query: string) =
    Shell.matchingCommands query |> List.map (fun c -> Shell.plainName c.Header)

[<Fact>]
let ``a query finds commands by name, by word and by PyCharm's name for them, the best first`` () =
    Assert.Equal("Full view", names "full" |> List.head)
    Assert.Equal("Delete figure", names "dele fig" |> List.head)
    Assert.Contains("Preferences", names "settings")
    Assert.Contains("Cancel", names "stop")
    Assert.Contains("Figure list", names "plots")
    Assert.Contains("Show fixes", names "context actions")
    // By its menu: every command of the Figure menu.
    Assert.True((names "figure").Length >= 9)
    Assert.Empty(names "no such command")
    // The figure's actions, by their names and by what they do.
    Assert.Equal("Logit y axis", names "logit" |> List.head)
    Assert.Contains("Time on x axis, UTC", names "date")
    Assert.Contains("Colorbar below", names "colorbar")
    Assert.Contains("Rasterise layers", names "rasterize")
    Assert.Equal(Shell.commands.Length, (names "").Length)
    // A name beginning with the query comes before one with a word that does.
    let both = names "save"
    Assert.True(both |> List.findIndex ((=) "Save") < (both |> List.findIndex ((=) "Save all images")))

/// The popup's field: the popup's own tree is not the window's.
let private field (window: Window) =
    window.GetVisualDescendants().OfType<Primitives.Popup>()
    |> Seq.filter (fun p -> p.IsOpen && not (isNull p.Child))
    |> Seq.collect (fun p -> p.Child.GetVisualDescendants().OfType<TextBox>())
    |> Seq.tryFind (fun t -> t.Name = "find action")

let private pumpUntil (seconds: float) (what: string) (ready: unit -> bool) =
    // A shared runner is slower than a desk: three times the wait there.
    let seconds = if Environment.GetEnvironmentVariable "GITHUB_ACTIONS" = "true" then 3.0 * seconds else seconds
    let clock = Diagnostics.Stopwatch.StartNew()

    while not (ready ()) do
        if clock.Elapsed.TotalSeconds > seconds then
            failwith $"{what} did not happen within {seconds} s"

        Dispatcher.UIThread.RunJobs()
        Thread.Sleep 10

let private press (window: Window) (key: Key) (modifiers: RawInputModifiers) =
    window.KeyPress(key, modifiers, PhysicalKey.None, null)
    window.KeyRelease(key, modifiers, PhysicalKey.None, null)
    Dispatcher.UIThread.RunJobs()

let private enter (box: TextBox) (key: Key) =
    box.RaiseEvent(KeyEventArgs(RoutedEvent = InputElement.KeyDownEvent, Key = key))
    box.RaiseEvent(KeyEventArgs(RoutedEvent = InputElement.KeyUpEvent, Key = key))
    Dispatcher.UIThread.RunJobs()

/// In Tambour's keymap, F1 opens it; a match is done with Enter; one that cannot be done now says
/// so and stays; Escape closes it.
[<AvaloniaFact>]
let ``Find action opens, finds, does a command, and says when one cannot be done`` () =
    let window = new Shell.MainWindow("let x = 1\n")
    window.Show()
    Dispatcher.UIThread.RunJobs()
    let workspace = window.Workspaces.[0]
    press window Key.F1 RawInputModifiers.None
    let box = (field window).Value
    box.Text <- "full view"
    Dispatcher.UIThread.RunJobs()
    enter box Key.Enter
    Assert.True(workspace.Model.FullView, "Enter did not do the match")
    Assert.True((field window).IsNone, "the popup stayed open")

    press window Key.F1 RawInputModifiers.None
    let box = (field window).Value
    box.Text <- "export figure"
    Dispatcher.UIThread.RunJobs()
    enter box Key.Enter
    Assert.Equal("Export figure cannot be done now", workspace.Model.Status)
    Assert.True((field window).IsSome, "a command that cannot be done closed the popup")

    // Down chooses the next match; Escape closes.
    box.Text <- "tab"
    Dispatcher.UIThread.RunJobs()
    enter box Key.Down
    Assert.Equal(1, workspace.Model.FoundIndex)

    match Environment.GetEnvironmentVariable "TAMBOUR_CHECK_OUT" with
    | null
    | "" -> ()
    | dir ->
        use frame = window.CaptureRenderedFrame()
        frame.Save(IO.Path.Combine(dir, "find-action.png"), Avalonia.Media.Imaging.PngBitmapEncoderOptions.Default)

    enter box Key.Escape
    Assert.True((field window).IsNone, "Escape left the popup open")
    window.Close()

/// In PyCharm's keymap: Ctrl+Shift+A, and Shift tapped twice; Shift held and let go, then pressed,
/// does not open it.
[<AvaloniaFact>]
let ``in PyCharm's keymap Ctrl+Shift+A and a double Shift open Find action, a held Shift does not`` () =
    Preferences.Live.Current <- { Preferences.Live.Current with Keymap = Preferences.PyCharm }

    try
        let window = new Shell.MainWindow("let x = 1\n")
        window.Show()
        Dispatcher.UIThread.RunJobs()
        let workspace = window.Workspaces.[0]
        press window Key.A (RawInputModifiers.Control ||| RawInputModifiers.Shift)
        Assert.True(workspace.Model.Finding.IsSome, "Ctrl+Shift+A did not open Find action")
        workspace.Post Shell.FindClose
        Dispatcher.UIThread.RunJobs()

        press window Key.LeftShift RawInputModifiers.Shift
        press window Key.LeftShift RawInputModifiers.Shift
        Assert.True(workspace.Model.Finding.IsSome, "a double Shift did not open Find action")
        workspace.Post Shell.FindClose
        Dispatcher.UIThread.RunJobs()

        window.KeyPress(Key.LeftShift, RawInputModifiers.Shift, PhysicalKey.ShiftLeft, null)
        Thread.Sleep 500
        window.KeyRelease(Key.LeftShift, RawInputModifiers.None, PhysicalKey.ShiftLeft, null)
        press window Key.LeftShift RawInputModifiers.Shift
        Assert.True(workspace.Model.Finding.IsNone, "a held Shift counted as a tap")

        // A key between two Shifts is typing, not a double Shift.
        Thread.Sleep 500
        press window Key.LeftShift RawInputModifiers.Shift
        press window Key.A RawInputModifiers.Shift
        press window Key.LeftShift RawInputModifiers.Shift
        Assert.True(workspace.Model.Finding.IsNone, "Shift, a key and Shift opened Find action")
        window.Close()
    finally
        Preferences.Live.Current <- { Preferences.Live.Current with Keymap = Preferences.TambourKeys }

/// The figure's actions are commands too: before a run there is no figure to act on, and after one
/// Find action does them as the actions panel would, into the script.
[<AvaloniaFact>]
let ``Find action does a figure's action once there is a figure`` () =
    let script =
        "open Marey.UnitsOfMeasure\nlet t = Array.init 20 (fun i -> float i * 0.1<s>)\nlet fig = Chart.lineIn U.second U.metre t (t |> Array.map (fun t -> 1.0<m> * t / 1.0<s>))\n"

    let window = new Shell.MainWindow(script)
    window.Show()
    let workspace = window.Workspaces.[0]
    press window Key.F1 RawInputModifiers.None
    let box = (field window).Value
    box.Text <- "colorbar"
    Dispatcher.UIThread.RunJobs()
    enter box Key.Enter
    Assert.Equal("Colorbar below cannot be done now", workspace.Model.Status)
    enter box Key.Escape

    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    workspace.Post Shell.Run
    (try
        pumpUntil 60.0 "the actions" (fun () -> workspace.Model.Actions |> Array.exists (fun o -> o.Kind = "colorbar below" && o.Outcome <> "refused"))
     with e ->
        let m = workspace.Model
        let acts = String.Join(", ", m.Actions |> Array.map (fun o -> $"{o.Kind}={o.Outcome}"))
        failwith $"{e.Message}; figures {m.Figures.Length}; status {m.Status}; actions {acts}")
    press window Key.F1 RawInputModifiers.None
    let box = (field window).Value
    box.Text <- "colorbar"
    Dispatcher.UIThread.RunJobs()
    enter box Key.Enter
    pumpUntil 30.0 "the script written" (fun () -> workspace.Model.Script.Contains "|> Chart.withColorbarBelow")
    window.Close()
