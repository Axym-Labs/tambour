/// The window as a user meets it, with real workers behind it.
[<Xunit.Collection("workers")>]
module Tambour.Tests.ShellTests

open System
open System.Diagnostics
open System.IO
open System.Linq
open System.Threading
open Avalonia.Controls
open Avalonia.Headless
open Avalonia.Headless.XUnit
open Avalonia.Input
open Avalonia.Input.Platform
open Avalonia.LogicalTree
open Avalonia.Threading
open Avalonia.VisualTree
open Tambour
open Xunit

/// Runs the UI thread's work until `ready` holds, or fails after `seconds`.
let private pumpUntil (seconds: float) (what: string) (ready: unit -> bool) =
    // A shared runner is slower than a desk: three times the wait there.
    let seconds = if Environment.GetEnvironmentVariable "GITHUB_ACTIONS" = "true" then 3.0 * seconds else seconds
    let clock = Stopwatch.StartNew()

    while not (ready ()) do
        if clock.Elapsed.TotalSeconds > seconds then
            failwith $"{what} did not happen within {seconds} s"

        Dispatcher.UIThread.RunJobs()
        Thread.Sleep 10

let private save (window: Window) (name: string) =
    match Environment.GetEnvironmentVariable "TAMBOUR_CHECK_OUT" with
    | null
    | "" -> ()
    | dir ->
        use frame = window.CaptureRenderedFrame()
        frame.Save(Path.Combine(dir, name), Avalonia.Media.Imaging.PngBitmapEncoderOptions.Default)

[<AvaloniaFact>]
let ``the window runs its script on F5 and shows the figure with its control`` () =
    let window = new Shell.MainWindow()
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let pane = window.GetVisualDescendants().OfType<FigurePane>().Single()
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "a figure" (fun () -> not (isNull pane.Picture))
    pumpUntil 10.0 "the control" (fun () -> window.GetVisualDescendants().OfType<Slider>().Any())
    window.CaptureRenderedFrame().Dispose()
    save window "shell.png"
    let slider = window.GetVisualDescendants().OfType<Slider>().Single()
    Assert.Equal(50.0, slider.Value)

    // Moving the control redraws the figure.
    let before = pane.Picture
    slider.Value <- 80.0
    pumpUntil 30.0 "the figure redrawn" (fun () -> not (obj.ReferenceEquals(pane.Picture, before)))
    Assert.Equal(Some Vector, pane.PaintPath)

    // A column plotted under the wrong unit is underlined and listed as the language service
    // checks the text as typed.
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    let doc = editor.Editor.Document
    let at = editor.Text.IndexOf "U.metre t"
    doc.Replace(at, "U.metre".Length, "U.second")

    pumpUntil 30.0 "the editor's check" (fun () -> editor.Problems.Length > 0)

    pumpUntil 30.0 "the problem listed" (fun () ->
        window.GetVisualDescendants().OfType<TextBlock>().Any(fun t -> not (isNull t.Text) && t.Text.Contains "FS0001"))

    Assert.Contains(editor.Problems, fun d -> d.Code = "FS0001" && d.Message.Contains "float<m>")
    window.CaptureRenderedFrame().Dispose()
    save window "shell-problem.png"

    // A problem is copied with Ctrl+C on it, and every problem from its menu.
    let row =
        window.GetVisualDescendants().OfType<Button>()
        |> Seq.find (fun b -> b.GetVisualDescendants().OfType<TextBlock>().Any(fun t -> not (isNull t.Text) && t.Text.Contains "FS0001"))

    let clipboard () =
        let text = window.Clipboard.TryGetTextAsync()
        pumpUntil 5.0 "the clipboard" (fun () -> text.IsCompleted)
        text.Result

    row.Focus() |> ignore
    window.KeyPress(Key.C, RawInputModifiers.Control, PhysicalKey.C, "c")
    Dispatcher.UIThread.RunJobs()
    let copied = clipboard ()
    Assert.StartsWith($"{editor.Problems.[0].StartLine}:", copied)
    Assert.Contains("FS0001", copied)

    row.ContextMenu.Open row
    Dispatcher.UIThread.RunJobs()
    let all = row.ContextMenu.Items.OfType<MenuItem>() |> Seq.find (fun i -> string i.Header = "Copy all problems")
    all.RaiseEvent(Avalonia.Interactivity.RoutedEventArgs MenuItem.ClickEvent)
    Dispatcher.UIThread.RunJobs()
    let everything = clipboard ()

    for d in editor.Problems do
        Assert.Contains($"{d.StartLine}:{d.StartColumn + 1} {d.Severity} {d.Code}: ", everything)
    row.ContextMenu.Close()
    window.Close()

/// What the script met while it ran, here Marey refusing a ramp of no colours, is listed with
/// the script's problems as a runtime error at the line that called Marey, counted with the
/// errors, and gone once the script runs cleanly; the status bar only points to it.
[<AvaloniaFact>]
let ``a run's runtime error is listed with the problems at its line, until a clean run`` () =
    let script = "let a = 1\nlet ramp = Ramp.ofColors \"none\" ([]: Color list)\n"
    let window = new Shell.MainWindow(script)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)

    let texts () =
        window.GetVisualDescendants().OfType<TextBlock>() |> Seq.map (fun t -> t.Text) |> Seq.filter (fun t -> not (isNull t)) |> List.ofSeq

    let listed () = texts () |> List.filter (fun t -> t.Contains "runtime error")

    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "the runtime error listed" (fun () -> not (listed ()).IsEmpty)
    let row = Assert.Single(listed ())
    Assert.StartsWith("2 runtime error: ArgumentException: Marey: a ramp needs at least one colour.", row)
    Assert.Contains("the script threw at line 2: see Problems", texts ())
    Assert.Contains("1 error", texts ())
    Assert.DoesNotContain(texts (), fun t -> t.Contains "the script threw: Marey")
    window.CaptureRenderedFrame().Dispose()
    save window "shell-runtime.png"

    // Run cleanly, it is no longer listed.
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    editor.Editor.Document.Text <- "let a = 1\n"
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "the runtime error gone" (fun () -> (listed ()).IsEmpty)
    window.Close()

[<AvaloniaFact>]
let ``an action writes the script, and the figure is run again`` () =
    let script =
        "open Marey.UnitsOfMeasure\nlet t = Array.init 50 (fun i -> float i * 0.1<s>)\nlet fig = Chart.lineIn U.second U.metre t (t |> Array.map (fun t -> 1.0<m> * exp (-t / 2.0<s>))) // decay\n"

    let window = new Shell.MainWindow(script)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let pane = window.GetVisualDescendants().OfType<FigurePane>().Single()
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "a figure" (fun () -> not (isNull pane.Picture))

    // The labels open from the strip above the figure.
    let labels () = window.GetVisualDescendants().OfType<Button>().FirstOrDefault(fun b -> b.Name = "labels")
    pumpUntil 30.0 "the strip" (fun () -> not (isNull (labels ())))
    let labels = labels ()
    labels.Flyout.ShowAt labels
    Dispatcher.UIThread.RunJobs()

    let title () =
        match (labels.Flyout :?> Flyout).Content with
        | :? Control as c -> c.GetLogicalDescendants().OfType<TextBox>().FirstOrDefault(fun t -> t.PlaceholderText = "Title")
        | _ -> null

    pumpUntil 30.0 "the actions" (fun () -> not (isNull (title ())) && (title ()).IsEnabled)
    let more = window.GetVisualDescendants().OfType<Button>().Single(fun b -> b.Name = "more actions")
    let colourBy = more.ContextMenu.Items.OfType<MenuItem>().Single(fun m -> string m.Header = "_Colour by")
    Assert.False(colourBy.IsEnabled, "colour by is offered for a pipeline")
    Assert.Contains("plot { }", string (ToolTip.GetTip colourBy))

    // A field applies on Enter.
    let title = title ()
    title.Text <- "Decay"
    Dispatcher.UIThread.RunJobs()
    let before = pane.Picture
    title.Focus() |> ignore
    window.KeyPress(Key.Enter, RawInputModifiers.None, PhysicalKey.Enter, null)
    Dispatcher.UIThread.RunJobs()
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    (try
        pumpUntil 30.0 "the script written" (fun () -> editor.Text.Contains "Chart.withTitle \"Decay\"")
     with e ->
        let texts = window.GetVisualDescendants().OfType<TextBlock>() |> Seq.map (fun t -> t.Text) |> Seq.filter (fun t -> not (String.IsNullOrEmpty t)) |> Seq.truncate 12
        let shown = String.Join(" | ", texts)
        failwith $"{e.Message}; title box: {title.Text}; texts: {shown}")
    pumpUntil 30.0 "the figure run again" (fun () -> not (obj.ReferenceEquals(pane.Picture, before)))
    Assert.Contains("// decay", editor.Text)
    Assert.Contains("          |> Chart.withTitle \"Decay\"", editor.Text)
    Assert.True(window.GetVisualDescendants().OfType<TextBlock>().Any(fun t -> t.Text = "added Chart.withTitle"), "the action's note is not shown")
    window.CaptureRenderedFrame().Dispose()
    save window "shell-action.png"

    // The labels' fields closed, the script in front again.
    labels.Flyout.Hide()
    editor.Editor.TextArea.Focus() |> ignore
    Dispatcher.UIThread.RunJobs()

    // Typed text and the action are both the app's history: Ctrl+Z takes back the word, then the
    // action, and runs the figure again; Ctrl+Y does the action again.
    editor.Editor.CaretOffset <- editor.Text.Length
    editor.Editor.TextArea.PerformTextInput "// typed"
    let typed = editor.Text
    let titled = typed.Replace("// typed", "")
    window.KeyPress(Key.Z, RawInputModifiers.Control, PhysicalKey.Z, null)
    pumpUntil 10.0 "the word taken back" (fun () -> editor.Text = titled)
    let shown = pane.Picture
    window.KeyPress(Key.Z, RawInputModifiers.Control, PhysicalKey.Z, null)
    pumpUntil 10.0 "the action taken back" (fun () -> editor.Text = script)
    pumpUntil 30.0 "the figure run again" (fun () -> not (obj.ReferenceEquals(pane.Picture, shown)))
    window.KeyPress(Key.Y, RawInputModifiers.Control, PhysicalKey.Y, null)
    pumpUntil 10.0 "the action done again" (fun () -> editor.Text = titled)

    // A scale from the menu: asinh, which under Marey.UnitsOfMeasure is named in full so that its
    // width is a plain number, and the figure is run again with it.
    let yScale = more.ContextMenu.Items.OfType<MenuItem>().Single(fun m -> string m.Header = "_Y scale")
    let asinh = yScale.Items.OfType<MenuItem>().Single(fun m -> string m.Header = "_Asinh")
    pumpUntil 30.0 "asinh offered" (fun () -> asinh.IsEnabled)
    let titledPicture = pane.Picture
    asinh.RaiseEvent(Avalonia.Interactivity.RoutedEventArgs MenuItem.ClickEvent)
    pumpUntil 30.0 "the asinh written" (fun () -> editor.Text.Contains "          |> Marey.Chart.withYAsinh 1.0")
    pumpUntil 30.0 "the figure run with it" (fun () -> not (obj.ReferenceEquals(pane.Picture, titledPicture)))
    Assert.Contains(yScale.Items.OfType<MenuItem>(), fun m -> string m.Header = "Lo_git")
    window.Close()

/// Every leaf of a menu, and its parents' leaves.
let rec private leaves (items: Collections.IEnumerable) : MenuItem list =
    [ for item in items do
          match item with
          | :? MenuItem as m when m.ItemCount > 0 -> yield! leaves m.Items
          | :? MenuItem as m -> m
          | _ -> () ]

/// Gate 14 (b): every command is in its menu with its shortcut, and every key of it takes that
/// command, and no other: the menus and the keys are made from one table, which this walks from
/// the menus' side. A key and its menu entry then do the same, shown for the bottom panel.
[<AvaloniaFact>]
let ``every command is in a menu with its shortcut, and its keys do what the entry does`` () =
    // In both keymaps: each key takes its command and no other.
    for keymap in [ Preferences.PyCharm; Preferences.TambourKeys ] do
        Preferences.Live.Current <- { Preferences.Live.Current with Keymap = keymap }
        let window = new Shell.MainWindow("let x = 1\n")
        window.Show()
        Dispatcher.UIThread.RunJobs()
        let menu = window.GetVisualDescendants().OfType<Menu>().Single()
        let shown = leaves menu.Items

        for c in Shell.commands do
            match shown |> List.tryFind (fun m -> string m.Header = c.Header) with
            | None -> failwith $"{c.Header} is in no menu"
            | Some item ->
                Assert.Equal(Shell.keymapKeys keymap c |> List.tryHead |> Option.toObj, item.InputGesture)

                for g in Shell.keymapKeys keymap c do
                    Assert.Equal(Some c.Header, Shell.commandFor g.Key g.KeyModifiers |> Option.map (fun c -> c.Header))

        let keys = Shell.commands |> List.collect (Shell.keymapKeys keymap) |> List.map string
        Assert.Equal<string list>(List.distinct keys, keys)
        window.Close()

    Preferences.Live.Current <- { Preferences.Live.Current with Keymap = Preferences.TambourKeys }
    let window = new Shell.MainWindow("let x = 1\n")
    window.Show()
    Dispatcher.UIThread.RunJobs()
    let menu = window.GetVisualDescendants().OfType<Menu>().Single()
    let shown = leaves menu.Items

    let bottom () =
        window.GetVisualDescendants().OfType<TabControl>().Single(fun t -> t.Items.OfType<TabItem>().Any(fun i -> string i.Header = "Output"))

    Assert.True((bottom ()).IsVisible)
    window.KeyPress(Key.J, RawInputModifiers.Control, PhysicalKey.J, "j")
    Dispatcher.UIThread.RunJobs()
    Assert.False((bottom ()).IsVisible, "Ctrl+J left the bottom panel open")
    let entry = shown |> List.find (fun m -> string m.Header = "_Bottom panel")
    entry.RaiseEvent(Avalonia.Interactivity.RoutedEventArgs MenuItem.ClickEvent)
    Dispatcher.UIThread.RunJobs()
    Assert.True((bottom ()).IsVisible, "its menu entry left the bottom panel closed")
    window.Close()

/// PyCharm's keymap, the app's default: Shift+F10 runs and F5 does not; the tool windows' numbers
/// show the output and the problems; Ctrl+J is PyCharm's and leaves the panel alone.
[<AvaloniaFact>]
let ``in PyCharm's keymap, PyCharm's keys run the script and show the tool windows`` () =
    Preferences.Live.Current <- { Preferences.Live.Current with Keymap = Preferences.PyCharm }

    try
        let window = new Shell.MainWindow()
        window.Show()
        pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
        let pane = window.GetVisualDescendants().OfType<FigurePane>().Single()
        window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
        Dispatcher.UIThread.RunJobs()
        Assert.False(window.Workspaces.[0].Model.Running, "F5 ran the script in PyCharm's keymap")
        window.KeyPress(Key.F10, RawInputModifiers.Shift, PhysicalKey.F10, null)
        pumpUntil 30.0 "a figure" (fun () -> not (isNull pane.Picture))

        let bottom () =
            window.GetVisualDescendants().OfType<TabControl>().Single(fun t -> t.Items.OfType<TabItem>().Any(fun i -> string i.Header = "Output"))

        window.KeyPress(Key.D4, RawInputModifiers.Alt, PhysicalKey.Digit4, null)
        Dispatcher.UIThread.RunJobs()
        Assert.Equal(1, (bottom ()).SelectedIndex)
        window.KeyPress(Key.D6, RawInputModifiers.Alt, PhysicalKey.Digit6, null)
        Dispatcher.UIThread.RunJobs()
        Assert.Equal(0, (bottom ()).SelectedIndex)
        window.KeyPress(Key.J, RawInputModifiers.Control, PhysicalKey.J, "j")
        Dispatcher.UIThread.RunJobs()
        Assert.True((bottom ()).IsVisible, "Ctrl+J hid the panel in PyCharm's keymap")

        let tips = window.GetVisualDescendants().OfType<Control>() |> Seq.map (fun c -> string (ToolTip.GetTip c)) |> List.ofSeq
        Assert.Contains("Full view (Ctrl+Shift+F12)", tips)

        // As PyCharm's tool windows: Alt+4 on the output shown hides the panel, and its stripe's
        // button shows it again; the toolbar runs and stops, finds actions and opens the
        // preferences, and exports nothing.
        window.KeyPress(Key.D4, RawInputModifiers.Alt, PhysicalKey.Digit4, null)
        Dispatcher.UIThread.RunJobs()
        window.KeyPress(Key.D4, RawInputModifiers.Alt, PhysicalKey.Digit4, null)
        Dispatcher.UIThread.RunJobs()
        Assert.False((bottom ()).IsVisible, "Alt+4 on the output shown left the panel open")
        let stripe = window.GetVisualDescendants().OfType<Button>().First(fun b -> string (ToolTip.GetTip b) = "Output (Alt+4)")
        stripe.RaiseEvent(Avalonia.Interactivity.RoutedEventArgs Button.ClickEvent)
        Dispatcher.UIThread.RunJobs()
        Assert.True((bottom ()).IsVisible && (bottom ()).SelectedIndex = 1, "the stripe's Output did not show the output")

        for tip in [ "Run (Shift+F10)"; "Cancel (Ctrl+F2)"; "Find action (Ctrl+Shift+A)"; "Preferences (Ctrl+Alt+S)"; "Problems (Alt+6)"; "Figure list" ] do
            Assert.Contains(tip, tips)

        Assert.DoesNotContain(tips, fun t -> t.StartsWith "Export")

        match Environment.GetEnvironmentVariable "TAMBOUR_CHECK_OUT" with
        | null
        | "" -> ()
        | dir ->
            let theme = App.Theme

            for name, t in [ "pycharm-layout.png", Preferences.Light; "pycharm-layout-dark.png", Preferences.Dark ] do
                App.Choose t
                Dispatcher.UIThread.RunJobs()
                window.CaptureRenderedFrame().Dispose()
                use frame = window.CaptureRenderedFrame()
                frame.Save(IO.Path.Combine(dir, name), Avalonia.Media.Imaging.PngBitmapEncoderOptions.Default)

            App.Choose theme

        window.Close()
    finally
        Preferences.Live.Current <- { Preferences.Live.Current with Keymap = Preferences.TambourKeys }

/// PyCharm's main menu: one ☰ holding the menus, Alt and a menu's letter opening that menu; the
/// menus as a bar again from View; and the breadcrumb in the status bar.
[<AvaloniaFact>]
let ``the menus sit behind ☰, open by their letters, and become a bar from View`` () =
    let window = new Shell.MainWindow("open Marey.UnitsOfMeasure\nlet fig = Chart.lineIn U.second U.metre [| 0.0<s>; 1.0<s> |] [| 0.0<m>; 1.0<m> |]\n")
    window.Show()
    Dispatcher.UIThread.RunJobs()
    let menu () = window.GetVisualDescendants().OfType<Menu>().Single()
    let top () = (menu ()).Items.OfType<MenuItem>() |> List.ofSeq
    Assert.Equal<string list>([ "main menu" ], top () |> List.map (fun m -> m.Name))
    let main = (top ()).Head
    Assert.Equal<string list>(Shell.menus, main.Items.OfType<MenuItem>() |> Seq.map (fun m -> string m.Header) |> List.ofSeq)
    Assert.Equal(Some "F_igure", Shell.menuWithLetter Key.I)
    Assert.Equal(Some "_File", Shell.menuWithLetter Key.F)
    Assert.Equal<string list>(List.distinct (Shell.menus |> List.map (fun n -> n.[n.IndexOf '_' + 1 ..].Substring(0, 1).ToUpperInvariant())), Shell.menus |> List.map (fun n -> n.[n.IndexOf '_' + 1 ..].Substring(0, 1).ToUpperInvariant()))

    window.KeyPress(Key.I, RawInputModifiers.Alt, PhysicalKey.I, "i")
    Dispatcher.UIThread.RunJobs()
    Assert.True(main.IsSubMenuOpen, "Alt+I did not open the main menu")
    let figure = main.Items.OfType<MenuItem>().Single(fun m -> string m.Header = "F_igure")
    Assert.True(figure.IsSubMenuOpen, "Alt+I did not open the Figure menu")
    main.Close()
    Dispatcher.UIThread.RunJobs()

    // The breadcrumb: the script, then the figure once a run binds it.
    let crumbs () = window.GetVisualDescendants().OfType<TextBlock>() |> Seq.map (fun t -> t.Text) |> List.ofSeq
    Assert.Contains("untitled", crumbs ())
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "the figure in the breadcrumb" (fun () -> Shell.breadcrumb window.Workspaces.[0].Model = [ "untitled"; "fig" ])
    Dispatcher.UIThread.RunJobs()
    Assert.Contains("fig", crumbs ())

    // As a bar, from View: the menus at the top, by their letters as before.
    window.Workspaces.[0].Post Shell.ToggleMenuBar
    Dispatcher.UIThread.RunJobs()
    Assert.Equal<string list>(Shell.menus, top () |> List.map (fun m -> string m.Header))
    window.Workspaces.[0].Post Shell.ToggleMenuBar
    Dispatcher.UIThread.RunJobs()
    window.Close()

/// A Marey call short of its witnesses offers its fix on Ctrl+., in its tooltip and its menu; the
/// fix is one entry of the history, undone to the byte and done again.
[<AvaloniaFact>]
let ``a call short of its witnesses is fixed from its menu, and undone to the byte`` () =
    let script =
        "open Marey.UnitsOfMeasure\nlet t = [| 0.0<s>; 1.0<s>; 2.0<s> |]\nlet x = [| 0.0<m>; 2.0<m>; 3.0<m> |]\nlet figure = Chart.lineIn t x // drawn\n"

    let window = new Shell.MainWindow(script)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    pumpUntil 30.0 "the finding" (fun () -> editor.Findings |> Array.exists (fun f -> f.Code = "MAREY001"))

    let call = script.IndexOf "lineIn"
    editor.HoverAt call
    Dispatcher.UIThread.RunJobs()
    Assert.Contains("MAREY001: ", editor.TipText)
    Assert.Contains("Ctrl+. to fix: Insert U.second U.metre", editor.TipText)

    editor.Editor.CaretOffset <- call
    editor.Editor.TextArea.Focus() |> ignore
    window.KeyPress(Key.OemPeriod, RawInputModifiers.Control, PhysicalKey.Period, null)
    Dispatcher.UIThread.RunJobs()
    Assert.NotNull editor.FixMenu
    let item = editor.FixMenu.Items.OfType<MenuItem>() |> Seq.exactlyOne
    Assert.Equal("Insert U.second U.metre", string item.Header)
    item.RaiseEvent(Avalonia.Interactivity.RoutedEventArgs MenuItem.ClickEvent)
    editor.FixMenu.Close()
    Dispatcher.UIThread.RunJobs()
    Assert.Null editor.FixMenu

    let fixedScript = script.Replace("Chart.lineIn t x", "Chart.lineIn U.second U.metre t x")
    Assert.Equal(fixedScript, editor.Text)
    pumpUntil 5.0 "the fix's note" (fun () -> window.GetVisualDescendants().OfType<TextBlock>().Any(fun t -> t.Text = "Insert U.second U.metre"))

    pumpUntil 30.0 "the check of the fixed script" (fun () ->
        editor.Findings.Length = 0 && editor.Problems |> Array.forall (fun d -> d.Severity <> "error"))

    // Not offered again once there is nothing to fix.
    Assert.False(editor.OfferFixes call)

    window.KeyPress(Key.Z, RawInputModifiers.Control, PhysicalKey.Z, "z")
    pumpUntil 5.0 "the undo" (fun () -> editor.Text = script)
    window.KeyPress(Key.Y, RawInputModifiers.Control, PhysicalKey.Y, "y")
    pumpUntil 5.0 "the redo" (fun () -> editor.Text = fixedScript)
    window.KeyPress(Key.Z, RawInputModifiers.Control, PhysicalKey.Z, "z")
    pumpUntil 5.0 "the undo again" (fun () -> editor.Text = script)
    window.Close()

/// The editor's keys are the window's commands: Show fixes takes the key the preferences give it,
/// its tooltip names that key, and with none the tooltip names the right button.
[<AvaloniaFact>]
let ``the fixes' key is the one the preferences give it, and the tooltip says so`` () =
    let script =
        "open Marey.UnitsOfMeasure\nlet t = [| 0.0<s>; 1.0<s>; 2.0<s> |]\nlet x = [| 0.0<m>; 2.0<m>; 3.0<m> |]\nlet figure = Chart.lineIn t x\n"

    let before = Preferences.Live.Current
    let window = new Shell.MainWindow(script)

    try
        window.Show()
        pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
        let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
        pumpUntil 30.0 "the finding" (fun () -> editor.Findings |> Array.exists (fun f -> f.Code = "MAREY001"))
        Preferences.Live.Set { before with Keys = before.Keys.Add("Show _fixes", "Ctrl+Alt+F") }
        Dispatcher.UIThread.RunJobs()

        let call = script.IndexOf "lineIn"
        editor.HoverAt call
        Dispatcher.UIThread.RunJobs()
        Assert.Contains("Ctrl+Alt+F to fix: Insert U.second U.metre", editor.TipText)

        editor.Editor.CaretOffset <- call
        editor.Editor.TextArea.Focus() |> ignore
        window.KeyPress(Key.OemPeriod, RawInputModifiers.Control, PhysicalKey.Period, null)
        Dispatcher.UIThread.RunJobs()
        Assert.Null editor.FixMenu
        window.KeyPress(Key.F, RawInputModifiers.Control ||| RawInputModifiers.Alt, PhysicalKey.F, null)
        Dispatcher.UIThread.RunJobs()
        Assert.NotNull editor.FixMenu
        editor.FixMenu.Close()
        Dispatcher.UIThread.RunJobs()

        // With no key, the right button.
        Preferences.Live.Set { before with Keys = before.Keys.Add("Show _fixes", "") }
        Dispatcher.UIThread.RunJobs()
        editor.HoverAt call
        Dispatcher.UIThread.RunJobs()
        Assert.Contains("Right-click to fix: Insert U.second U.metre", editor.TipText)

        // Ctrl+Space, a command now too, completes where the editor has the focus.
        editor.Editor.CaretOffset <- editor.Text.Length
        editor.Editor.TextArea.Focus() |> ignore
        editor.Editor.TextArea.PerformTextInput "let n = t.Len"
        window.KeyPress(Key.Space, RawInputModifiers.Control, PhysicalKey.Space, null)
        pumpUntil 30.0 "the completion list" (fun () -> editor.Completions |> Array.contains "Length")
    finally
        Preferences.Live.Set before
        window.Close()

/// Ctrl+click on a library's name opens its source read-only in a tab above the script, at the
/// line it is defined on; F12 goes to the script's own bindings, Alt+Left comes back, and a name
/// with no source carried says so.
[<AvaloniaFact>]
let ``go to definition opens a library's source above the script, and comes back`` () =
    let script = "let xs = List.map string [ 1; 2 ]\nlet ys = xs\nlet m = System.Math.Max(1.0, 2.0)\nlet unit = U.second\n"
    let window = new Shell.MainWindow(script)
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    pumpUntil 30.0 "the first check" (fun () -> editor.Classified.Length > 0)

    let pointAt (offset: int) =
        let view = editor.Editor.TextArea.TextView
        let location = editor.Editor.Document.GetLocation offset

        let p =
            view.GetVisualPosition(AvaloniaEdit.TextViewPosition(location), AvaloniaEdit.Rendering.VisualYPosition.LineMiddle)
            - view.ScrollOffset

        (Avalonia.VisualExtensions.TranslatePoint(view, p + Avalonia.Point(2.0, 0.0), window)).Value

    // With Ctrl held the name under the pointer is underlined, and a click goes to it.
    let map = script.IndexOf "map"
    window.MouseMove(pointAt map, RawInputModifiers.Control)
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(Some(map, map + 3), editor.Link)
    window.MouseDown(pointAt map, MouseButton.Left, RawInputModifiers.Control)
    window.MouseUp(pointAt map, MouseButton.Left, RawInputModifiers.Control)

    let source () =
        window.GetVisualDescendants().OfType<ScriptEditor>() |> Seq.tryFind (fun e -> e.ReadOnly && e.IsEffectivelyVisible)

    pumpUntil 30.0 "the source's tab" (fun () -> (source ()).IsSome)
    let shown = (source ()).Value
    Assert.Contains("val map:", shown.Text)
    let line = shown.Editor.Document.GetLineByOffset shown.Editor.CaretOffset
    Assert.Contains("map", shown.Editor.Document.GetText line)
    let view = shown.Editor.TextArea.TextView

    pumpUntil 5.0 "map's line in view" (fun () ->
        view.VisualLinesValid && view.VisualLines |> Seq.exists (fun v -> v.FirstDocumentLine.LineNumber = line.LineNumber))
    Assert.False(editor.IsEffectivelyVisible, "the script's editor stayed in view")
    Assert.True(window.GetVisualDescendants().OfType<TextBlock>().Any(fun t -> t.Text = "list.fsi"), "no tab names list.fsi")
    save window "definition-source.png"

    // Alt+Left comes back to the script, where the click was.
    window.KeyPress(Key.Left, RawInputModifiers.Alt, PhysicalKey.ArrowLeft, null)
    Dispatcher.UIThread.RunJobs()
    Assert.True(editor.IsEffectivelyVisible, "Alt+Left left the source in view")

    // F12 on a binding of the script's moves the caret to it.
    editor.Editor.CaretOffset <- script.IndexOf "xs\nlet m"
    editor.Editor.TextArea.Focus() |> ignore
    window.KeyPress(Key.F12, RawInputModifiers.None, PhysicalKey.F12, null)
    pumpUntil 30.0 "the caret at xs" (fun () -> editor.Editor.CaretOffset = script.IndexOf "xs")

    // .NET's own names have no source here: the status bar says so.
    editor.Editor.CaretOffset <- script.IndexOf "Max"
    window.KeyPress(Key.F12, RawInputModifiers.None, PhysicalKey.F12, null)

    pumpUntil 30.0 "the note on Max" (fun () ->
        window.GetVisualDescendants().OfType<TextBlock>().Any(fun t -> not (isNull t.Text) && t.Text.StartsWith "no source for System.Math.Max"))

    // Closing the source's tab takes the tabs away with it.
    window.GetVisualDescendants().OfType<TextBlock>().First(fun t -> t.Text = "list.fsi").FindAncestorOfType<Button>().RaiseEvent(Avalonia.Interactivity.RoutedEventArgs Button.ClickEvent)
    Dispatcher.UIThread.RunJobs()
    let close = window.GetVisualDescendants().OfType<Button>().Single(fun b -> string (ToolTip.GetTip b) = "Close this source")
    close.RaiseEvent(Avalonia.Interactivity.RoutedEventArgs Button.ClickEvent)
    Dispatcher.UIThread.RunJobs()
    Assert.True((source ()).IsNone)
    Assert.True(editor.IsEffectivelyVisible)

    // Marey's source is checked in its own project: drawn in the compiler's colours as the
    // script is, and F12 in it goes on.
    editor.Editor.CaretOffset <- script.IndexOf "second"
    editor.Editor.TextArea.Focus() |> ignore
    window.KeyPress(Key.F12, RawInputModifiers.None, PhysicalKey.F12, null)
    pumpUntil 30.0 "Marey's source" (fun () -> (source ()).IsSome)
    let marey = (source ()).Value
    Assert.StartsWith("marey/src/", marey.Path)
    pumpUntil 60.0 "Marey's source in the compiler's colours" (fun () -> marey.Classified.Length > 0)
    window.Close()

/// The variables tab lists the run's values; a click on one goes to where the script binds it.
[<AvaloniaFact>]
let ``the variables tab lists the run's values and goes to their bindings`` () =
    let script =
        "open Marey.UnitsOfMeasure\nlet g = 9.81<m/s^2>\nlet t = Array.init 50 (fun i -> float i * 0.1<s>)\nlet fig = Chart.lineIn U.second U.metre t (t |> Array.map (fun t -> 0.5 * g * t * t))\n"

    let window = new Shell.MainWindow(script)
    window.Width <- 1280.0
    window.Height <- 800.0
    window.Show()
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let w = window.Workspaces.[0]
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 30.0 "the run's values" (fun () -> w.Model.Variables.Length = 3)
    window.Post(Shell.ShowBottom 2)
    let row name () =
        window.GetVisualDescendants().OfType<Button>() |> Seq.tryFind (fun b -> b.Name = "variable " + name && b.IsEffectivelyVisible)

    pumpUntil 5.0 "the tab's rows" (fun () -> window.CaptureRenderedFrame().Dispose(); (row "t" ()).IsSome)
    Assert.True(window.GetVisualDescendants().OfType<TextBlock>().Any(fun t -> t.Text = "float<m/s ^ 2>"))
    save window "variables.png"

    (row "t" ()).Value.RaiseEvent(Avalonia.Interactivity.RoutedEventArgs Button.ClickEvent)
    Dispatcher.UIThread.RunJobs()

    match w.Model.GoTo with
    | Some(_, line, column) -> Assert.Equal((3, 4), (line, column))
    | None -> failwith "no place to go to"

    window.Close()

/// A value another library shows, through RichDisplay: the variables tab offers it, and it takes
/// the figure's place until the live figure is asked for again.
[<AvaloniaFact>]
let ``a value its library draws is shown on the figure's side from the variables tab`` () =
    let fixture = Path.Combine(AppContext.BaseDirectory, "Tambour.DisplayFixture.dll").Replace("\\", "/")

    let script =
        $"#r \"{fixture}\"\n"
        + "open Marey.UnitsOfMeasure\n"
        + "open Tambour.DisplayFixture\n"
        + "let gauge = Gauge 0.6\n"
        + "let palette = { Colours = [| \"#1b9e77\"; \"#d95f02\"; \"#7570b3\" |] }\n"
        + "let runs: Tambour.Data.Table = { Name = \"runs\"; Columns = [ { Name = \"t\"; Unit = \"s\"; Values = Tambour.Data.Floats [| 0.0; 0.5 |]; Uncertainty = None } ] }\n"
        + "let t = Array.init 50 (fun i -> float i * 0.1<s>)\n"
        + "let fig = Chart.lineIn U.second U.metre t (t |> Array.map (fun t -> 0.5 * 9.81<m/s^2> * t * t))\n"

    let window = new Shell.MainWindow(script)
    window.Width <- 1280.0
    window.Height <- 800.0
    window.Show()
    let editor = window.GetVisualDescendants().OfType<ScriptEditor>().Single()
    let mutable checkedOnce = false
    editor.ProblemsChanged.Add(fun _ -> checkedOnce <- true)
    pumpUntil 60.0 "the workers' start" (fun () -> window.Started.IsCompleted)
    let w = window.Workspaces.[0]
    window.KeyPress(Key.F5, RawInputModifiers.None, PhysicalKey.F5, null)
    pumpUntil 60.0 "the run's displays" (fun () -> w.Model.Displays.Length = 3)
    Assert.Equal<string list>([ "gauge"; "palette"; "runs" ], w.Model.Displays |> Array.map (fun d -> d.Name) |> List.ofArray)
    window.Post(Shell.ShowBottom 2)

    let eye name () =
        window.GetVisualDescendants().OfType<Button>()
        |> Seq.tryFind (fun b -> string (ToolTip.GetTip b) = $"Show {name} as its library draws it" && b.IsEffectivelyVisible)

    pumpUntil 5.0 "the eye on a row" (fun () -> window.CaptureRenderedFrame().Dispose(); (eye "palette" ()).IsSome)
    // Only values a library shows have one: not the figure, not a plain array.
    Assert.True((eye "t" ()).IsNone)
    Assert.True((eye "fig" ()).IsNone)

    let pane = window.GetVisualDescendants().OfType<FigurePane>().Single()
    (eye "palette" ()).Value.RaiseEvent(Avalonia.Interactivity.RoutedEventArgs Button.ClickEvent)
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(Some "palette", w.Model.Displaying)

    let shown () =
        window.GetVisualDescendants().OfType<Image>() |> Seq.tryFind (fun i -> i.Name = "value display" && i.IsEffectivelyVisible)

    pumpUntil 5.0 "the value's picture" (fun () -> window.CaptureRenderedFrame().Dispose(); (shown ()).IsSome)
    Assert.False(pane.IsEffectivelyVisible)
    Assert.True(window.GetVisualDescendants().OfType<TextBlock>().Any(fun t -> t.Text = "palette : Swatch, as its library shows it"))
    // The language service has RichDisplay as the worker does: a library's type that implements it checks.
    pumpUntil 60.0 "the editor's check" (fun () -> checkedOnce)
    Assert.Empty(editor.Problems |> Array.filter (fun d -> d.Severity = "error"))
    save window "value-svg.png"

    // A table, which takes no HTML here yet, shows as its text.
    window.Post(Shell.ShowValue "runs")
    pumpUntil 5.0 "the table's text" (fun () ->
        window.CaptureRenderedFrame().Dispose()
        window.GetVisualDescendants().OfType<TextBox>().Any(fun t -> t.Name = "value display" && t.IsEffectivelyVisible && t.Text.StartsWith "runs: 1 column, 2 rows"))
    save window "value-text.png"

    // Escape goes back to the live figure.
    window.KeyPress(Key.Escape, RawInputModifiers.None, PhysicalKey.Escape, null)
    Dispatcher.UIThread.RunJobs()
    Assert.Equal(None, w.Model.Displaying)
    window.CaptureRenderedFrame().Dispose()
    Assert.True(pane.IsEffectivelyVisible)
    window.Close()
