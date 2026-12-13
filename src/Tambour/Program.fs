module Tambour.Program

open System.Runtime.CompilerServices
open Avalonia
open Avalonia.Controls

let private usage = "usage: tambour [<script or folder> | --run <bundle or folder> [--script <name.fsx>] [--out <dir>] [--format png,pdf,svg] [--size <w>x<h>] [--update-thumbnail] | --self-check | --check-pane [--scaling <s>] | --check-analysis-latency <script> | --check-package | --check-scaling | --register | --thumbnail <bundle> <png> [<size>] | --worker <socket> <app pid> | --analysis <socket> <app pid>]"

/// What `--help` says: the usage, and what each flag does.
let private help =
    String.concat
        "\n"
        [ usage
          ""
          "  <script or folder>             open a script, a workspace's folder or a .tambour file in the window"
          "  --run <bundle or folder>       run a workspace's script without the window: its tables loaded as the app"
          "                                 loads them, what it prints to stdout, each figure it binds written to"
          "                                 <out>/<binding>.<format>; diagnostics on stderr, exit 1 if it fails"
          "      --script <name.fsx>        the script to run (default: the one the workspace has in front)"
          "      --out <dir>                where the figures go (default: the current directory)"
          "      --format png,pdf,svg       the formats each figure is written in (default: png)"
          "      --size <w>x<h>             the size figures are laid out at, in px (default: 800x500)"
          "      --update-thumbnail         make the .tambour's thumbnail the script's first figure, writing the file"
          "                                 as a save in the app does (refused while a Tambour has it open); without"
          "                                 it the .tambour is only read"
          "  --self-check                   check that the app starts and draws"
          "  --check-pane [--scaling <s>]   check the figure pane's drawing"
          "  --check-analysis-latency <script>"
          "                                 a startup-timing self-check of the language service: how soon it reports"
          "                                 the first error of a script meant to have one; it does not check an"
          "                                 analysis (--check-analysis is the old name)"
          "  --check-package                check an installed package's files"
          "  --check-scaling                report each screen's scaling"
          "  --register                     write the desktop entry, icon and file type"
          "  --thumbnail <bundle> <png> [<size>]"
          "                                 write a bundle's thumbnail, for a file manager"
          "  --worker, --analysis           the app's own processes, which it starts" ]

// Each role is its own method, kept out of `main`, so that starting one loads only what that role
// touches: .NET loads an assembly when a method that names it is compiled, and the worker never
// names Avalonia.

[<MethodImpl(MethodImplOptions.NoInlining)>]
let private window (path: string option) =
    let settings = Paths.configDirectory ()
    App.SettingsDirectory <- settings
    let preferences = Preferences.read settings
    App.Theme <- preferences.Theme
    Preferences.Live.Current <- preferences

    // The app's desktop entry, icon and file type: a Wayland shell shows its windows by them, and a
    // file manager opens a .tambour with it. Written as the window is made, once the app's assets
    // can be read.
    let entry () =
        if System.OperatingSystem.IsLinux() then
            use stream = Platform.AssetLoader.Open(System.Uri "avares://tambour/Assets/tambour.png")
            use bytes = new System.IO.MemoryStream()
            stream.CopyTo bytes
            let icon = bytes.ToArray()

            System.Threading.Tasks.Task.Run(fun () ->
                try
                    Association.linux (Association.dataDirectory ()) (Association.executable ()) icon true |> ignore
                with _ ->
                    ())
            |> ignore

    App.MainWindow <-
        fun () ->
            (try entry () with _ -> ())
            Shell.MainWindow.Start path :> Window

    // Each screen's scaling, which Avalonia under XWayland cannot find out for itself.
    Scaling.apply () |> ignore
    App.builder().StartWithClassicDesktopLifetime [||]

[<MethodImpl(MethodImplOptions.NoInlining)>]
let private selfCheck () = SelfCheck.run ()

[<MethodImpl(MethodImplOptions.NoInlining)>]
let private checkPane (scaling: float option) = PaneCheck.run scaling

[<MethodImpl(MethodImplOptions.NoInlining)>]
let private worker (socket: string) (app: int) = Worker.run socket app

[<MethodImpl(MethodImplOptions.NoInlining)>]
let private checkPackage () = PackageCheck.run ()

[<MethodImpl(MethodImplOptions.NoInlining)>]
let private checkScaling () = Scaling.check ()

/// A bundle's figure for a file manager's thumbnailer: written as a PNG at most `size` px on its
/// longer side; 1 where the bundle keeps none.
[<MethodImpl(MethodImplOptions.NoInlining)>]
let private thumbnail (bundle: string) (out: string) (size: int option) =
    match Bundle.thumbnail bundle with
    | None -> 1
    | Some png ->
        use image = SkiaSharp.SKBitmap.Decode png
        let longer = max image.Width image.Height

        match size with
        | Some s when s > 0 && s < longer ->
            let scale = float s / float longer
            let info = SkiaSharp.SKImageInfo(max 1 (int (float image.Width * scale)), max 1 (int (float image.Height * scale)))
            use smaller = image.Resize(info, SkiaSharp.SKSamplingOptions(SkiaSharp.SKCubicResampler.Mitchell))
            use data = smaller.Encode(SkiaSharp.SKEncodedImageFormat.Png, 100)
            System.IO.File.WriteAllBytes(out, data.ToArray())
        | _ -> System.IO.File.WriteAllBytes(out, png)

        0

/// The desktop entry, icon and file type written now, without the window a start writes them from:
/// for an install that has not been started yet, whose app menu has no Tambour until it is. On
/// Windows what Preferences → *Open .tambour files with Tambour* does. 0 where written.
[<MethodImpl(MethodImplOptions.NoInlining)>]
let private register () =
    match Association.register (Association.icon ()) with
    | Ok what ->
        printfn "%s" what

        if System.OperatingSystem.IsLinux() then
            let entry = System.IO.Path.Combine(Association.dataDirectory (), "applications", "tambour.desktop")
            printfn "Tambour is in the app menu, from %s, starting %s." entry (Association.executable ())

        0
    | Error why ->
        eprintfn "tambour --register: %s" why
        1

[<MethodImpl(MethodImplOptions.NoInlining)>]
let private checkAnalysis (script: string) = AnalysisCheck.run script

[<MethodImpl(MethodImplOptions.NoInlining)>]
let private run (args: string list) =
    match Headless.parse args with
    | Ok options -> Headless.run options
    | Error why ->
        eprintfn "tambour --run: %s" why
        eprintfn "%s" usage
        2

[<MethodImpl(MethodImplOptions.NoInlining)>]
let private analysis (socket: string) (app: int) = Analysis.run socket app

[<System.Runtime.InteropServices.DllImport("kernel32.dll")>]
extern bool AttachConsole(int processId)

[<System.Runtime.InteropServices.DllImport("kernel32.dll")>]
extern nativeint GetStdHandle(int which)

/// On Windows tambour.exe is a windowed program, so Explorer opens no console beside the app, and
/// one started from a terminal has none either. A flag's output goes to the terminal it was started
/// from; output already sent elsewhere stays there, which also keeps a worker's pipes its own.
let private console () =
    if System.OperatingSystem.IsWindows() then
        let missing which =
            let handle = GetStdHandle which
            handle = 0n || handle = -1n

        if missing -11 || missing -12 then AttachConsole -1 |> ignore

[<EntryPoint>]
let main argv =
    if argv.Length > 0 && argv[0].StartsWith "-" then console ()

    match argv with
    | [||] -> window None
    | [| path |] when not (path.StartsWith "-") -> window (Some path)
    | [| "--self-check" |] -> selfCheck ()
    | args when args.[0] = "--run" -> run (List.ofArray args.[1..])
    | [| "--check-pane" |] -> checkPane None
    | [| ("--check-analysis-latency" | "--check-analysis"); script |] -> checkAnalysis script
    | [| "--check-package" |] -> checkPackage ()
    | [| "--check-scaling" |] -> checkScaling ()
    | [| "--register" |] -> register ()
    | [| "--thumbnail"; bundle; out |] -> thumbnail bundle out None
    | [| "--thumbnail"; bundle; out; size |] when fst (System.Int32.TryParse size) -> thumbnail bundle out (Some(int size))
    | [| "--check-pane"; "--scaling"; s |] when fst (System.Double.TryParse(s, System.Globalization.CultureInfo.InvariantCulture)) ->
        checkPane (Some(System.Double.Parse(s, System.Globalization.CultureInfo.InvariantCulture)))
    | [| "--worker"; socket; app |] when fst (System.Int32.TryParse app) -> worker socket (int app)
    | [| "--analysis"; socket; app |] when fst (System.Int32.TryParse app) -> analysis socket (int app)
    | [| "--help" | "-h" |] ->
        printfn "%s" help
        0
    | _ ->
        eprintfn "%s" usage
        2
