/// `tambour --worker <socket>`: the process that runs scripts. It holds an F# interactive
/// session and the figures the last run bound, drives the one on screen through Marey's `Live`,
/// and sends its scenes back in Marey's wire format. The app never holds a figure.
module Tambour.Worker

open System
open System.Diagnostics
open System.Globalization
open System.IO
open System.Net.Sockets
open System.Text
open Marey
open Tambour.Protocol

/// Text written to the console, sent to the app a line at a time; what is left without a newline
/// goes when the run ends. A line ends in `\n` on every OS, so what a script prints reaches the app
/// as the same text on Windows as on Linux.
type private Streamed(stream: string, send: Reply -> unit) as this =
    inherit TextWriter()

    do this.NewLine <- "\n"

    let pending = StringBuilder()

    let sendThrough (length: int) =
        if length > 0 then
            send (Reply.Output { Stream = stream; Text = pending.ToString(0, length) })
            pending.Remove(0, length) |> ignore

    let sendLines () =
        let mutable last = pending.Length - 1

        while last >= 0 && pending.[last] <> '\n' do
            last <- last - 1

        sendThrough (last + 1)

    override _.Encoding = Encoding.UTF8

    override _.Write(c: char) =
        lock pending (fun () ->
            pending.Append c |> ignore
            if c = '\n' then sendLines ())

    override _.Write(s: string) =
        if not (String.IsNullOrEmpty s) then
            lock pending (fun () ->
                pending.Append s |> ignore
                if s.Contains '\n' then sendLines ())

    override _.Write(buffer: char[], index: int, count: int) =
        if count > 0 then
            lock pending (fun () ->
                pending.Append(buffer, index, count) |> ignore
                if Array.IndexOf(buffer, '\n', index, count) >= 0 then sendLines ())

    override _.Flush() = lock pending (fun () -> sendThrough pending.Length)

/// The figure on screen and where the reader has taken it.
type private Shown =
    { Index: int
      Live: Live
      mutable State: LiveState
      mutable Scene: Node
      mutable Readout: ReadoutState option }

/// Bytes for the figure on screen, at the size its state is laid out at.
let private frameOf (s: Shown) (bytes: byte[]) : Frame =
    { Figure = s.Index
      Width = float s.State.Size.Width
      Height = float s.State.Size.Height
      Bytes = bytes }

/// A live figure's scene is laid out by `Live` against Marey's own measurer, so its text is
/// anchored against that one, and the scene carries that measurer's metrics.
let private measurer = TextMeasure.approx

/// A one-panel figure held to a box or equal aspect, laid out no taller than it needs, so a pane
/// taller than the plot's shape leaves its surround below the figure rather than white bands above
/// and below the plot. The height the gutters take is read from a second layout whose plot is
/// held by the height, and added to the plot's own; a figure with no aspect needs the whole
/// height and is left as it is.
let private fitted (live: Live) (state: LiveState) : LiveState =
    let plotHeight (s: LiveState) =
        match Live.panels live s with
        | [| v |] -> Some(float (v.Plot.Y1 - v.Plot.Y0))
        | _ -> None

    let width = float state.Size.Width
    let height = float state.Size.Height

    match plotHeight state with
    | Some plot when plot > 0.0 && plot < height ->
        let probe = Live.step live state (Resize(width, plot))

        match plotHeight probe with
        | Some held when held > 0.0 && held < plot - 0.5 ->
            let needed = Math.Ceiling(plot + float probe.Size.Height - held)

            if needed < height - 1.0 then Live.step live state (Resize(width, needed)) else state
        | _ -> state
    | _ -> state

let private controlsOf (index: int) (live: Live) (state: LiveState) : ControlsState =
    let info (spec: ControlSpec) (value: float) =
        let blank =
            { Label = spec.Label
              Kind = ""
              Lo = 0.0
              Hi = 0.0
              Step = 0.0
              Samples = 0
              Loop = false
              Options = [||]
              Init = spec.Init
              Value = value
              Shown = (try spec.Show value with e -> e.Message) }

        match spec.Kind with
        | Slider(lo, hi, step) -> { blank with Kind = "slider"; Lo = lo; Hi = hi; Step = step }
        | Select options -> { blank with Kind = "select"; Options = options }
        | Checkbox -> { blank with Kind = "checkbox" }
        | Time(lo, hi, samples, loop) -> { blank with Kind = "time"; Lo = lo; Hi = hi; Samples = samples; Loop = loop }

    { Figure = index
      Controls = Array.map2 info live.Controls state.Values }

let private readoutOf (index: int) (live: Live) (state: LiveState) : ReadoutState =
    match Live.readout live state with
    | Some r ->
        { Figure = index
          Visible = true
          X0 = float r.Plot.X0
          Y0 = float r.Plot.Y0
          X1 = float r.Plot.X1
          Y1 = float r.Plot.Y1
          Right = r.Right
          Lines = r.Lines }
    | None ->
        { Figure = index
          Visible = false
          X0 = 0.0
          Y0 = 0.0
          X1 = 0.0
          Y1 = 0.0
          Right = false
          Lines = [||] }

let private payload (args: float[]) =
    "[" + String.Join(",", args |> Array.map (fun a -> a.ToString("R", CultureInfo.InvariantCulture))) + "]"

let private sinceStart () =
    (DateTime.Now - Process.GetCurrentProcess().StartTime).TotalMilliseconds

type private Worker(send: Reply -> unit, flush: unit -> unit) =
    let mutable session: Evaluation.Session option = None
    let mutable skia: SkiaSettings = { Dpi = float Space.screenDpi; FontFiles = [||] }
    let mutable figures: Evaluation.Found list = []
    let mutable shown: Shown option = None
    /// The size the app last gave, kept for the next figure.
    let mutable size = Live.DefaultSize

    /// A figure laid out at the current size: its first state and its scene.
    let layOutAt (at: Extent<px>) (index: int) (found: Evaluation.Found) =
        let state = Live.initAt at found.Live |> fitted found.Live
        { Index = index
          Live = found.Live
          State = state
          Scene = Live.scene found.Live state
          Readout = None }

    let layOut index found = layOutAt size index found

    /// The size the figure list's pictures are laid out at: the pane's width, in the shape of
    /// 16:10, whatever the pane's height, so a tall pane or one squeezed while hidden does not
    /// leave a sliver in the list; 640 × 400 when the pane is narrower than a figure reads at.
    let pictureSize () : Extent<px> =
        let width = if float size.Width >= 480.0 then float size.Width else 640.0
        { Width = width * 1.0<px>; Height = width / 1.6 * 1.0<px> }

    let present (s: Shown) =
        send (Reply.Controls(controlsOf s.Index s.Live s.State))
        send (Reply.Scene(frameOf s (Wire.encodeWith measurer s.Scene)))

    let evaluated ok exn (diagnostics: Diagnostic[]) (timings: Timings) (prelude: bool) (variables: VariableInfo[]) =
        flush ()

        send (
            Reply.Evaluated
                { Ok = ok
                  Figures = figures |> List.map (fun f -> { Name = f.Name; Controls = f.Live.Controls.Length }) |> Array.ofList
                  Selected = (match shown with Some s -> s.Index | None -> -1)
                  Diagnostics = diagnostics
                  Exception = Option.toObj exn
                  Timings = timings
                  Heap = GC.GetTotalMemory false
                  Prelude = prelude
                  Variables = variables
                  Restored = false }
        )

    let init (m: Init) =
        skia <- m.Skia
        let s = Evaluation.Session(m.References)
        let warm = s.Start m.Prelude
        // The path every run takes, once, so that the first run does not compile it.
        let state = Live.initAt size warm
        let node = Live.scene warm state
        Wire.encodeWith measurer node |> ignore
        Wire.encodePatchWith measurer (Scene.diff node node) |> ignore
        session <- Some s
        send (Reply.Ready { Elapsed = sinceStart (); Heap = GC.GetTotalMemory true })

    /// Every figure of the run just made, as it first draws, after the one on screen has gone,
    /// each laid out at the list's size; where that is the pane's own, the one on screen is the
    /// bytes already sent. A figure that throws while laid out is left out, as it would fail
    /// when selected.
    let snapshots (shown: Shown) (shownBytes: byte[]) =
        let at = pictureSize ()

        figures
        |> List.iteri (fun i found ->
            if i = shown.Index && at = size then
                send (Reply.Snapshot(frameOf shown shownBytes))
            else
                try
                    let s = layOutAt at i found
                    send (Reply.Snapshot(frameOf s (Wire.encodeWith measurer s.Scene)))
                with _ ->
                    ())

    let evaluate (m: Evaluate) (s: Evaluation.Session) =
        let run = s.Run(m.Text, m.Path)
        let clock = Stopwatch.StartNew()

        // The figure that was on screen stays on screen by name, if the run still binds it.
        let selected =
            match shown with
            | Some old ->
                let name = (List.item old.Index figures).Name
                run.Found |> List.tryFindIndex (fun f -> f.Name = name) |> Option.defaultValue 0
            | None -> 0

        let laidOut =
            if not run.Ok || run.Found.IsEmpty then
                Ok None
            else
                try
                    Ok(Some(layOut selected (List.item selected run.Found)))
                with e ->
                    let name = (List.item selected run.Found).Name
                    let d = Evaluation.runtimeDiagnostic (if String.IsNullOrEmpty m.Path then "script.fsx" else m.Path) e
                    Error($"{name}: {e.Message}", { d with Message = $"{name} did not lay out: {d.Message}" })

        let layout = clock.Elapsed.TotalMilliseconds
        clock.Restart()

        let scene =
            match laidOut with
            | Ok(Some s) -> Some(Wire.encodeWith measurer s.Scene)
            | _ -> None

        let timings =
            { Evaluate = run.Elapsed.TotalMilliseconds
              Layout = layout
              Encode = clock.Elapsed.TotalMilliseconds }

        match laidOut with
        | Error(message, problem) ->
            // A figure that throws while it is laid out fails the run, as a script that throws
            // does, and is listed with the script's problems.
            evaluated false (Some message) (Array.append run.Diagnostics [| problem |]) timings run.Prelude [||]
        | Ok next when run.Ok ->
            figures <- run.Found
            shown <- next
            evaluated true None run.Diagnostics timings run.Prelude run.Variables

            match next, scene with
            | Some s, Some bytes ->
                send (Reply.Controls(controlsOf s.Index s.Live s.State))
                send (Reply.Scene(frameOf s bytes))
                snapshots s bytes
            | _ -> ()
        | Ok _ -> evaluated false run.Exception run.Diagnostics timings run.Prelude [||]

    let select (index: int) =
        match List.tryItem index figures with
        | None -> send (Reply.Failed $"there is no figure {index}; the last run bound {figures.Length}")
        | Some found ->
            let s = layOut index found
            shown <- Some s
            present s

    let live (m: LiveInput) =
        match shown, LiveMsg.parse m.Kind (payload m.Args) with
        | Some s, Some msg ->
            let before = s.State
            let after =
                match msg with
                | Resize _ ->
                    // The pane's size is kept for the next figure; this one may draw shorter.
                    let stepped = Live.step s.Live before msg
                    size <- stepped.Size
                    fitted s.Live stepped
                | _ -> Live.step s.Live before msg

            s.State <- after

            if not (Live.drawsAlike before after) then
                let node = Live.scene s.Live after
                let patch = Scene.diff s.Scene node
                s.Scene <- node
                send (Reply.Patch(frameOf s (Wire.encodePatchWith measurer patch)))

            if not (obj.ReferenceEquals(before.Values, after.Values)) then
                send (Reply.Controls(controlsOf s.Index s.Live after))

            let readout = readoutOf s.Index s.Live after

            let changed =
                match s.Readout with
                | Some r -> r.Visible <> readout.Visible || (readout.Visible && r <> readout)
                | None -> readout.Visible

            if changed then
                s.Readout <- Some readout
                send (Reply.Readout readout)
        // The pane's size, before there is a figure to draw at it.
        | None, Some(Resize(width, height)) when width > 0.0 && height > 0.0 && Double.IsFinite width && Double.IsFinite height ->
            size <- { Width = width * 1.0<px>; Height = height * 1.0<px> }
        // A message for no figure, or one this Marey does not know, is ignored, as Marey's own
        // hosts ignore a view one protocol version ahead.
        | _ -> ()

    let export (m: Export) =
        match shown with
        | None -> send (Reply.Failed "there is no figure on screen to export")
        | Some s ->
            let skia = if isNull (box m.Skia) then skia else m.Skia
            let extent: Extent<px> = { Width = m.Width * 1.0<px>; Height = m.Height * 1.0<px> }
            let figure = Live.view s.Live s.State

            let skiaScene () =
                use skiaMeasurer = new SkiaTextMeasurer(dpi = skia.Dpi * 1.0<px / mm>, fontFiles = List.ofArray skia.FontFiles)
                Chart.toSceneWith skiaMeasurer extent figure

            let options () =
                { SkiaOptions.Default with
                    Dpi = skia.Dpi * 1.0<px / mm>
                    FontFiles = List.ofArray skia.FontFiles }

            let exported bytes =
                send (Reply.Exported { Figure = s.Index; Width = m.Width; Height = m.Height; Bytes = bytes })

            match m.Format with
            | "png" -> exported (SkiaBackend.renderPngWith (options ()) extent (skiaScene ()))
            | "pdf" -> exported (SkiaBackend.renderPdfWith (options ()) extent (skiaScene ()))
            | "svg" -> exported (Encoding.UTF8.GetBytes(SvgBackend.render extent (Chart.toScene extent figure)))
            | other -> send (Reply.Failed $"no export writes {other}; png, pdf and svg do")

    /// Points read back as data on the plot each falls in, or placed from data on the figure's
    /// first plot, through the panels as the figure on screen is laid out.
    let locate (m: Points) (toData: bool) =
        match shown with
        | None -> send (Reply.Failed "there is no figure on screen")
        | Some s ->
            let panels = Live.panels s.Live s.State
            let values = Array.create m.Values.Length nan

            for i in 0 .. m.Values.Length / 2 - 1 do
                let a, b = m.Values.[2 * i], m.Values.[2 * i + 1]

                if toData then
                    let p: Vec2<px> = { X = a * 1.0<px>; Y = b * 1.0<px> }

                    let p =
                        match panels |> Array.tryFind (PanelView.contains p), Array.tryHead panels with
                        | None, Some v when m.Clamp ->
                            { X = max v.Plot.X0 (min v.Plot.X1 p.X); Y = max v.Plot.Y0 (min v.Plot.Y1 p.Y) }
                        | _ -> p

                    match panels |> Array.tryFind (PanelView.contains p) |> Option.bind (PanelView.toData p) with
                    | Some(x, y) ->
                        values.[2 * i] <- x
                        values.[2 * i + 1] <- y
                    | None -> ()
                else
                    match Array.tryHead panels with
                    | Some v when Double.IsFinite a && Double.IsFinite b ->
                        let u = v.Coord.ToPanel { X = v.X.Project a; Y = v.Y.Project b }
                        values.[2 * i] <- float v.Plot.X0 + float u.X * float (v.Plot.X1 - v.Plot.X0)
                        values.[2 * i + 1] <- float v.Plot.Y1 - float u.Y * float (v.Plot.Y1 - v.Plot.Y0)
                    | _ -> ()

            let located = { Figure = s.Index; Values = values }
            send (if toData then Reply.Picked located else Reply.Placed located)

    /// Carries out one request. False when the worker cannot go on.
    member _.Handle(request: Request) : bool =
        match request, session with
        | Request.Init m, None ->
            try
                init m
                true
            with e ->
                send (Reply.Failed $"the worker did not start: {e.Message}")
                false
        | Request.Init _, Some _ ->
            send (Reply.Failed "the worker has already started")
            true
        | _, None ->
            send (Reply.Failed "the worker has not been started")
            true
        | request, Some s ->
            try
                match request with
                | Request.Evaluate m -> evaluate m s
                | Request.Select index -> select index
                | Request.Live m -> live m
                | Request.Export m -> export m
                | Request.Table t ->
                    use stream = new MemoryStream(t.Bytes)

                    match Tambour.Data.Arrow.read t.Name stream with
                    | Ok table -> Tambour.Data.Bound.set table
                    | Error why -> send (Reply.Failed $"the table {t.Name} did not arrive whole: {why}")
                | Request.Pick m -> locate m true
                | Request.Place m -> locate m false
                | Request.Init _ -> ()
            with e ->
                flush ()
                send (Reply.Failed e.Message)

            true

/// Ends this process when the app's does. A worker stuck in a script never reads its socket
/// again, so it would not otherwise notice the app had gone.
let outlive (app: int) =
    let watch () =
        try
            use p = Process.GetProcessById app
            p.WaitForExit()
        with _ ->
            ()

        Environment.Exit 0

    Threading.Thread(watch, IsBackground = true, Name = "app watch").Start()

/// Connects to the app's socket and answers it until it closes or the app's process `app` ends.
/// The exit code is 0 when the app went away, 1 when the worker could not start.
let run (socketPath: string) (app: int) : int =
    outlive app
    use socket = new Socket(AddressFamily.Unix, SocketType.Stream, ProtocolType.Unspecified)
    socket.Connect(UnixDomainSocketEndPoint socketPath)
    use connection = new Connection(new NetworkStream(socket, true))
    let send (reply: Reply) = connection.Send(Codec.encodeReply reply)
    let out = new Streamed("out", send)
    let err = new Streamed("err", send)
    Console.SetOut out
    Console.SetError err

    let flush () =
        Console.Out.Flush()
        Console.Error.Flush()

    let worker = Worker(send, flush)

    let rec loop () =
        match connection.Receive() with
        | None -> 0
        | Some bytes ->
            match (try Ok(Codec.decodeRequest bytes) with ProtocolException m -> Error m) with
            | Error message ->
                send (Reply.Failed message)
                loop ()
            | Ok request -> if worker.Handle request then loop () else 1

    try
        loop ()
    with :? IOException ->
        // The app went away.
        0
