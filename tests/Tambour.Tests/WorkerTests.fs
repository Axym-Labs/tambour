/// The worker as the app meets it: a real `tambour --worker` process behind a socket.
[<Xunit.Collection("workers")>]
module Tambour.Tests.WorkerTests

open System
open System.Diagnostics
open System.IO
open System.Threading
open System.Threading.Tasks
open Marey
open Tambour
open Tambour.Protocol
open Xunit

/// Timed tests run alone, so that a test starting workers beside them does not take their CPU.
[<CollectionDefinition("workers", DisableParallelization = true)>]
type WorkersCollection() = class end

let private command: Command =
    { File = Path.Combine(AppContext.BaseDirectory, (if OperatingSystem.IsWindows() then "tambour.exe" else "tambour"))
      Arguments = [] }

let private init: Init =
    { References = [||]
      Prelude = "open Marey\nopen Marey.UnitsOfMeasure\nopen Microsoft.FSharp.Data.UnitSystems.SI.UnitSymbols\n"
      Skia = { Dpi = float Space.screenDpi; FontFiles = [||] } }

/// A shared runner's CPU is slower and busier than a desk's, so CI holds the timed tests to three
/// times their limits: loose enough not to fail at random, tight enough to catch a slowdown.
let private limit (ms: float) =
    if Environment.GetEnvironmentVariable "GITHUB_ACTIONS" = "true" then 3.0 * ms else ms

let private log (line: string) =
    TestContext.Current.TestOutputHelper.WriteLine line

let private started (workers: Workers) =
    workers.StartAsync().Wait(TimeSpan.FromSeconds 120.0) |> ignore
    workers

/// Workers shared by the tests that need nothing but a worker, started once.
let private shared = lazy (started (new Workers(command, init)))

/// Reads replies until `pick` takes one, and returns it with everything read before it.
let private until (workers: Workers) (seconds: float) (pick: Reply -> 'a option) : Task<'a * Reply list> =
    task {
        use cts = new CancellationTokenSource(TimeSpan.FromSeconds seconds)
        let seen = ResizeArray()
        let mutable found = None

        try
            while found.IsNone do
                let! reply = workers.Replies.ReadAsync(cts.Token).AsTask()
                seen.Add reply
                found <- pick reply
        with :? OperationCanceledException ->
            failwithf "no such reply within %g s; read %A" seconds (List.ofSeq seen)

        return found.Value, List.ofSeq seen
    }

let private evaluated =
    function
    | Reply.Evaluated e -> Some e
    | _ -> None

let private scene =
    function
    | Reply.Scene f -> Some f
    | _ -> None

/// Throws away whatever an earlier test left unread.
let private drain (workers: Workers) =
    let mutable r = Unchecked.defaultof<Reply>

    while workers.Replies.TryRead &r do
        ()

let private run (workers: Workers) (text: string) =
    task {
        drain workers
        do! workers.SendAsync(Request.Evaluate { Text = text; Path = null })
        return! until workers 60.0 evaluated
    }

/// The fsi-worker spike's script: 2000 rows with units, a colour per sample.
let private twoThousand =
    """
type Row = { Time: float<s>; Displacement: float<m>; Sample: string }
let rows = Array.init 2000 (fun i -> let t = float i * 0.01<s> in { Time = t; Displacement = 0.5 * 9.81<m/s^2> * t * t; Sample = string (i % 3) })
let fig =
    plot rows {
        x U.second (fun r -> r.Time)
        y U.metre (fun r -> r.Displacement)
        color (fun r -> r.Sample)
        layer GeomPoint
    }
"""

let private live =
    """
let t = Array.init 50 (fun i -> float i * 0.1<s>)
let explorer =
    interact {
        let! g = Control.slider U.metre "g" 1.0<m> 10.0<m> 2.0<m>
        return Chart.lineIn U.second U.metre t (t |> Array.map (fun t -> g * float t * float t))
    }
"""

let private names (e: Evaluated) = e.Figures |> Array.map (fun f -> f.Name) |> List.ofArray

[<Fact>]
let ``a run's figure arrives as a scene Marey's wire format reads back`` () : Task =
    task {
        let workers = shared.Value
        let! e, _ = run workers twoThousand
        Assert.True(e.Ok, sprintf "%A" e)
        Assert.Equal<string list>([ "fig" ], names e)
        let! frame, _ = until workers 30.0 scene
        Assert.Equal(0, frame.Figure)
        Assert.Equal((640.0, 400.0), (frame.Width, frame.Height))
        let bytes = frame.Bytes

        match Wire.decodeWith bytes with
        | Ok(node, _) ->
            // Every row is drawn: one mark per point, whatever form the marks take.
            let svg = SvgBackend.render (Chart.size 640.0 400.0) node
            log $"{bytes.Length} bytes on the wire, {svg.Length} characters of SVG"
            Assert.True(bytes.Length > 2000 * 8, $"the scene is {bytes.Length} bytes")
        | Error message -> failwith message
    }

/// The figure list's pictures: after a run's scene, one snapshot per figure in the order bound,
/// at the pane's width in the shape of 16:10 (at 640 × 400 the one on screen is the very bytes of
/// its scene); none for a run that failed.
[<Fact>]
let ``a run sends a snapshot of each of its figures after its scene, and a failed run none`` () : Task =
    task {
        let workers = shared.Value
        let two = twoThousand + "\nlet second = Chart.lineIn U.second U.metre [| 0.0<s>; 1.0<s> |] [| 0.0<m>; 2.0<m> |]\n"
        let! e, _ = run workers two
        Assert.True(e.Ok, sprintf "%A" e)
        Assert.Equal<string list>([ "fig"; "second" ], names e)
        let shown = e.Selected
        let! frame, _ = until workers 30.0 scene

        let snapshot =
            function
            | Reply.Snapshot f -> Some f
            | _ -> None

        let! first, between = until workers 30.0 snapshot
        Assert.DoesNotContain(between, (function Reply.Scene _ -> true | _ -> false))
        let! second, _ = until workers 30.0 snapshot
        Assert.Equal<int list>([ 0; 1 ], [ first.Figure; second.Figure ])
        let same = if shown = 0 then first else second
        Assert.Equal<byte[]>(frame.Bytes, same.Bytes)

        for f in [ first; second ] do
            Assert.Equal((frame.Width, frame.Height), (f.Width, f.Height))
            Assert.True(Result.isOk (Wire.decodeWith f.Bytes), $"snapshot {f.Figure} does not decode")

        // A tall pane, and one squeezed while hidden behind a table: the list's pictures keep
        // the shape of 16:10, at the pane's width where that is wide enough to read.
        for w, h, expected in [ 900.0, 1400.0, (900.0, 562.5); 40.0, 900.0, (640.0, 400.0) ] do
            do! workers.SendAsync(Request.Live { Kind = "size"; Args = [| w; h |] })
            let! again, _ = run workers two
            Assert.True(again.Ok)
            let! _ = until workers 30.0 scene
            let! a, _ = until workers 30.0 snapshot
            let! b, _ = until workers 30.0 snapshot

            for f in [ a; b ] do
                Assert.Equal(expected, (f.Width, f.Height))
                Assert.True(Result.isOk (Wire.decodeWith f.Bytes), $"snapshot {f.Figure} does not decode")

        // The other tests share these workers, at the size they began with.
        do! workers.SendAsync(Request.Live { Kind = "size"; Args = [| 640.0; 400.0 |] })

        // A run that does not compile keeps the figures and sends no picture of them again.
        let! failed, _ = run workers "let broken : int = \"text\"\n"
        Assert.False failed.Ok
        do! workers.SendAsync(Request.Select 0)
        let! _, seen = until workers 30.0 scene
        Assert.DoesNotContain(seen, (function Reply.Snapshot _ -> true | _ -> false))
    }

[<Fact>]
let ``a figure the script no longer binds is no longer found, and it comes last`` () : Task =
    task {
        let workers = shared.Value
        let figure = "Chart.lineIn U.second U.metre [ 0.0<s>; 1.0<s> ] [ 0.0<m>; 1.0<m> ]"
        let! first, _ = run workers $"let one = {figure}\nlet two = {figure}\nlet n = 3\n{figure}\n"
        Assert.Equal<string list>([ "one"; "two"; "it" ], names first)
        let! second, _ = run workers $"let two = {figure}\n"
        Assert.Equal<string list>([ "two" ], names second)
    }

[<Fact>]
let ``a script that does not compile keeps the figures, with its error where it is`` () : Task =
    task {
        let workers = shared.Value
        let! good, _ = run workers "let kept = Chart.lineIn U.second U.metre [ 0.0<s>; 1.0<s> ] [ 0.0<m>; 1.0<m> ]\n"
        Assert.True good.Ok
        let! bad, _ = run workers "let a = 1\nlet b: int = \"text\"\n"
        Assert.False bad.Ok
        Assert.Null bad.Exception
        Assert.Equal<string list>([ "kept" ], names bad)
        let error = bad.Diagnostics |> Array.find (fun d -> d.Severity = "error")
        Assert.Equal(2, error.StartLine)
        Assert.Equal(13, error.StartColumn)
        let! units, _ = run workers "let wrong: float<Microsoft.FSharp.Data.UnitSystems.SI.UnitSymbols.s> = 1.0<Microsoft.FSharp.Data.UnitSystems.SI.UnitSymbols.m>\n"
        let unitError = units.Diagnostics |> Array.find (fun d -> d.Code = "FS0001")
        Assert.Contains("float<m>", unitError.Message)
        Assert.DoesNotContain("UnitSymbols", unitError.Message)
        let! thrown, _ = run workers "let c: int = failwith \"on purpose\"\n"
        Assert.False thrown.Ok
        Assert.Contains("on purpose", thrown.Exception)
    }

/// What a script meets while it runs is one of its problems, kind `runtime`, at the line of the
/// script the stack trace leads back to: where the script threw, or where it called Marey when
/// Marey threw. (The session optimises, so a small function of the script's is inlined and its
/// throw is at the line that calls it.) A run that no longer meets it lists it no more.
[<Fact>]
let ``what a script meets while it runs is a problem at its line, gone once it runs cleanly`` () : Task =
    task {
        let workers = shared.Value
        let! thrown, _ = run workers "let a = 1\nlet b = 2\nlet c: int = failwith \"on purpose\"\n"
        Assert.False thrown.Ok
        let d = Assert.Single(thrown.Diagnostics |> Array.filter Evaluation.isRuntime)
        log $"{d}"
        Assert.Equal("error", d.Severity)
        Assert.Equal("on purpose", d.Message)
        Assert.Equal(3, d.StartLine)

        let! marey, _ = run workers "let a = 1\nlet ramp = Ramp.ofColors \"none\" ([]: Color list)\n"
        Assert.False marey.Ok
        let d = Assert.Single(marey.Diagnostics |> Array.filter Evaluation.isRuntime)
        log $"{d}"
        Assert.StartsWith("ArgumentException: Marey: a ramp needs at least one colour.", d.Message)
        Assert.Equal(2, d.StartLine)

        let! clean, _ = run workers "let a = 1\n"
        Assert.True clean.Ok
        Assert.Empty(clean.Diagnostics |> Array.filter Evaluation.isRuntime)
    }

/// A stack trace's place in the script: its deepest frame in the script, passing over Marey's
/// and .NET's own; none where no frame is in it.
[<Fact>]
let ``a runtime problem's line is the script's deepest frame`` () =
    let path = Path.Combine(Path.GetTempPath(), "analysis.fsx")

    let trace =
        String.concat
            "\n"
            [ "   at Marey.Ramp.ofColors(String name, IEnumerable`1 cs) in /src/Marey.Plot/Palette.fs:line 37"
              $"   at FSI_0004.f() in {path}:line 7"
              $"   at <StartupCode$FSI_0004>.$FSI_0004.main@() in {path}:line 9"
              "   at System.RuntimeMethodHandle.InvokeMethod(Object target)" ]

    Assert.Equal(Some 7, Evaluation.scriptLine path trace)
    Assert.Equal(Some 7, Evaluation.scriptLine "analysis.fsx" trace)
    Assert.Equal(None, Evaluation.scriptLine (Path.Combine(Path.GetTempPath(), "other.fsx")) trace)
    Assert.Equal(None, Evaluation.scriptLine path null)

    // Thrown nowhere in a script: no line, and the type of a wrapped exception's cause.
    let d = Evaluation.runtimeDiagnostic path (Reflection.TargetInvocationException(InvalidOperationException "no data"))
    Assert.Equal((Evaluation.RuntimeCode, 0, "InvalidOperationException: no data"), (d.Code, d.StartLine, d.Message))

[<Fact>]
let ``what a script prints arrives before its run is reported`` () : Task =
    task {
        let workers = shared.Value
        let! _, seen = run workers "printfn \"one\"\neprintf \"two\"\nprintf \"three\"\n"

        let text stream =
            seen
            |> List.choose (function
                | Reply.Output o when o.Stream = stream -> Some o.Text
                | _ -> None)
            |> String.concat ""

        Assert.Equal("one\nthree", text "out")
        Assert.Equal("two", text "err")
    }

[<Fact>]
let ``a live figure answers a control, a zoom and the pointer`` () : Task =
    task {
        let workers = shared.Value
        let! e, _ = run workers live
        Assert.Equal<FigureInfo[]>([| { Name = "explorer"; Controls = 1 } |], e.Figures)
        let! _ = until workers 30.0 scene

        let send kind args =
            workers.SendAsync(Request.Live { Kind = kind; Args = args })

        do! send "set" [| 0.0; 5.0 |]

        let! controls, _ =
            until workers 30.0 (function
                | Reply.Controls c -> Some c
                | _ -> None)

        Assert.Equal(5.0, controls.Controls.[0].Value)
        Assert.Contains("5", controls.Controls.[0].Shown)

        do! send "zoom" [| 200.0; 100.0; 400.0; 300.0 |]

        let! _ =
            until workers 30.0 (function
                | Reply.Patch f when f.Figure = 0 -> Some f.Bytes
                | _ -> None)

        // The pointer reads the figure without changing it: a readout, and no patch.
        do! send "hover" [| 320.0; 200.0 |]

        let! readout, seen =
            until workers 30.0 (function
                | Reply.Readout r -> Some r
                | _ -> None)

        Assert.True(readout.Visible)
        Assert.Equal(2, readout.Lines.Length)
        Assert.DoesNotContain(seen, (function Reply.Patch _ -> true | _ -> false))

        do! workers.SendAsync(Request.Export { Format = "png"; Width = 400.0; Height = 250.0; Skia = Unchecked.defaultof<_> })

        let! png, _ =
            until workers 30.0 (function
                | Reply.Exported f when f.Figure = 0 -> Some f.Bytes
                | _ -> None)

        Assert.Equal<byte[]>([| 0x89uy; byte 'P'; byte 'N'; byte 'G' |], png.[0..3])
    }

/// A re-run of an unchanged 2000-point script reaches the app's scene in under 100 ms,
/// measured from sending `Evaluate`.
[<Fact>]
let ``a re-run of 2000 points reaches the scene within 100 ms`` () : Task =
    task {
        let workers = shared.Value
        let! warm, _ = run workers twoThousand
        Assert.True(warm.Ok, sprintf "%A" warm)

        let times = ResizeArray()

        for _ in 1..20 do
            drain workers
            let clock = Stopwatch.StartNew()
            do! workers.SendAsync(Request.Evaluate { Text = twoThousand; Path = null })
            let! _, seen = until workers 30.0 scene
            times.Add clock.Elapsed.TotalMilliseconds

            match seen |> List.tryPick evaluated with
            | Some e when times.Count = 20 ->
                log $"last run: evaluate {e.Timings.Evaluate:F1} ms, layout {e.Timings.Layout:F1} ms, encode {e.Timings.Encode:F1} ms"
            | _ -> ()

        let sorted = times |> Seq.sort |> Array.ofSeq
        let median = sorted.[sorted.Length / 2]
        log $"Evaluate to Scene, 20 re-runs: median {median:F1} ms, min {sorted.[0]:F1}, max {sorted.[sorted.Length - 1]:F1}"
        Assert.True(median < limit 100.0, $"the median re-run took {median:F1} ms")
    }

/// Cancelling a script stuck in a loop returns a worker that runs the next script, in
/// under 0.5 s, once the spare is warm: before it is, a cancel waits for a cold start, which is
/// not what this measures.
[<Fact>]
let ``cancel returns a usable worker within half a second`` () : Task =
    task {
        use workers = started (new Workers(command, init))
        do! workers.SpareReady
        let stuck = workers.Pid
        do! workers.SendAsync(Request.Evaluate { Text = "while true do ()\n"; Path = null })
        do! Task.Delay 500

        let clock = Stopwatch.StartNew()
        do! workers.CancelAsync()
        let! e, _ = run workers "let back = 1 + 1\n"
        let elapsed = clock.Elapsed.TotalMilliseconds
        log $"cancel to the next run reported: {elapsed:F1} ms"

        Assert.True(e.Ok)
        Assert.NotEqual(stuck, workers.Pid)
        Assert.True(elapsed < limit 500.0, $"the worker came back in {elapsed:F1} ms")
    }

let private printed (seen: Reply list) =
    seen
    |> List.choose (function
        | Reply.Output o -> Some o.Text
        | _ -> None)

[<Fact>]
let ``a worker past its heap limit is replaced while idle, and its script runs again unheard`` () : Task =
    task {
        use workers = started (new Workers(command, init, 0L))
        let first = workers.Pid
        // The spare is ready by the time the first run is reported, so the replacement follows.
        do! Task.Delay 3000
        let! e, seen = run workers "printfn \"drawn\"\nlet again = Chart.lineIn U.second U.metre [ 0.0<s>; 1.0<s> ] [ 0.0<m>; 1.0<m> ]\n"
        Assert.Equal<string list>([ "drawn\n" ], printed seen)
        let! replayed, between = until workers 60.0 evaluated
        Assert.Equal<string list>(names e, names replayed)
        Assert.Empty(printed between)
        Assert.NotEqual(first, workers.Pid)
    }

/// The live figure, then a script stuck in a loop, cancelled.
let private cancelledAfterLive (workers: Workers) =
    task {
        let! e, _ = run workers ("printfn \"drawn\"\n" + live)
        Assert.True e.Ok
        let! _ = until workers 30.0 scene
        do! workers.SendAsync(Request.Evaluate { Text = "while true do ()\n"; Path = null })
        do! Task.Delay 300
        do! workers.CancelAsync()
        drain workers
    }

[<Fact>]
let ``after a cancel, the figure on screen answers again, its script run unheard first`` () : Task =
    task {
        use workers = started (new Workers(command, init))
        do! cancelledAfterLive workers
        do! workers.SendAsync(Request.Live { Kind = "set"; Args = [| 0.0; 5.0 |] })

        let! controls, seen =
            until workers 30.0 (function
                | Reply.Controls c when c.Controls.[0].Value = 5.0 -> Some c
                | _ -> None)

        let restored = seen |> List.pick evaluated
        Assert.True restored.Ok
        Assert.Equal<string list>([ "explorer" ], names restored)
        Assert.Contains(seen, (function Reply.Scene _ -> true | _ -> false))
        Assert.Empty(printed seen)
        Assert.Equal("explorer", restored.Figures.[controls.Figure].Name)
    }

[<Fact>]
let ``after a cancel, a new script makes running the old one again unnecessary`` () : Task =
    task {
        use workers = started (new Workers(command, init))
        do! cancelledAfterLive workers
        let! e, seen = run workers "let z = 1\n"
        Assert.Empty(e.Figures)
        Assert.Equal(1, seen |> List.choose evaluated |> List.length)
        // The worker has no figure now, so the pointer reaches nothing, and nothing is run for it.
        do! workers.SendAsync(Request.Live { Kind = "hover"; Args = [| 320.0; 200.0 |] })
        do! Task.Delay 1000
        let mutable r = Unchecked.defaultof<Reply>
        let later = ResizeArray()

        while workers.Replies.TryRead &r do
            later.Add r

        Assert.Empty later
    }

[<Fact>]
let ``a worker that dies is reported and replaced`` () : Task =
    task {
        use workers = started (new Workers(command, init))
        let first = workers.Pid
        do! workers.SendAsync(Request.Evaluate { Text = "exit 3\n"; Path = null })

        let! message, _ =
            until workers 30.0 (function
                | Reply.Failed m -> Some m
                | _ -> None)

        Assert.Contains("stopped", message)
        let! e, _ = run workers "let alive = 1\n"
        Assert.True e.Ok
        Assert.NotEqual(first, workers.Pid)
    }

[<Fact>]
let ``a worker stuck in a script ends when the app does`` () : Task =
    task {
        // Another worker stands in for the app: a process that lives until it is killed.
        let! app = WorkerProcess.StartAsync(Role.worker, command)
        let! worker = WorkerProcess.StartAsync(Role.worker, command, app.Pid)
        do! worker.SendAsync(Request.Init init)
        let! ready = worker.Replies.ReadAsync().AsTask()
        Assert.True(ready.IsReady, sprintf "%A" ready)
        do! worker.SendAsync(Request.Evaluate { Text = "while true do ()\n"; Path = null })
        do! Task.Delay 300
        app.Kill()
        let! ended = Task.WhenAny(worker.Exited, Task.Delay(TimeSpan.FromSeconds 10.0))

        if not (obj.ReferenceEquals(ended, worker.Exited)) then
            worker.Kill()
            failwith "the worker was still running 10 s after the app ended"
    }

[<Fact>]
let ``killing a worker ends what its script started`` () : Task =
    task {
        if OperatingSystem.IsLinux() then
            let file = Path.GetTempFileName()
            let! worker = WorkerProcess.StartAsync(Role.worker, command)
            do! worker.SendAsync(Request.Init init)
            let! ready = worker.Replies.ReadAsync().AsTask()
            Assert.True(ready.IsReady, sprintf "%A" ready)

            let script =
                $"let sleeper = System.Diagnostics.Process.Start(\"sleep\", \"60\")\nSystem.IO.File.WriteAllText(@\"{file}\", string sleeper.Id)\n"

            do! worker.SendAsync(Request.Evaluate { Text = script; Path = null })
            let clock = Diagnostics.Stopwatch.StartNew()

            while (File.ReadAllText file).Length = 0 && clock.Elapsed.TotalSeconds < 30.0 do
                do! Task.Delay 50

            let sleeper = int (File.ReadAllText file)
            worker.Kill()

            // Running, or stopped: not yet dead.
            let alive (pid: int) =
                try
                    let stat = File.ReadAllText $"/proc/{pid}/stat"
                    stat.[stat.LastIndexOf ')' + 2] <> 'Z'
                with _ ->
                    false

            while (alive worker.Pid || alive sleeper) && clock.Elapsed.TotalSeconds < 40.0 do
                do! Task.Delay 50

            Assert.False(alive worker.Pid, "the worker outlived its kill")
            Assert.False(alive sleeper, $"the script's process {sleeper} outlived its worker")
    }

[<Fact>]
let ``the worker does not load Avalonia`` () : Task =
    task {
        // Read from the process's mapped files, which Linux lists; the assemblies are the same
        // on Windows.
        if OperatingSystem.IsLinux() then
            let workers = shared.Value
            let! _, _ = run workers twoThousand
            let maps = File.ReadAllText $"/proc/{workers.Pid.Value}/maps"
            Assert.Contains("Marey.Plot.dll", maps)
            Assert.DoesNotContain("Avalonia", maps)
    }

[<Fact>]
let ``a package reference without an SDK says what to install`` () =
    let text = "let a = 1\n  #r \"nuget: Newtonsoft.Json\"\n"

    let raw =
        [| { Severity = "error"
             Code = "FS3216"
             Message = "package manager error"
             StartLine = 2
             StartColumn = 2
             EndLine = 2
             EndColumn = 30 } |]

    let explained = Evaluation.explainNuget text false false raw
    let d = Assert.Single explained
    Assert.Contains("needs the .NET SDK", d.Message)
    Assert.Equal((2, 2), (d.StartLine, d.StartColumn))
    Assert.Equal<Diagnostic[]>(raw, Evaluation.explainNuget text true false raw)
    Assert.Equal<Diagnostic[]>(raw, Evaluation.explainNuget "let a = 1\n" false false raw)

/// Workers disposed while they start (a tab closed at once) put none on duty when the start
/// finishes: the worker that was starting goes with them rather than living on for no one.
[<Fact>]
let ``workers disposed while starting leave no worker on duty`` () : Task =
    task {
        let workers = new Workers(command, init)
        let starting = workers.StartAsync()
        (workers :> IDisposable).Dispose()
        do! starting
        Assert.Equal(None, workers.Pid)
    }

/// The variables tab's list: the values the script binds, in the order it names them, each with
/// its type, units kept, and its value on one short line; a figure pointed to, not written; none
/// for a failed run; a binding taken out of the script gone, though the session still holds it.
[<Fact>]
let ``a run lists the values its script binds, typed with their units and written short`` () : Task =
    task {
        let workers = shared.Value

        let script =
            "open Marey.UnitsOfMeasure\n"
            + "let g = 9.81<m/s^2>\n"
            + "let label = \"free fall\"\n"
            + "let t = Array.init 1000 (fun i -> float i * 0.01<s>)\n"
            + "let fig = Chart.lineIn U.second U.metre t (t |> Array.map (fun t -> 0.5 * g * t * t))\n"

        let! e, _ = run workers script
        Assert.True(e.Ok, sprintf "%A" e)
        Assert.Equal<string list>([ "g"; "label"; "t"; "fig" ], e.Variables |> Array.map (fun v -> v.Name) |> List.ofArray)
        let v name = e.Variables |> Array.find (fun v -> v.Name = name)
        Assert.Equal("float<m/s ^ 2>", (v "g").Type)
        Assert.Equal("9.81", (v "g").Value)
        Assert.Equal("\"free fall\"", (v "label").Value)
        Assert.Equal("float<s> array", (v "t").Type)
        Assert.StartsWith("1000 items: [|0.0; 0.01; 0.02;", (v "t").Value)
        Assert.True((v "t").Value.Length <= 160, (v "t").Value)
        Assert.Equal("a figure: in the figure list", (v "fig").Value)

        // label taken out: no longer listed.
        let! again, _ = run workers (script.Replace("let label = \"free fall\"\n", ""))
        Assert.True again.Ok
        Assert.DoesNotContain("label", again.Variables |> Array.map (fun v -> v.Name))

        let! failed, _ = run workers "let broken : int = \"text\"\n"
        Assert.False failed.Ok
        Assert.Empty failed.Variables
    }

/// Another library's assembly, built beside the tests: a session reference, as a workspace's would be.
let private fixture = Path.Combine(AppContext.BaseDirectory, "Tambour.DisplayFixture.dll")

[<Fact>]
let ``a value another library shows arrives as its display, after the run, and a figure or a plain value does not`` () : Task =
    task {
        use workers = started (new Workers(command, { init with References = [| fixture |] }))

        let script =
            "open RichDisplay\n"
            + "open Tambour.DisplayFixture\n"
            + "type Dial(v: float) =\n"
            + "    interface IRichDisplay with\n"
            + "        member _.ToMimeBundle(_) = MimeBundle.Builder().Bytes(MimeTypes.Png, [| 137uy; 80uy; 78uy; 71uy |]).Text(MimeTypes.Plain, \"turned\").Build()\n"
            + "type Same() =\n"
            + "    override _.ToString() = \"the same\"\n"
            + "    interface IRichDisplay with\n"
            + "        member x.ToMimeBundle(_) = MimeBundle.OfPlain(x.ToString())\n"
            + "let gauge = Gauge 0.5\n"
            + "let plain = {| A = 1 |}\n"
            + "let swatch = { Colours = [| \"red\"; \"#00f\" |] }\n"
            + "let n = 42\n"
            + "let note = { Text = \"hi <there>\" }\n"
            + "let dial = Dial 1.0\n"
            + "let echo = Same()\n"
            + "let table: Tambour.Data.Table = { Name = \"runs\"; Columns = [] }\n"
            + "let period = Uncertain.standard \"T\" U.second 2.006<s> 0.004<s>\n"
            + "let length = Uncertain.exact U.metre 1.0<m>\n"
            + "let fig = Chart.lineIn U.second U.metre [| 1.0<s>; 2.0<s> |] [| 3.0<m>; 4.0<m> |]\n"

        let! e, first = run workers script
        Assert.True(e.Ok, sprintf "%A" e)
        // A value with its uncertainty is no figure: the figure list has the script's figure only.
        Assert.Equal<string list>([ "fig" ], e.Figures |> Array.map _.Name |> List.ofArray)
        let! _, rest = until workers 30.0 scene
        let seen = first @ rest

        let displays = seen |> List.choose (function Reply.Displayed d -> Some d | _ -> None)
        let text (d: Displayed) = Text.Encoding.UTF8.GetString d.Bytes

        Assert.Equal<(string * string) list>(
            [ "gauge", "image/svg+xml"; "swatch", "image/svg+xml"; "note", "text/plain"; "dial", "image/png"; "echo", "text/plain"; "table", "text/plain"; "period", "image/svg+xml" ],
            displays |> List.map (fun d -> d.Name, d.Mime)
        )

        let d name = displays |> List.find (fun d -> d.Name = name)
        // Through IRichDisplay on a library's type, and on one the script defines.
        Assert.Contains("stroke=\"#c00\"", text (d "gauge"))
        Assert.Equal<byte[]>([| 137uy; 80uy; 78uy; 71uy |], (d "dial").Bytes)
        // Through formatters the library's assembly declares; HTML is not taken, so the text is.
        Assert.Contains("fill=\"#00f\"", text (d "swatch"))
        Assert.Equal("note: hi <there>", text (d "note"))
        // A display is one even where its text is the value's own `ToString`.
        Assert.Equal("the same", text (d "echo"))
        // Tambour's own table, as text.
        Assert.Equal("runs: 0 columns, 0 rows", text (d "table"))
        // A value with its uncertainty, as its budget; an exact one has none to show.
        Assert.Contains("T", text (d "period"))
        Assert.StartsWith("<svg", (text (d "period")).TrimStart())

        // Every display comes after the run is reported, and before its figure.
        let index (pick: Reply -> bool) = seen |> List.findIndex pick
        let evaluatedAt = index (function Reply.Evaluated _ -> true | _ -> false)
        let sceneAt = index (function Reply.Scene _ -> true | _ -> false)
        Assert.All(displays, fun d -> Assert.InRange(index (fun r -> r = Reply.Displayed d), evaluatedAt + 1, sceneAt - 1))

        // A run that fails sends none.
        let! failed, after = run workers "let broken : int = \"text\"\n"
        Assert.False failed.Ok
        Assert.DoesNotContain(after, fun r -> match r with Reply.Displayed _ -> true | _ -> false)
    }
