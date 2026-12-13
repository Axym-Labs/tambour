/// `tambour --run`: a workspace's script run without the window, its tables read as the app reads
/// them, what it prints on stdout, its figures written as files, and a failure an exit code with
/// its diagnostics on stderr.
module Tambour.Tests.HeadlessTests

open System
open System.Diagnostics
open System.IO
open Tambour
open Tambour.Data
open Xunit

let private tambour =
    Path.Combine(AppContext.BaseDirectory, (if OperatingSystem.IsWindows() then "tambour.exe" else "tambour"))

let private scratch (name: string) =
    TestPaths.useScratchCache ()
    (Directory.CreateTempSubdirectory $"tambour-{name}").FullName

/// A workspace saved as a bundle: a table `sources` whose activity is in Bq, its activity at the
/// start in kBq and time in s, and the scripts given, the first of them in front.
let private bundleWith (prelude: string option) (scripts: (string * string) list) =
    let dir = scratch "run-source"
    Project.makeWorkspace dir

    let table =
        { Name = "sources"
          Columns =
            [ { Name = "Source"; Unit = null; Values = Texts [| "Cs-137"; "Co-60" |]; Uncertainty = None }
              { Name = "Activity"; Unit = "Bq"; Values = Floats [| 1500.0; 2500.0 |]; Uncertainty = None }
              { Name = "A0"; Unit = "kBq"; Values = Floats [| 346.0; 12.5 |]; Uncertainty = None }
              { Name = "Time"; Unit = "s"; Values = Floats [| 60.0; 120.0 |]; Uncertainty = None } ] }

    Csv.writeFile (Path.Combine(dir, "tables", "sources.csv")) table

    for name, text in scripts do
        File.WriteAllText(Path.Combine(dir, name), text)

    Project.write dir (Project.defaults (fst scripts.Head))
    prelude |> Option.iter (fun text -> File.WriteAllText(Path.Combine(dir, Prelude.FileName), text))
    let file = Path.Combine(scratch "run", "lab.tambour")
    Bundle.pack dir file
    file

let private bundle = bundleWith None

/// Runs `tambour` with the arguments: its exit code, stdout and stderr. Its cache is one of the
/// tests' own, not the user's.
let private run (args: string list) =
    let info = ProcessStartInfo(tambour, RedirectStandardOutput = true, RedirectStandardError = true)
    info.Environment.["XDG_CACHE_HOME"] <- Path.GetDirectoryName Bundle.Root

    for a in args do
        info.ArgumentList.Add a

    use p = Process.Start info
    let out = p.StandardOutput.ReadToEndAsync()
    let err = p.StandardError.ReadToEnd()

    if not (p.WaitForExit(TimeSpan.FromSeconds 120.0)) then
        p.Kill true
        failwith "tambour --run did not end within 120 s"

    p.ExitCode, out.Result, err

let private figureScript =
    "let activity: float<Bq> = Tables.sources[0].Activity\n"
    + "let time: float<s> = Tables.sources[0].Time\n"
    + "let start: float<Bq> = Tables.sources[0].A0\n"
    + "printfn \"activity %g Bq over %g s, %g Bq at the start\" (float activity) (float time) (float start)\n"
    + "let ``activity by source`` = Chart.Category.Bar(Tables.sources |> Array.map (fun r -> r.Source), Tables.sources |> Array.map (fun r -> float r.Activity))\n"
    + "let total = Tables.sources |> Array.sumBy (fun r -> r.Activity)\n"

[<Fact>]
let ``a run prints what the script prints and writes each figure it binds, its Bq column in Bq`` () =
    let file = bundle [ "analysis.fsx", figureScript ]
    let before = File.ReadAllBytes file
    let out = Path.Combine(scratch "run-out", "figures")

    let code, stdout, stderr = run [ "--run"; file; "--out"; out; "--format"; "png,svg" ]

    Assert.True((code = 0), $"exit {code}: {stderr}")
    // The kBq column in Bq, times 1000, as the app reads it.
    Assert.Equal("activity 1500 Bq over 60 s, 346000 Bq at the start", stdout.Trim())
    Assert.Equal<string[]>([| "activity by source.png"; "activity by source.svg" |], Directory.GetFiles out |> Array.map Path.GetFileName |> Array.sort)

    let png = File.ReadAllBytes(Path.Combine(out, "activity by source.png"))
    Assert.Equal<byte[]>([| 0x89uy; byte 'P'; byte 'N'; byte 'G' |], png.[0..3])
    Assert.Contains("<svg", File.ReadAllText(Path.Combine(out, "activity by source.svg")))
    // The bundle is read, never written.
    Assert.Equal<byte[]>(before, File.ReadAllBytes file)

[<Fact>]
let ``a column's unit reaches the script as the app types it: Bq, which F# spells 1/s, is not s`` () =
    let file = bundle [ "analysis.fsx", "let wrong: float<s> = Tables.sources[0].Activity\n" ]

    let code, stdout, stderr = run [ "--run"; file; "--out"; scratch "run-out" ]

    Assert.Equal(1, code)
    Assert.Equal("", stdout)
    Assert.Contains("analysis.fsx(1,", stderr)
    Assert.Contains("error FS0001", stderr)
    Assert.Contains("'float</s>'", stderr)

[<Fact>]
let ``a table is Tables.name, so a script's own binding of its name leaves it alone`` () =
    let file = bundle [ "analysis.fsx", "let sources = \"mine\"\nprintfn \"%s %d\" sources Tables.sources.Length\n" ]

    let code, stdout, stderr = run [ "--run"; file; "--out"; scratch "run-out" ]

    Assert.True((code = 0), stderr)
    Assert.Equal("mine 2", stdout.Trim())

[<Fact>]
let ``a table used by its name alone, as before Tables, is pointed to where it is`` () =
    let file = bundle [ "analysis.fsx", "let n = sources.Length\n" ]

    let code, _, stderr = run [ "--run"; file; "--out"; scratch "run-out" ]

    Assert.Equal(1, code)
    Assert.Contains("The table is Tables.sources.", stderr)

[<Fact>]
let ``a script that throws exits 1 with what it printed first and the exception`` () =
    let file = bundle [ "analysis.fsx", figureScript; "throws.fsx", "printfn \"before\"\nlet x: int = failwith \"the source is missing\"\n" ]
    let out = scratch "run-out"

    let code, stdout, stderr = run [ "--run"; file; "--script"; "throws.fsx"; "--out"; out ]

    Assert.Equal(1, code)
    Assert.Equal("before", stdout.Trim())
    Assert.Contains("the source is missing", stderr)
    Assert.Empty(Directory.GetFiles out)

[<Fact>]
let ``a script the workspace does not have is named with those it has`` () =
    let file = bundle [ "analysis.fsx", figureScript ]

    let code, _, stderr = run [ "--run"; file; "--script"; "other.fsx" ]

    Assert.Equal(1, code)
    Assert.Contains("no script other.fsx", stderr)
    Assert.Contains("analysis.fsx", stderr)

[<Fact>]
let ``the run's arguments read with their defaults, and those that do not read are refused`` () =
    match Headless.parse [ "lab.tambour" ] with
    | Ok o ->
        Assert.Equal("lab.tambour", o.Workspace)
        Assert.Equal(None, o.Script)
        Assert.Equal(".", o.Out)
        Assert.Equal<string list>([ "png" ], o.Formats)
        Assert.Equal((800.0, 500.0), (o.Width, o.Height))
        Assert.False o.UpdateThumbnail
    | Error why -> failwith why

    match Headless.parse [ "lab.tambour"; "--update-thumbnail"; "--out"; "figs" ] with
    | Ok o -> Assert.True((o.UpdateThumbnail, o.Out) = (true, "figs"))
    | Error why -> failwith why

    match Headless.parse [ "lab.tambour"; "--script"; "fit.fsx"; "--out"; "figs"; "--format"; "PDF, svg"; "--size"; "1200x750" ] with
    | Ok o ->
        Assert.Equal(Some "fit.fsx", o.Script)
        Assert.Equal("figs", o.Out)
        Assert.Equal<string list>([ "pdf"; "svg" ], o.Formats)
        Assert.Equal((1200.0, 750.0), (o.Width, o.Height))
    | Error why -> failwith why

    for bad in [ []; [ "--out"; "x" ]; [ "a.tambour"; "--format"; "gif" ]; [ "a.tambour"; "--size"; "big" ]; [ "a.tambour"; "--out" ]; [ "a.tambour"; "--verbose" ] ] do
        Assert.True(Result.isError (Headless.parse bad), $"%A{bad} was read")

/// The bundle's thumbnail, if it has one.
let private thumbnailOf (file: string) =
    use zip = IO.Compression.ZipFile.OpenRead file

    match zip.GetEntry Bundle.Thumbnail with
    | null -> None
    | e ->
        use s = e.Open()
        use copy = new MemoryStream()
        s.CopyTo copy
        Some(copy.ToArray())

[<Fact>]
let ``a prelude stored in the bundle gives way to the one the tables make`` () =
    let file = bundleWith (Some "this is no F#\n") [ "analysis.fsx", figureScript ]

    let code, stdout, stderr = run [ "--run"; file; "--out"; scratch "run-out" ]

    Assert.True((code = 0), $"exit {code}: {stderr}")
    Assert.StartsWith("activity 1500 Bq", stdout.Trim())

[<Fact>]
let ``--update-thumbnail makes the bundle's thumbnail the first figure, and the rest is kept`` () =
    let file = bundle [ "analysis.fsx", figureScript; "other.fsx", "let y = 2\n" ]
    Assert.Equal(None, thumbnailOf file)

    let code, _, stderr = run [ "--run"; file; "--out"; scratch "run-out"; "--update-thumbnail" ]

    Assert.True((code = 0), $"exit {code}: {stderr}")
    Assert.Contains("wrote the thumbnail", stderr)

    match thumbnailOf file with
    | Some png ->
        Assert.Equal<byte[]>([| 0x89uy; byte 'P'; byte 'N'; byte 'G' |], png.[0..3])
        use image = SkiaSharp.SKBitmap.Decode png
        Assert.True(image.Width <= 512, $"{image.Width} px wide")
    | None -> failwith "no thumbnail"

    // The bundle opens as it was, with its scripts, tables and prelude.
    use zip = IO.Compression.ZipFile.OpenRead file
    let names = zip.Entries |> Seq.map (fun e -> e.FullName) |> Set.ofSeq

    for name in [ "analysis.fsx"; "other.fsx"; "tables/sources.csv"; Project.WorkspaceFile; Bundle.Thumbnail ] do
        Assert.Contains(name, names)
    Assert.Equal("mimetype", (Seq.head zip.Entries).FullName)

[<Fact>]
let ``--update-thumbnail is refused for a folder, and with no figure leaves the bundle as it was`` () =
    let dir = scratch "run-folder"
    Project.makeWorkspace dir
    File.WriteAllText(Path.Combine(dir, "a.fsx"), "let x = 1\n")
    let code, _, stderr = run [ "--run"; dir; "--update-thumbnail" ]
    Assert.Equal(1, code)
    Assert.Contains("only a .tambour file has a thumbnail", stderr)

    let file = bundle [ "plain.fsx", "printfn \"no figure\"\n" ]
    let before = File.ReadAllBytes file
    let code, _, stderr = run [ "--run"; file; "--out"; scratch "run-out"; "--update-thumbnail" ]
    Assert.Equal(1, code)
    Assert.Contains("binds no figure", stderr)
    Assert.Equal<byte[]>(before, File.ReadAllBytes file)

[<Fact>]
let ``a binding's name makes a file's name`` () =
    Assert.Equal("fit", Headless.fileName "fit")
    Assert.Equal("activity by source", Headless.fileName "``activity by source``")
    Assert.Equal("a_b", Headless.fileName "``a/b``")

[<Fact>]
let ``help says --run runs a workspace and --check-analysis-latency is a timing check`` () =
    let code, stdout, _ = run [ "--help" ]

    Assert.Equal(0, code)
    Assert.Contains("--run <bundle or folder>", stdout)
    Assert.Contains("--update-thumbnail", stdout)
    Assert.Contains("--check-analysis-latency <script>", stdout)
    Assert.Contains("startup-timing self-check", stdout)
    Assert.Contains("it does not check an", stdout)
