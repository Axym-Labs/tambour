/// The worker's F# interactive session: a script run, and the figures it left bound.
module Tambour.Evaluation

open System
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.Interactive.Shell
open Marey
open Tambour.Protocol

/// A figure a run bound, as the live figure the worker drives: a static one is a live figure with
/// no controls, so zoom, pan, hover and resize take one path for both.
type Found = { Name: string; Live: Live }

/// What a run came to.
type Run =
    { /// The figures this run bound, in binding order with `it` last. Empty when it failed.
      Found: Found list
      Diagnostics: Diagnostic[]
      /// The exception's message, when the script compiled and threw.
      Exception: string option
      /// Compiled and ran to the end.
      Ok: bool
      /// Whether the run evaluated the project's prelude.
      Prelude: bool
      /// The values the script binds, as the variables tab shows them.
      Variables: VariableInfo[]
      /// Those of them another library shows, through RichDisplay, in the same order.
      Displays: Displayed[]
      Elapsed: TimeSpan }

/// The path F# spells a unit of the SI by, which a reader does not need: `float<m>` rather than
/// `float<Data.UnitSystems.SI.UnitSymbols.m>`.
let private unitPath = Regex(@"(Microsoft\.FSharp\.)?Data\.UnitSystems\.SI\.Unit(Symbols|Names)\.")

/// A message with its SI unit paths taken out.
let shorten (text: string) = if isNull text then text else unitPath.Replace(text, "")

let private diagnostic (d: FSharpDiagnostic) : Diagnostic =
    { Severity =
        match d.Severity with
        | FSharpDiagnosticSeverity.Error -> "error"
        | FSharpDiagnosticSeverity.Warning -> "warning"
        | _ -> "info"
      Code = d.ErrorNumberText
      Message = shorten d.Message
      StartLine = d.StartLine
      StartColumn = d.StartColumn
      EndLine = d.EndLine
      EndColumn = d.EndColumn }

// ---- What a script met while it ran ---------------------------------------------------------

/// The code of a problem the script met while it ran, rather than one the compiler found: an
/// exception the script or Marey threw, or a figure that would not lay out. Its severity is
/// `error`, so it counts among the errors.
[<Literal>]
let RuntimeCode = "runtime"

/// Whether a problem is one the script met while it ran.
let isRuntime (d: Diagnostic) = d.Code = RuntimeCode

/// A frame of a stack trace with its place: ` at … in <file>:line <n>`.
let private framePlace = Regex(@"\sin (?<file>.+?):line (?<line>\d+)\s*$", RegexOptions.Multiline)

/// The exception that says what went wrong: the one a reflective call or a type's initialiser
/// wrapped, not the wrapper.
let rec private cause (e: exn) =
    match e with
    | :? Reflection.TargetInvocationException
    | :? TypeInitializationException
    | :? AggregateException when not (isNull e.InnerException) -> cause e.InnerException
    | _ -> e

/// The line of the script the deepest frame of a stack trace in it is at, where any is: frames
/// in Marey or .NET are passed over, to the line of the script that called them.
let scriptLine (path: string) (stackTrace: string) : int option =
    if String.IsNullOrEmpty stackTrace || String.IsNullOrEmpty path then
        None
    else
        let full (p: string) = try Path.GetFullPath p with _ -> p
        let script = full path
        let name = Path.GetFileName path

        framePlace.Matches stackTrace
        |> Seq.tryFind (fun m ->
            let file = m.Groups.["file"].Value.Trim()
            String.Equals(full file, script, StringComparison.OrdinalIgnoreCase)
            || (not (Path.IsPathRooted path) && String.Equals(Path.GetFileName file, name, StringComparison.OrdinalIgnoreCase)))
        |> Option.map (fun m -> int m.Groups.["line"].Value)

/// What a script met while it ran, as the Problems panel lists it: the exception's message, with
/// its type where that says more than `Exception` does, at the line of the script its stack trace
/// leads back to. Line 0 where the trace names no line of the script.
let runtimeDiagnostic (path: string) (e: exn) : Diagnostic =
    let e = cause e
    let kind = e.GetType()

    let message =
        // `failwith`'s is a plain `Exception`, whose name adds nothing.
        if kind = typeof<Exception> then e.Message
        else $"{kind.Name}: {e.Message}"

    let line = scriptLine path e.StackTrace |> Option.defaultValue 0

    { Severity = "error"
      Code = RuntimeCode
      Message = shorten message
      StartLine = line
      StartColumn = 0
      EndLine = line
      EndColumn = 0 }

// ---- #r "nuget: …" without an SDK -----------------------------------------------------------

let private nugetReference = Regex(@"^[ \t]*#r[ \t]+""nuget:", RegexOptions.Multiline)

/// Where a .NET installation may be: `DOTNET_ROOT`, the `dotnet` on the path, and the usual
/// places a package manager or the installer puts one.
let private dotnetRoots () =
    [ yield Environment.GetEnvironmentVariable "DOTNET_ROOT"

      let exe = if OperatingSystem.IsWindows() then "dotnet.exe" else "dotnet"

      for dir in (Environment.GetEnvironmentVariable "PATH" |> Option.ofObj |> Option.defaultValue "").Split(Path.PathSeparator) do
          if not (String.IsNullOrWhiteSpace dir) then
              let candidate = FileInfo(Path.Combine(dir, exe))

              if candidate.Exists then
                  match (try candidate.ResolveLinkTarget true with _ -> null) with
                  | null -> yield candidate.DirectoryName
                  | target -> yield Path.GetDirectoryName target.FullName

      if OperatingSystem.IsWindows() then
          yield Path.Combine(Environment.GetFolderPath Environment.SpecialFolder.ProgramFiles, "dotnet")
      else
          yield! [ "/usr/share/dotnet"; "/usr/lib/dotnet"; "/usr/local/share/dotnet"; "/opt/dotnet" ]
          yield Path.Combine(Environment.GetFolderPath Environment.SpecialFolder.UserProfile, ".dotnet") ]
    |> List.filter (String.IsNullOrWhiteSpace >> not)

/// Whether a .NET SDK is installed: some root above has a version under `sdk/`.
let sdkInstalled () : bool =
    dotnetRoots ()
    |> List.exists (fun root ->
        let sdk = Path.Combine(root, "sdk")
        Directory.Exists sdk && Directory.EnumerateDirectories(sdk) |> Seq.isEmpty |> not)

/// The sentence a failed run gets in place of NuGet's own error when the script references a
/// package and no SDK is installed to restore it. A run that did not fail, or that references no
/// package, keeps its diagnostics.
let explainNuget (text: string) (sdk: bool) (ok: bool) (diagnostics: Diagnostic[]) : Diagnostic[] =
    if ok || sdk || isNull text then
        diagnostics
    else
        let m = nugetReference.Match text

        if not m.Success then
            diagnostics
        else
            let line = text.Substring(0, m.Index).Split('\n').Length
            let lineText = text.Split('\n').[line - 1].TrimEnd('\r')

            [| { Severity = "error"
                 Code = ""
                 Message =
                   "#r \"nuget: …\" needs the .NET SDK to fetch a package, and this machine has none. "
                   + "Install it from https://dotnet.microsoft.com/download, then run the script again."
                 StartLine = line
                 StartColumn = lineText.Length - lineText.TrimStart().Length
                 EndLine = line
                 EndColumn = lineText.Length } |]

/// What every script may take for granted.
let prelude =
    "open Marey\nopen Microsoft.FSharp.Data.UnitSystems.SI.UnitSymbols\n"

/// A figure as the bytes of an export: `png` and `pdf` drawn by Skia with the workspace's Skia
/// settings, measured as Skia measures them; `svg` as Marey writes it. Every export takes this
/// path, the app's through the worker and `tambour --run`'s.
let render (skia: SkiaSettings) (format: string) (extent: Extent<px>) (figure: Figure) : Result<byte[], string> =
    let skiaScene () =
        use skiaMeasurer = new SkiaTextMeasurer(dpi = skia.Dpi * 1.0<px / mm>, fontFiles = List.ofArray skia.FontFiles)
        Chart.toSceneWith skiaMeasurer extent figure

    let options () =
        { SkiaOptions.Default with
            Dpi = skia.Dpi * 1.0<px / mm>
            FontFiles = List.ofArray skia.FontFiles }

    match format with
    | "png" -> Ok(SkiaBackend.renderPngWith (options ()) extent (skiaScene ()))
    | "pdf" -> Ok(SkiaBackend.renderPdfWith (options ()) extent (skiaScene ()))
    | "svg" -> Ok(Text.Encoding.UTF8.GetBytes(SvgBackend.render extent (Chart.toScene extent figure)))
    | other -> Error $"no export writes {other}; png, pdf and svg do"

// ---- The session ----------------------------------------------------------------------------

/// The script the worker runs once after the prelude, so that the first script the user runs
/// does not pay for compiling a plot: Marey's builders and layout are compiled here.
let private warmup =
    """
module __TambourWarmup =
    open Marey
    open Marey.UnitsOfMeasure
    open Microsoft.FSharp.Data.UnitSystems.SI.UnitSymbols
    type Row = { Time: float<s>; Displacement: float<m>; Sample: string }
    let rows = Array.init 200 (fun i -> let t = float i * 0.01<s> in { Time = t; Displacement = 0.5 * 9.81<m/s^2> * t * t; Sample = string (i % 3) })
    let figure =
        plot rows {
            x U.second (fun r -> r.Time)
            y U.metre (fun r -> r.Displacement)
            color (fun r -> r.Sample)
            layer GeomPoint
        }
"""

/// A value with its uncertainty, shown as its budget: the value as reported, the expanded
/// uncertainty, and a bar per input of its share of the variance, as `Uncertain.budget` has it.
module Budgets =

    /// Each input's share of the variance, in %, largest first, labelled; and what correlated
    /// inputs add or take, where there are any.
    let bars (x: Uncertain<'u>) : (string * float)[] =
        let b = Uncertain.budget x
        let seen = Collections.Generic.Dictionary<string, int>()

        // A category per input, so two inputs of one label stay two bars.
        let unique (label: string) =
            let label = if String.IsNullOrWhiteSpace label then "unlabelled" else label

            match seen.TryGetValue label with
            | true, n ->
                seen.[label] <- n + 1
                $"{label} ({n + 1})"
            | _ ->
                seen.[label] <- 1
                label

        [| for r in b.Rows do
               yield unique r.Input.Label, 100.0 * r.Share
           if abs b.Correlations > 1e-12 then
               yield "correlations", 100.0 * b.Correlations |]

    /// The expanded uncertainty at 95 %, or why there is none.
    let expanded (x: Uncertain<'u>) =
        match Uncertain.dof x with
        | EffectiveDof.Known _ -> Uncertain.reportExpanded (Uncertain.expanded 0.95 x)
        | EffectiveDof.Undefined why -> $"No 95 %% interval: {why}"

    /// The budget as a figure, titled with the binding's name and the value; none for a value
    /// with no input, which has no budget.
    let figure (name: string) (x: Uncertain<'u>) : Figure option =
        let bars = bars x

        if bars.Length = 0 then
            None
        else
            Chart.Category.Bar(bars |> Array.map fst, bars |> Array.map snd)
            |> Chart.withTitle $"{name} = {Uncertain.report x}"
            |> Chart.withSubtitle (expanded x)
            |> Chart.withYLabel "share of u², %"
            // Shares from zero, the bars standing on the axis; past 0–100 only where correlations
            // take some away or add more.
            |> Chart.withYDomain (min 0.0 (bars |> Array.map snd |> Array.min)) (max 100.0 (bars |> Array.map snd |> Array.max))
            |> Some

    /// The size a budget is drawn at, in px, as the figure's side shows a display.
    let extent: Extent<px> = { Width = 640.0<px>; Height = 400.0<px> }

    /// The budget drawn as an SVG, as Marey writes it; none for a value with no input.
    let svg (name: string) (x: Uncertain<'u>) : string option =
        figure name x |> Option.map (fun f -> SvgBackend.render extent (Chart.toScene extent f))

/// The value of a binding as a live figure, if it is a figure. A value with its uncertainty is not
/// one: its budget is a display, shown on the figure's side when asked for, so that every value a
/// script works out on the way leaves the figure list alone.
let private asLive (value: obj) : Live option =
    match value with
    | :? Figure as f -> Some(Live.ofControl (Control.constant f))
    | :? Live as l -> Some l
    | _ -> None

/// Whether a value is a value with its uncertainty, of any unit: units of measure are erased.
let private isUncertain (value: obj) =
    not (isNull value) && value.GetType() = typeof<Uncertain<1>>

/// A bound value that is neither a figure nor a value with its uncertainty, shown as its library
/// says through RichDisplay: Tambour as a RichDisplay host. Resolved by name, as the spec has every
/// host do, though the session shares the app's copy of RichDisplay and a type test would work.
module Displays =

    open RichDisplay

    /// What the app's pane shows, most preferred first. HTML waits for RichDisplay's first
    /// published release, when the pane gains it.
    let accepts: string[] = [| MimeTypes.Svg; MimeTypes.Png; MimeTypes.Plain |]

    let private context = DisplayContext(accepts, Nullable(), Nullable(), null)

    /// Whether a value takes Tambour's own path, as a figure: a figure or a live one.
    let ownPath (value: obj) =
        match value with
        | :? Figure
        | :? Live -> true
        | _ -> false

    /// A value with its uncertainty's budget, as an SVG display; none for one with no input.
    let private budget (name: string) (value: obj) : Displayed option =
        Budgets.svg name (unbox<Uncertain<1>> value)
        |> Option.map (fun svg -> { Name = name; Mime = MimeTypes.Svg; Bytes = Text.Encoding.UTF8.GetBytes svg })

    /// The display of a bound value, as the pane takes it, or none: a value of Tambour's own path,
    /// one no library describes (its `ToString` is no display: the variables tab writes it already),
    /// or one whose library offers nothing the pane shows.
    let resolve (name: string) (value: obj) : Displayed option =
        if isNull value || ownPath value then
            None
        elif isUncertain value then
            budget name value
        else
            match Hosting.Resolve(value, context, includeToString = false) with
            | null -> None
            | bundle ->
                let picked = Hosting.Pick(bundle, accepts)

                if not picked.HasValue then
                    None
                else
                    match picked.Value.Value with
                    | :? string as text -> Some { Name = name; Mime = picked.Value.Key; Bytes = Text.Encoding.UTF8.GetBytes text }
                    | :? (byte[]) as bytes -> Some { Name = name; Mime = picked.Value.Key; Bytes = bytes }
                    | _ -> None

    /// Reads the formatters an assembly the session references declares, once each, as the spec
    /// asks of a host before it resolves: those of the references loaded by now. One not loaded
    /// yet is read when a later run has loaded it; `Resolve` reads every loaded assembly anyway.
    type Scanner(references: string seq) =
        let pending = Collections.Generic.HashSet<string>(references |> Seq.map Path.GetFullPath, StringComparer.Ordinal)

        member _.Scan() =
            if pending.Count > 0 then
                for a in AppDomain.CurrentDomain.GetAssemblies() do
                    let at = try (if a.IsDynamic then "" else a.Location) with _ -> ""

                    if at <> "" && pending.Remove(Path.GetFullPath at) then
                        try Hosting.Scan a |> ignore with _ -> ()

/// A script's `#load "prelude.fsx"`, the project's generated prelude.
let private preludeLoad = Regex(@"^[ \t]*#load[ \t]+""prelude\.fsx""[ \t]*\r?$", RegexOptions.Multiline)

/// The prelude's bindings of tables: `let mutable <binding>: <Type>[] = Tambour.Data.Bound.rows<Type> "<table>"`,
/// or for a table with uncertain columns `… rows<Raw.Type> "<table>" |> Measured.<binding>`.
let private preludeBinding =
    Regex(
        @"^[ \t]*let mutable (?<binding>\S+|``[^`]+``): (?<type>\S+)\[\] = Tambour\.Data\.Bound\.rows<(?<raw>\S+)> (?<table>""(?:[^""\\]|\\.)*"")(?: \|> (?<measure>Measured\.(?:``[^`]+``|\S+)))?",
        RegexOptions.Multiline
    )

/// An F# interactive session over Marey's assemblies, the table binder and the stated
/// references, with `TAMBOUR` defined so a project's prelude reads the tables the app sent.
/// Output the script writes goes to the console, which the worker points at the host; the
/// session's own echo is off, and its errors come back as diagnostics.
type Session(references: string seq) =
    let marey =
        Directory.GetFiles(AppContext.BaseDirectory, "Marey*.dll") |> Array.sort

    // RichDisplay too, so a script can register a display for a type it cannot change.
    let own =
        [| Path.Combine(AppContext.BaseDirectory, "Tambour.Data.dll")
           Path.Combine(AppContext.BaseDirectory, "RichDisplay.dll") |]

    let scanner = Displays.Scanner(Seq.concat [ Seq.ofArray marey; Seq.ofArray own; references ] |> Array.ofSeq)

    let argv =
        Array.append
            // FS3566: a prelude evaluated again leaves the session holding each version of its
            // record types, and FSI takes the newest, which is the one meant.
            [| "fsi.exe"; "--noninteractive"; "--nologo"; "--quiet"; "--gui-"; "--optimize+"; "--define:TAMBOUR"; "--nowarn:3566" |]
            (Seq.concat [ Seq.ofArray marey; Seq.ofArray own; references ] |> Seq.map (fun r -> "-r:" + r) |> Array.ofSeq)

    let fsi =
        FsiEvaluationSession.Create(
            FsiEvaluationSession.GetDefaultConfiguration(),
            argv,
            new StringReader(""),
            TextWriter.Null,
            TextWriter.Null,
            collectible = false
        )

    let bound () =
        fsi.GetBoundValues()
        |> List.map (fun b -> b.Name, b.Value.ReflectionValue)

    /// The values a script binds, as the variables tab shows them: those whose names its text
    /// has, so a binding taken out of the script is not shown though the session still holds it,
    /// in the order the text first names them. Each value is written as F# Interactive writes it,
    /// cut to one short line; a figure is pointed to rather than written out.
    let variables (text: string) : (VariableInfo * obj)[] =
        let context = FSharp.Compiler.Symbols.FSharpDisplayContext.Empty.WithShortTypeNames true

        let short (s: string) =
            let one = Regex.Replace(s, @"\s+", " ").Trim()
            if one.Length > 160 then one.Substring(0, 159) + "…" else one

        let written (value: obj) (t: Type) =
            try
                match value with
                | null -> "null"
                | :? Figure -> "a figure: in the figure list"
                // How many, first: the value shows only the first few.
                | :? Array as a -> short ($"{a.Length} items: " + fsi.FormatValue(value, t))
                | _ -> short (fsi.FormatValue(value, t))
            with e ->
                $"not shown: {e.Message}"

        fsi.GetBoundValues()
        |> List.choose (fun b ->
            let at = Regex.Match(text, @"(?<![\w.])" + Regex.Escape b.Name + @"(?![\w'])")

            if at.Success && not (b.Name.StartsWith "__") then
                let typeName = try b.Value.FSharpType.Format context with _ -> b.Value.ReflectionType.Name
                Some(at.Index, ({ Name = b.Name; Type = typeName; Value = written b.Value.ReflectionValue b.Value.ReflectionType }, b.Value.ReflectionValue))
            else
                None)
        |> List.sortBy fst
        |> List.map snd
        |> Array.ofList

    /// The prelude last evaluated, and the version of each table its bindings last read.
    let mutable prelude: string = null
    let mutable readVersions: Map<string, int> = Map.empty

    let failedWith (diagnostics: FSharpDiagnostic[]) (e: exn option) (where: string) =
        let ds = diagnostics |> Array.map diagnostic |> Array.map (fun d -> { d with Message = $"{where}: {d.Message}" })
        let compiled = ds |> Array.forall (fun d -> d.Severity <> "error")

        // A prelude that compiled and threw: a problem met while running, at no line of the script.
        let thrown =
            match e with
            | Some e when compiled ->
                let d = runtimeDiagnostic null e
                [| { d with Message = $"{where}: {d.Message}" } |]
            | _ -> [||]

        Array.append ds thrown, e |> Option.map (fun e -> $"{where}: {e.Message}")

    /// Brings the project's prelude up to date for a script beside it, which has its tables
    /// whether or not it loads it itself: evaluated and opened when its text changed, and otherwise
    /// each table binding that the app has sent new columns for read again. A script's own `#load`
    /// line is then blanked, its line kept, so it is not compiled again.
    let withPrelude (text: string) (path: string) =
        let m = if isNull text then Match.Empty else preludeLoad.Match text
        let file = if String.IsNullOrEmpty path then null else Path.Combine(Path.GetDirectoryName(Path.GetFullPath path), "prelude.fsx")

        if isNull file || not (File.Exists file) || Path.GetFileName path = "prelude.fsx" then
            Ok(text, false)
        else
            // The line's text goes and its line stays, so the script's lines are where they were.
            let blanked =
                if m.Success then text.Remove(m.Index, m.Length).Insert(m.Index, (if m.Value.EndsWith "\r" then "\r" else ""))
                else text
            let current = File.ReadAllText file
            let bindings =
                [ for b in preludeBinding.Matches current ->
                      let raw, table, measure = b.Groups.["raw"].Value, b.Groups.["table"].Value, b.Groups.["measure"]
                      let read = $"Tambour.Data.Bound.rows<Prelude.{raw}> {table}"
                      b.Groups.["binding"].Value, (if measure.Success then $"{read} |> Prelude.{measure.Value}" else read), table ]
            let tableOf (literal: string) = Regex.Unescape(literal.Substring(1, literal.Length - 2))
            let versions () = bindings |> List.map (fun (_, _, t) -> t, Tambour.Data.Bound.version (tableOf t)) |> Map.ofList

            if current <> prelude then
                match fsi.EvalScriptNonThrowing file with
                | Choice1Of2 _, ds when ds |> Array.forall (fun d -> d.Severity <> FSharpDiagnosticSeverity.Error) ->
                    // Opened for every script after it, this version over any before.
                    fsi.EvalInteractionNonThrowing "open Prelude" |> ignore
                    prelude <- current
                    readVersions <- versions ()
                    Ok(blanked, true)
                | Choice2Of2 e, ds -> Error(failedWith ds (Some e) "prelude.fsx")
                | _, ds -> Error(failedWith ds None "prelude.fsx")
            else
                let now = versions ()

                let stale =
                    bindings
                    |> List.filter (fun (_, _, t) -> Map.tryFind t now <> Map.tryFind t readVersions)

                let rebind =
                    stale
                    |> List.map (fun (binding, read, _) -> $"Prelude.Tables.{binding} <- {read}")
                    |> String.concat "\n"

                if rebind = "" then
                    Ok(blanked, false)
                else
                    match fsi.EvalInteractionNonThrowing(rebind) with
                    | Choice1Of2 _, _ ->
                        readVersions <- now
                        Ok(blanked, false)
                    | Choice2Of2 e, ds -> Error(failedWith ds (Some e) "reading the tables")

    /// Evaluates a script. A figure is what this run bound: a name it bound anew, or bound to a
    /// different value than before. A figure a run no longer binds is therefore no longer
    /// found, though the session still holds it.
    member _.Run(text: string, path: string) : Run =
        let clock = Stopwatch.StartNew()

        match withPrelude text path with
        | Error(diagnostics, exn) ->
            { Found = []
              Diagnostics = diagnostics
              Exception = exn
              Ok = false
              Prelude = true
              Variables = [||]
              Displays = [||]
              Elapsed = clock.Elapsed }
        | Ok(text, preludeEvaluated) ->

        let before = bound () |> dict
        let path = if String.IsNullOrEmpty path then "script.fsx" else path
        let result, diagnostics = fsi.EvalInteractionNonThrowing(text, path)
        let tables = Tambour.Data.Prelude.tablesIn prelude
        let diagnostics = diagnostics |> Array.map diagnostic |> Array.map (fun d -> { d with Message = Tambour.Data.Prelude.hint tables d.Message })

        let compiled = diagnostics |> Array.forall (fun d -> d.Severity <> "error")

        // A script that does not compile also comes back as an exception, FSI's sentence that
        // the errors stopped it, which says nothing the diagnostics do not.
        let thrown =
            match result with
            | Choice2Of2 e when compiled -> Some e
            | _ -> None

        let exn = thrown |> Option.map (fun e -> e.Message)

        // What it met while it ran is listed with what the compiler found, at the script's line.
        let diagnostics =
            match thrown with
            | Some e -> Array.append diagnostics [| runtimeDiagnostic path e |]
            | None -> diagnostics

        let ok = compiled && (match result with Choice1Of2 _ -> true | Choice2Of2 _ -> false)

        let found =
            if not ok then
                []
            else
                let fresh =
                    bound ()
                    |> List.filter (fun (name, value) ->
                        not (isNull value)
                        && (match before.TryGetValue name with
                            | true, old -> not (obj.ReferenceEquals(old, value))
                            | _ -> true))
                    |> List.choose (fun (name, value) -> asLive value |> Option.map (fun l -> { Name = name; Live = l }))

                let it, named = fresh |> List.partition (fun f -> f.Name = "it")
                named @ it

        let bound = if ok then variables text else [||]

        let displays =
            if bound.Length = 0 then
                [||]
            else
                scanner.Scan()
                bound |> Array.choose (fun (v, value) -> Displays.resolve v.Name value)

        { Found = found
          Diagnostics = explainNuget text (ok || sdkInstalled ()) ok diagnostics
          Exception = exn
          Ok = ok
          Prelude = preludeEvaluated
          Variables = Array.map fst bound
          Displays = displays
          Elapsed = clock.Elapsed }

    /// Evaluates the prelude, then the warm-up, and hands back the warm-up's figure for the
    /// worker to lay out once. Throws when either fails, since a worker without its prelude is
    /// no worker.
    member _.Start(prelude: string) : Live =
        let evaluate (label: string) (code: string) =
            if not (String.IsNullOrWhiteSpace code) then
                match fsi.EvalInteractionNonThrowing(code, label) with
                | Choice2Of2 e, ds ->
                    let messages = ds |> Array.map (fun d -> d.ToString())
                    failwithf "the %s failed: %s %s" label e.Message (String.Join(" ", messages))
                | _ -> ()

        evaluate "prelude" prelude
        evaluate "warm-up" warmup

        match fsi.EvalExpressionNonThrowing "__TambourWarmup.figure" with
        | Choice1Of2(Some v), _ ->
            match asLive v.ReflectionValue with
            | Some l -> l
            | None -> failwith "the warm-up's figure is not a figure"
        | _ -> failwith "the warm-up bound no figure"
