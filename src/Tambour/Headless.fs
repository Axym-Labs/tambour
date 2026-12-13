/// `tambour --run <bundle.tambour> [--script <name.fsx>] [--out <dir>] [--format png,pdf,svg]
/// [--size <w>x<h>] [--update-thumbnail]`: a workspace's script run without the window. Its tables are read, declared and
/// given their prelude as the app does when it opens the workspace, and sent to the session as the
/// app sends them to a worker; the script runs in the worker's session; what it prints goes to
/// stdout; every figure it binds, as the figure list would show it, is exported as the app exports,
/// at the workspace's Skia settings. Diagnostics, and what was written, go to stderr. The exit
/// code is 0 when the script ran and every figure was written, 1 when it did not, 2 for arguments
/// that do not read.
///
/// The bundle is read, never written, unless `--update-thumbnail` asks for its thumbnail to be the
/// script's first figure, as a save in the app makes it the figure shown: then it is written as the
/// app writes it, and only if no Tambour has it open.
module Tambour.Headless

open System
open System.IO
open Marey
open Tambour.Data

/// What `--run` was asked to do.
type Options =
    { /// The `.tambour` file, or a workspace's directory.
      Workspace: string
      /// The script to run, by its name in the workspace; none for the one the workspace has in front.
      Script: string option
      /// Where the figures go.
      Out: string
      /// The formats each figure is written in: png, pdf, svg.
      Formats: string list
      /// The size figures are laid out and exported at, in px: the export dialog's default.
      Width: float
      Height: float
      /// Whether the bundle's thumbnail is made the first figure, and the bundle written for it.
      UpdateThumbnail: bool }

let formats = [ "png"; "pdf"; "svg" ]

/// The arguments after `--run`, read; or why they do not read.
let parse (args: string list) : Result<Options, string> =
    let number (s: string) =
        match Double.TryParse(s, Globalization.NumberStyles.Float, Globalization.CultureInfo.InvariantCulture) with
        | true, v when v > 0.0 && Double.IsFinite v -> Some v
        | _ -> None

    let rec go (o: Options) =
        function
        | [] -> Ok o
        | "--script" :: name :: rest -> go { o with Script = Some name } rest
        | "--out" :: dir :: rest -> go { o with Out = dir } rest
        | "--format" :: list :: rest ->
            let asked = list.Split([| ',' |], StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries) |> Array.map (fun f -> f.ToLowerInvariant()) |> List.ofArray

            match asked |> List.filter (fun f -> not (List.contains f formats)) with
            | [] when not asked.IsEmpty -> go { o with Formats = List.distinct asked } rest
            | [] -> Error "--format needs one or more of png, pdf, svg"
            | other :: _ -> Error $"--format {other}: png, pdf and svg are written"
        | "--size" :: size :: rest ->
            match size.ToLowerInvariant().Split 'x' with
            | [| w; h |] ->
                match number w, number h with
                | Some w, Some h -> go { o with Width = w; Height = h } rest
                | _ -> Error $"--size {size}: a width and height in px, as 800x500"
            | _ -> Error $"--size {size}: a width and height in px, as 800x500"
        | "--update-thumbnail" :: rest -> go { o with UpdateThumbnail = true } rest
        | [ flag ] when flag.StartsWith "--" -> Error $"{flag} needs a value"
        | other :: _ -> Error $"{other}: not an option of --run"

    match args with
    | workspace :: rest when not (workspace.StartsWith "-") ->
        go
            { Workspace = workspace
              Script = None
              Out = "."
              Formats = [ "png" ]
              Width = 800.0
              Height = 500.0
              UpdateThumbnail = false }
            rest
    | _ -> Error "--run needs a .tambour file or a workspace's directory"

/// A binding's name as a file's: backticks gone, and what a file name cannot hold replaced.
let fileName (binding: string) =
    let name = binding.Trim('`')
    let invalid = Set.ofArray (Path.GetInvalidFileNameChars()) |> Set.add '/' |> Set.add '\\' |> Set.add ':'
    let name = String(name |> Seq.map (fun c -> if invalid.Contains c then '_' else c) |> Array.ofSeq)
    if String.IsNullOrWhiteSpace name || name = "." || name = ".." then "figure" else name

/// A diagnostic as a compiler writes it: `file(line,col): error FS0001: message`.
let private written (file: string) (d: Tambour.Protocol.Diagnostic) =
    let code = if String.IsNullOrEmpty d.Code then "" else $" {d.Code}"
    $"{file}({d.StartLine},{d.StartColumn + 1}): {d.Severity}{code}: {d.Message}"

/// The workspace's directory: a bundle unpacked into a directory of this run's own, which is
/// removed after, or a directory as it is.
let private workspaceOf (path: string) : Result<string * (unit -> unit), string> =
    let path = Path.GetFullPath path

    if Directory.Exists path then
        Ok(path, ignore)
    elif not (File.Exists path) then
        Error $"{path}: no such file"
    elif not (Bundle.isBundle path) then
        Error $"{Path.GetFileName path}: not a {Bundle.Extension} file or a workspace's directory"
    else
        let dir = Path.Combine(Path.GetTempPath(), $"tambour-run-{Environment.ProcessId}-{Guid.NewGuid():N}")

        let remove () =
            try
                Directory.Delete(dir, true)
            with _ ->
                ()

        match Bundle.unpack path dir with
        | Ok() ->
            Project.makeWorkspace dir
            Ok(dir, remove)
        | Error why ->
            remove ()
            Error $"{Path.GetFileName path}: {why}"

/// Runs a workspace's script as `options` say; the exit code.
let run (options: Options) : int =
    let stderr (line: string) = Console.Error.WriteLine line

    if options.UpdateThumbnail && Directory.Exists options.Workspace then
        stderr $"tambour --run: --update-thumbnail: only a {Bundle.Extension} file has a thumbnail"
        1
    else

    match workspaceOf options.Workspace with
    | Error why ->
        stderr $"tambour --run: {why}"
        1
    | Ok(dir, cleanUp) ->
        try
            let settings = Project.read dir
            let names = Project.scripts dir

            let script =
                match options.Script with
                | Some name -> Path.GetFileName name
                | None -> Path.GetFileName (Project.resolve dir).Script

            match Array.contains script names with
            | false ->
                let have = if names.Length = 0 then "it has none" else "it has " + String.Join(", ", names)
                stderr $"tambour --run: the workspace has no script {script}; {have}"
                1
            | true ->

            // The tables as the app reads them when it opens the workspace: declared, their
            // prelude written, and their columns sent as a worker takes them.
            let tables, unread = Tables.load dir

            match unread with
            | why :: _ ->
                stderr $"tambour --run: a table did not read: {why}"
                1
            | [] ->

            let tables = tables |> List.map (fun s -> { s with Table = Project.declare settings s.Table })
            if not tables.IsEmpty then Tables.writePrelude dir tables |> ignore

            for s in tables do
                match Tables.request s.Table with
                | Tambour.Protocol.Request.Table t ->
                    use stream = new MemoryStream(t.Bytes)

                    match Arrow.read t.Name stream with
                    | Ok table -> Bound.set table
                    | Error why -> failwith $"the table {t.Name} did not read back: {why}"
                | _ -> ()

            let skia =
                match settings with
                | Some s -> s.Skia
                | None -> (Project.defaults script).Skia

            let session = Evaluation.Session([||])
            session.Start Evaluation.prelude |> ignore

            let path = Path.Combine(dir, script)
            let result = session.Run(File.ReadAllText path, path)
            Console.Out.Flush()

            for d in result.Diagnostics do
                stderr (written script d)

            match result.Exception with
            | Some e -> stderr $"{script}: the script threw: {e}"
            | None -> ()

            if not result.Ok then
                if result.Diagnostics.Length = 0 && result.Exception.IsNone then stderr $"{script}: the script did not run"
                1
            else
                let out = Path.GetFullPath options.Out
                Directory.CreateDirectory out |> ignore
                let extent: Extent<px> = { Width = options.Width * 1.0<px>; Height = options.Height * 1.0<px> }

                let failures =
                    [ for found in result.Found do
                          for format in options.Formats do
                              let file = Path.Combine(out, $"{fileName found.Name}.{format}")

                              let bytes =
                                  try
                                      let figure = Live.view found.Live (Live.initAt extent found.Live)
                                      Evaluation.render skia format extent figure
                                  with e ->
                                      Error e.Message

                              match bytes with
                              | Ok bytes ->
                                  File.WriteAllBytes(file, bytes)
                                  stderr $"wrote {file}"
                              | Error why ->
                                  stderr $"{found.Name}: not written as {format}: {why}"
                                  yield found.Name ]

                let thumbnail =
                    if not options.UpdateThumbnail then
                        true
                    else
                        match result.Found with
                        | [] ->
                            stderr $"--update-thumbnail: {script} binds no figure; the thumbnail is left as it was"
                            false
                        | first :: _ ->
                            let png =
                                try
                                    Evaluation.render skia "png" extent (Live.view first.Live (Live.initAt extent first.Live))
                                with e ->
                                    Error e.Message

                            match png |> Result.bind (Bundle.updateThumbnail options.Workspace) with
                            | Ok true ->
                                stderr $"wrote the thumbnail of {Path.GetFullPath options.Workspace}: {first.Name}"
                                true
                            | Ok false ->
                                stderr $"the thumbnail of {Path.GetFileName options.Workspace} is {first.Name} already"
                                true
                            | Error why ->
                                stderr $"--update-thumbnail: {why}; the thumbnail is left as it was"
                                false

                if failures.IsEmpty && thumbnail then 0 else 1
        finally
            cleanUp ()
