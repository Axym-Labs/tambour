/// A project is a directory: its `*.fsx` scripts, its tables, and a settings file holding what the
/// window needs to open it again, which script was open, the Skia settings the figures are measured
/// and exported with, and the Marey the scripts were last run on. A single `.fsx` opens without one.
///
/// A workspace's directory has its tables in `tables/` and its settings in `workspace.json`, laid
/// out as a single file of Tambour's own would hold them. A project folder from before, its tables
/// beside its scripts and its settings in `project.json`, opens and saves as it is.
module Tambour.Project

open System
open System.IO
open System.Text.Json
open Tambour.Protocol

[<Literal>]
let FileName = "project.json"

[<Literal>]
let WorkspaceFile = "workspace.json"

[<Literal>]
let TablesDirectory = "tables"

/// Whether a directory is laid out as a workspace rather than as a project folder from before.
let isWorkspace (directory: string) =
    File.Exists(Path.Combine(directory, WorkspaceFile)) || Directory.Exists(Path.Combine(directory, TablesDirectory))

/// Lays a directory out as a workspace: its tables' directory made.
let makeWorkspace (directory: string) =
    Directory.CreateDirectory(Path.Combine(directory, TablesDirectory)) |> ignore

/// Where the directory's tables are.
let tablesIn (directory: string) =
    if isWorkspace directory then Path.Combine(directory, TablesDirectory) else directory

/// A table's file, from the directory and with `/` between, as the prelude names it: in `tables/`
/// in a workspace, beside the scripts in a project folder.
let tableFile (directory: string) (file: string) =
    if isWorkspace directory then $"{TablesDirectory}/{file}" else file

let private settingsPath (directory: string) =
    Path.Combine(directory, (if isWorkspace directory then WorkspaceFile else FileName))

/// A column's width, as dragged in the grid.
type ColumnWidth = { Column: string; Width: float }

/// How a table's columns were shown: the widths dragged, the columns hidden and those collapsed,
/// by name.
type TableColumns =
    { Table: string
      Widths: ColumnWidth[]
      Hidden: string[]
      Collapsed: string[] }

/// A float column's uncertainty, as `Tambour.Data.Uncertainty.toNode` writes it: kept here for a
/// table in CSV, which has no place for it, and in the field's metadata for one in Arrow.
type ColumnUncertainty =
    { Table: string
      Column: string
      Declaration: Nodes.JsonObject }

/// What `project.json` holds.
type Settings =
    { /// The script that was open, by its name in the directory.
      Script: string
      /// The Marey the project's scripts were last run on.
      Marey: string
      Skia: SkiaSettings
      /// Where the divider between the script and the figure is, as a fraction of the width.
      Split: float
      /// The height of the panel under the script, in px; 0 for the app's own.
      Bottom: float
      /// How each table's columns are shown; none in a file from before.
      Columns: TableColumns[]
      /// The uncertainties declared for the columns of the tables kept as CSV; none in a file from
      /// before.
      Uncertainty: ColumnUncertainty[]
      /// The scripts open as tabs, by name, in their order; `Script` is the one in front. None in a
      /// file from before, which had one script open.
      Open: string[]
      /// The tables whose tabs are closed, by name; none in a file from before.
      Closed: string[] }

/// The Marey this app runs scripts on.
let mareyVersion =
    let assembly = typeof<Marey.Figure>.Assembly

    match assembly.GetCustomAttributes(typeof<Reflection.AssemblyInformationalVersionAttribute>, false) with
    | [| :? Reflection.AssemblyInformationalVersionAttribute as v |] -> v.InformationalVersion.Split('+').[0]
    | _ -> string (assembly.GetName().Version)

let defaults (script: string) =
    { Script = script
      Marey = mareyVersion
      Skia = { Dpi = float Marey.Space.screenDpi; FontFiles = [||] }
      Split = 0.5
      Bottom = 0.0
      Columns = [||]
      Uncertainty = [||]
      Open = [||]
      Closed = [||] }

let private json = JsonSerializerOptions(WriteIndented = true)

/// The project's settings, if it has a readable `project.json`.
let read (directory: string) : Settings option =
    let path = settingsPath directory

    if File.Exists path then
        try
            match JsonSerializer.Deserialize<Settings>(File.ReadAllText path, json) with
            | s when isNull (box s) -> None
            | s ->
                Some
                    { s with
                        Skia = (if isNull (box s.Skia) then (defaults s.Script).Skia else s.Skia)
                        Columns = (if isNull s.Columns then [||] else s.Columns)
                        Uncertainty = (if isNull s.Uncertainty then [||] else s.Uncertainty)
                        Open = (if isNull s.Open then [||] else s.Open)
                        Closed = (if isNull s.Closed then [||] else s.Closed) }
        with _ ->
            None
    else
        None

/// The declarations of the tables' columns kept here, for tables kept as CSV.
let uncertaintiesOf (tables: Tambour.Data.Table seq) : ColumnUncertainty[] =
    [| for t in tables do
           for c in t.Columns do
               match c.Uncertainty with
               | Some u -> { Table = t.Name; Column = c.Name; Declaration = Tambour.Data.Uncertainty.toNode u }
               | None -> () |]

/// A table with the declarations kept for it here put on its columns, where its file has none.
let declare (settings: Settings option) (table: Tambour.Data.Table) : Tambour.Data.Table =
    match settings with
    | Some s when s.Uncertainty.Length > 0 ->
        { table with
            Columns =
                table.Columns
                |> List.map (fun c ->
                    match c.Uncertainty, c.Values with
                    | None, Tambour.Data.Floats _ ->
                        s.Uncertainty
                        |> Array.tryFind (fun d -> d.Table = table.Name && d.Column = c.Name)
                        |> Option.bind (fun d -> Tambour.Data.Uncertainty.ofNode d.Declaration)
                        |> fun u -> { c with Uncertainty = u }
                    | _ -> c) }
    | _ -> table

let write (directory: string) (settings: Settings) =
    File.WriteAllText(settingsPath directory, JsonSerializer.Serialize(settings, json))

/// The project's scripts, by name: not the prelude Tambour writes for its tables, which a script
/// loads but no one writes.
let scripts (directory: string) : string[] =
    Directory.GetFiles(directory, "*.fsx")
    |> Array.map Path.GetFileName
    |> Array.filter (fun name -> name <> Tambour.Data.Prelude.FileName)
    |> Array.sort

/// What opening a path comes to: the script to show, and the project it belongs to, if any.
type Opened =
    { Script: string
      Project: string option
      Settings: Settings option }

/// Whether a directory is a project's or a workspace's: it has their settings or tables there.
let isProject (directory: string) =
    isWorkspace directory || File.Exists(Path.Combine(directory, FileName))

/// Opens a script, or a directory as a project: the script it last had open, or its first, or a
/// new `figure.fsx`. A script in a project's directory opens in its project, with its tables.
let resolve (path: string) : Opened =
    let path = Path.GetFullPath path

    if Directory.Exists path then
        let settings = read path
        let names = scripts path

        let name =
            match settings with
            | Some s when Array.contains s.Script names -> s.Script
            | _ when names.Length > 0 -> names.[0]
            | _ -> "figure.fsx"

        { Script = Path.Combine(path, name)
          Project = Some path
          Settings = settings }
    else
        let directory = Path.GetDirectoryName path

        if isProject directory then
            { Script = path
              Project = Some directory
              Settings = read directory }
        else
            { Script = path
              Project = None
              Settings = None }
