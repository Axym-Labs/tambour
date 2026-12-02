/// The figure list: every figure each run drew, newest first, kept as the picture it first drew
/// so that it outlives the run that made it. The figures of the last good run are the worker's
/// and stay live; the earlier ones are pictures only.
module Tambour.Gallery

open System
open System.IO
open SkiaSharp

/// One figure of one run, as it first drew.
type Entry =
    { Id: int
      /// The run it came from, counted from 1 in its workspace.
      Run: int
      /// Its place among the figures its run bound, as the worker numbers them.
      Figure: int
      /// Its name in the script.
      Name: string
      /// The script's name when it ran.
      Script: string
      At: DateTime
      /// The size it was laid out at, in the figure's px.
      Width: float
      Height: float
      /// The picture, as a PNG at the window's scaling when it was drawn.
      Png: byte[] }

/// An entry as the list shows it, with all its drawing takes from outside it: whether it is one
/// of the worker's figures, and the look it is drawn in. The list's item template keeps the first
/// closure it is given, so whatever changes must come through here to be drawn anew.
type Listed =
    { Entry: Entry
      Live: bool
      Look: Palette.Look }

/// A workspace's figure list.
type Gallery =
    { /// Newest first: the last run's figures at the top, in the order they were bound.
      Entries: Entry list
      /// The last run that went well, whose figures are the worker's; 0 before any.
      Run: int
      /// The id the next entry takes.
      Next: int
      /// An earlier run's figure on screen, by id; none while the figure on screen is live.
      Viewing: int option
      /// How many entries are kept; the oldest go first.
      Keep: int }

/// How many figures a list keeps unless told otherwise.
[<Literal>]
let DefaultKeep = 100

let empty =
    { Entries = []
      Run = 0
      Next = 1
      Viewing = None
      Keep = DefaultKeep }

/// Whether an entry is one of the worker's figures, which the pane drives, rather than a picture.
let isLive (g: Gallery) (e: Entry) = e.Run = g.Run

/// The entries as the list shows them, in a look.
let listed (look: Palette.Look) (g: Gallery) =
    g.Entries |> List.map (fun e -> { Entry = e; Live = e.Run = g.Run; Look = look })

/// A run went well: its figures are the live ones from now on, the last run's become pictures,
/// and the figure on screen is the new run's.
let startRun (g: Gallery) =
    { g with Run = g.Run + 1; Viewing = None }

/// The entry an id names.
let tryFind (id: int) (g: Gallery) = g.Entries |> List.tryFind (fun e -> e.Id = id)

/// A picture of the live run's figure added, in its place among that run's. A picture of an
/// earlier run arriving late is let go. Where the newest earlier entry of the same name drew
/// the very same pixels, that one goes, so a script saved again unchanged does not fill the list.
let add (shot: Entry) (g: Gallery) =
    if shot.Run <> g.Run then
        g
    else
        let entry = { shot with Id = g.Next }

        let older =
            g.Entries
            |> List.tryFind (fun e -> e.Run < entry.Run && e.Name = entry.Name)
            |> Option.filter (fun e -> e.Png = entry.Png)

        let entries =
            match older with
            | Some o -> g.Entries |> List.filter (fun e -> e.Id <> o.Id)
            | None -> g.Entries

        let before, after =
            entries |> List.partition (fun e -> e.Run = entry.Run && e.Figure < entry.Figure)

        let entries = before @ [ entry ] @ after
        let kept = List.truncate (max 1 g.Keep) entries

        let viewing =
            g.Viewing |> Option.filter (fun id -> kept |> List.exists (fun e -> e.Id = id))

        { g with
            Entries = kept
            Next = g.Next + 1
            Viewing = viewing }

/// The place in the list of the figure on screen: the earlier one viewed, or the live one the
/// worker shows (`selected`, its place in the run).
let shownIndex (selected: int) (g: Gallery) =
    match g.Viewing with
    | Some id -> g.Entries |> List.tryFindIndex (fun e -> e.Id = id)
    | None -> g.Entries |> List.tryFindIndex (fun e -> e.Run = g.Run && e.Figure = selected)

/// An entry taken off the list. Where it was on screen, the one that took its place in the list
/// is shown instead, or the one before it at the end; the answer says which, if any.
let remove (id: int) (selected: int) (g: Gallery) : Gallery * Entry option =
    match g.Entries |> List.tryFindIndex (fun e -> e.Id = id) with
    | None -> g, None
    | Some i ->
        let shown = shownIndex selected g = Some i
        let entries = g.Entries |> List.removeAt i
        let next = { g with Entries = entries; Viewing = g.Viewing |> Option.filter ((<>) id) }

        if shown then
            next, List.tryItem (min i (entries.Length - 1)) entries
        else
            next, None

/// Every entry taken off the list. The live figure stays on screen: it is the script's.
let clear (g: Gallery) = { g with Entries = []; Viewing = None }

/// A scene drawn as the pane draws it, on the export's white, at a scaling, as a PNG.
let render (scale: float) (extent: Marey.Extent<Marey.px>) (node: Marey.Node) : byte[] =
    let width = max 1 (int (Math.Ceiling(float extent.Width * scale)))
    let height = max 1 (int (Math.Ceiling(float extent.Height * scale)))
    use surface = SKSurface.Create(SKImageInfo(width, height, SKColorType.Rgba8888, SKAlphaType.Premul))
    let canvas = surface.Canvas
    canvas.Clear SKColors.White
    canvas.Scale(float32 scale)
    use measurer = new Marey.SkiaTextMeasurer()
    let painter = Marey.SkiaPainter(canvas, measurer, true, None, outlines = true)
    painter.Draw(Marey.SkiaPainter.RootTransform extent, node)
    canvas.Flush()
    use image = surface.Snapshot()
    use data = image.Encode(SKEncodedImageFormat.Png, 100)
    data.ToArray()

/// A file name for an entry's picture: its script's and its own, without what a file name
/// cannot hold.
let fileName (e: Entry) =
    let script = Path.GetFileNameWithoutExtension e.Script
    let raw = if String.IsNullOrEmpty script || script = e.Name then e.Name else $"{script}-{e.Name}"
    let bad = Path.GetInvalidFileNameChars()
    String(raw |> Seq.map (fun c -> if Array.contains c bad then '_' else c) |> Array.ofSeq) + ".png"

/// Every entry's picture written into a folder, run by run in the order bound, each named after its script, its
/// figure and its run, so that no two take one name and none replaces a file already there: the
/// files written.
let saveAll (folder: string) (g: Gallery) : string list =
    Directory.CreateDirectory folder |> ignore

    [ for e in g.Entries |> List.sortBy (fun e -> e.Run, e.Figure) do
          let stem = Path.GetFileNameWithoutExtension(fileName e) + $"-run{e.Run}"
          let mutable path = Path.Combine(folder, stem + ".png")
          let mutable n = 2

          while File.Exists path do
              path <- Path.Combine(folder, $"{stem}-{n}.png")
              n <- n + 1

          File.WriteAllBytes(path, e.Png)
          path ]

