/// The figure list's rules: what a run adds, where, what goes, and what a picture of a figure is.
[<Xunit.Collection("workers")>]
module Tambour.Tests.GalleryTests

open System
open Marey
open SkiaSharp
open Tambour
open Xunit

/// A picture of figure `figure` of run `run` whose pixels are `pixels`.
let private shot (run: int) (figure: int) (name: string) (pixels: byte) : Gallery.Entry =
    { Id = 0
      Run = run
      Figure = figure
      Name = name
      Script = "figure.fsx"
      At = DateTime(2026, 12, 1, 12, 0, 0)
      Width = 640.0
      Height = 400.0
      Png = [| pixels |] }

let private names (g: Gallery.Gallery) =
    g.Entries |> List.map (fun e -> $"{e.Run}:{e.Name}")

[<Fact>]
let ``each run's figures go on top, newest run first, in the order the run bound them`` () =
    let g = Gallery.empty |> Gallery.startRun "figure.fsx"
    // The pictures arrive as they are drawn, which need not be the order bound.
    let g = g |> Gallery.add (shot 1 1 "b" 1uy) |> Gallery.add (shot 1 0 "a" 2uy)
    Assert.Equal<string list>([ "1:a"; "1:b" ], names g)
    let g = g |> Gallery.startRun "figure.fsx" |> Gallery.add (shot 2 1 "b" 3uy) |> Gallery.add (shot 2 0 "a" 4uy)
    Assert.Equal<string list>([ "2:a"; "2:b"; "1:a"; "1:b" ], names g)
    Assert.True(g.Entries |> List.take 2 |> List.forall (Gallery.isLive g))
    // Without the history, the list shows the last run alone.
    Assert.Equal<string list>([ "2:a"; "2:b" ], Gallery.visible "figure.fsx" g |> List.map (fun e -> $"{e.Run}:{e.Name}"))
    Assert.False(g.Entries |> List.skip 2 |> List.exists (Gallery.isLive g))
    Assert.Equal(4, g.Entries |> List.map (fun e -> e.Id) |> List.distinct |> List.length)

[<Fact>]
let ``a figure that draws the same as its last picture replaces it, one that changed is kept beside it`` () =
    let g = Gallery.empty |> Gallery.startRun "figure.fsx" |> Gallery.add (shot 1 0 "a" 1uy) |> Gallery.add (shot 1 1 "b" 1uy)
    // Saved again unchanged: still one of each, now the newest run's.
    let g = g |> Gallery.startRun "figure.fsx" |> Gallery.add (shot 2 0 "a" 1uy) |> Gallery.add (shot 2 1 "b" 1uy)
    Assert.Equal<string list>([ "2:a"; "2:b" ], names g)
    // `b` changed: both of its pictures stay; `a` did not.
    let g = g |> Gallery.startRun "figure.fsx" |> Gallery.add (shot 3 0 "a" 1uy) |> Gallery.add (shot 3 1 "b" 9uy)
    Assert.Equal<string list>([ "3:a"; "3:b"; "2:b" ], names g)
    // Only the newest earlier picture of a name is compared: `b` back as it was two runs ago is new.
    let g = g |> Gallery.startRun "figure.fsx" |> Gallery.add (shot 4 1 "b" 1uy)
    Assert.Equal<string list>([ "4:b"; "3:a"; "3:b"; "2:b" ], names g)

[<Fact>]
let ``a picture of a run already past is let go, and the list keeps its newest`` () =
    let g = { Gallery.empty with Keep = 3 } |> Gallery.startRun "figure.fsx" |> Gallery.startRun "figure.fsx"
    Assert.Same(g, Gallery.add (shot 1 0 "late" 1uy) g)
    let g = [ 0..4 ] |> List.fold (fun g i -> g |> Gallery.add (shot 2 i $"f{i}" (byte i))) g
    Assert.Equal<string list>([ "2:f0"; "2:f1"; "2:f2" ], names g)

[<Fact>]
let ``deleting the figure shown shows the one that took its place, and clearing keeps the live figure`` () =
    // In the history, where every run's figures are listed.
    let g = { Gallery.empty with History = true } |> Gallery.startRun "figure.fsx" |> Gallery.add (shot 1 0 "a" 1uy) |> Gallery.add (shot 1 1 "b" 2uy)
    let g = g |> Gallery.startRun "figure.fsx" |> Gallery.add (shot 2 0 "a" 3uy)
    // The worker shows figure 0 of run 2: the list's first.
    Assert.Equal(Some 0, Gallery.shownIndex "figure.fsx" 0 g)
    let earlier = g.Entries.[1]
    let g = { g with Viewing = Some earlier.Id }
    Assert.Equal(Some 1, Gallery.shownIndex "figure.fsx" 0 g)
    let g, next = Gallery.remove earlier.Id "figure.fsx" 0 g
    Assert.Equal<string list>([ "2:a"; "1:b" ], names g)
    Assert.Equal(Some "b", next |> Option.map (fun e -> e.Name))
    Assert.Equal(None, g.Viewing)
    // The last one shown and deleted: the one before it is shown.
    let last = List.last g.Entries
    let g, next = Gallery.remove last.Id "figure.fsx" 0 { g with Viewing = Some last.Id }
    Assert.Equal(Some "a", next |> Option.map (fun e -> e.Name))
    // One not shown goes without moving what is.
    let g2, none = Gallery.remove g.Entries.[0].Id "figure.fsx" 5 g
    Assert.Equal(None, none)
    Assert.Empty g2.Entries
    let cleared = Gallery.clear { g with Viewing = Some 7 }
    Assert.Empty cleared.Entries
    Assert.Equal(None, cleared.Viewing)
    Assert.Equal(g.Run, cleared.Run)

[<Fact>]
let ``a picture is drawn as the PNG export draws the scene, at the window's scaling`` () =
    use measurer = new SkiaTextMeasurer()
    let node = Chart.toSceneWith measurer SelfCheck.extent (SelfCheck.figure ())
    use exported = SKBitmap.Decode(SkiaBackend.renderPng SelfCheck.extent node)
    use once = SKBitmap.Decode(Gallery.render 1.0 SelfCheck.extent node)
    Assert.Equal((exported.Width, exported.Height), (once.Width, once.Height))
    let mutable worst = 0

    for y in 0 .. once.Height - 1 do
        for x in 0 .. once.Width - 1 do
            let p, q = once.GetPixel(x, y), exported.GetPixel(x, y)
            worst <- List.max [ worst; abs (int p.Red - int q.Red); abs (int p.Green - int q.Green); abs (int p.Blue - int q.Blue) ]

    Assert.True(worst <= 4, $"a channel differs by {worst}/255")
    use twice = SKBitmap.Decode(Gallery.render 2.0 SelfCheck.extent node)
    Assert.Equal((2 * exported.Width, 2 * exported.Height), (twice.Width, twice.Height))

[<Fact>]
let ``a picture's file is named after its script and figure, with nothing a file name cannot hold`` () =
    Assert.Equal("figure-fig.png", Gallery.fileName (shot 1 0 "fig" 0uy))
    Assert.Equal("fig.png", Gallery.fileName { shot 1 0 "fig" 0uy with Script = "fig.fsx" })
    Assert.DoesNotContain("/", Gallery.fileName { shot 1 0 "a/b" 0uy with Script = "s.fsx" })

[<Fact>]
let ``saving all writes every picture once, by script, figure and run, beside what is there`` () =
    let g = Gallery.empty |> Gallery.startRun "figure.fsx" |> Gallery.add (shot 1 0 "a" 1uy) |> Gallery.add (shot 1 1 "b" 2uy)
    let g = g |> Gallery.startRun "figure.fsx" |> Gallery.add (shot 2 0 "a" 3uy)
    let folder = IO.Path.Combine(IO.Path.GetTempPath(), $"tambour-gallery-{Guid.NewGuid():N}")

    try
        IO.Directory.CreateDirectory folder |> ignore
        IO.File.WriteAllBytes(IO.Path.Combine(folder, "figure-a-run1.png"), [| 0uy |])
        let written = Gallery.saveAll folder g |> List.map IO.Path.GetFileName
        Assert.Equal<string list>([ "figure-a-run1-2.png"; "figure-b-run1.png"; "figure-a-run2.png" ], written)
        Assert.Equal<byte[]>([| 3uy |], IO.File.ReadAllBytes(IO.Path.Combine(folder, "figure-a-run2.png")))
        Assert.Equal<byte[]>([| 0uy |], IO.File.ReadAllBytes(IO.Path.Combine(folder, "figure-a-run1.png")))
    finally
        IO.Directory.Delete(folder, true)


/// Each script's last run is its own: a run of one script leaves another's figures its last, the
/// list shows the script in front's last run alone, and the history every figure; an earlier
/// picture viewed in the history is shown by its place there.
[<Fact>]
let ``the list shows the front script's last run, the history every run of every script`` () =
    let of' (script: string) run figure name pixels = { shot run figure name pixels with Script = script }
    let g = Gallery.empty |> Gallery.startRun "a.fsx" |> Gallery.add (of' "a.fsx" 1 0 "fig" 1uy)
    let g = g |> Gallery.startRun "b.fsx" |> Gallery.add (of' "b.fsx" 2 0 "fig" 2uy)
    let g = g |> Gallery.startRun "a.fsx" |> Gallery.add (of' "a.fsx" 3 0 "fig" 3uy)
    let shown script g = Gallery.visible script g |> List.map (fun e -> $"{e.Script}:{e.Run}")
    // b's run 2 is still b's own, though a ran since.
    Assert.Equal<string list>([ "a.fsx:3" ], shown "a.fsx" g)
    Assert.Equal<string list>([ "b.fsx:2" ], shown "b.fsx" g)
    Assert.True(Gallery.isLive g (g.Entries |> List.find (fun e -> e.Script = "b.fsx")))
    // A late picture of a's run 1 is let go; one of b's run 2 is taken.
    Assert.Same(g, Gallery.add (of' "a.fsx" 1 1 "late" 9uy) g)
    Assert.Equal(4, (Gallery.add (of' "b.fsx" 2 1 "second" 9uy) g).Entries.Length)
    let h = { g with History = true }
    Assert.Equal<string list>([ "a.fsx:3"; "b.fsx:2"; "a.fsx:1" ], shown "a.fsx" h)
    let earlier = h.Entries |> List.find (fun e -> e.Run = 1)
    Assert.Equal(Some 2, Gallery.shownIndex "a.fsx" 0 { h with Viewing = Some earlier.Id })
    Assert.Equal(Some 0, Gallery.shownIndex "a.fsx" 0 h)
    Assert.Equal(None, Gallery.shownIndex "a.fsx" 0 { Gallery.empty with History = false })
