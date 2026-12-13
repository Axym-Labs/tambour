/// Tambour as a RichDisplay library: a table shows itself to any host as HTML and as text.
module Tambour.Tests.DisplayTests

open System
open System.Globalization
open System.Threading
open RichDisplay
open Tambour.Data
open Xunit

let private table rows =
    { Name = "runs <1>"
      Columns =
        [ { Name = "t"; Unit = "s"; Values = Floats(Array.init rows (fun i -> float i * 0.5)); Uncertainty = None }
          { Name = "V & I"; Unit = "µA"; Values = Floats(Array.init rows (fun i -> if i = 1 then nan else 1234.5678 * float i)); Uncertainty = None }
          { Name = "sample"; Unit = null; Values = Texts(Array.init rows (fun i -> if i = 0 then "<b>\"a\"</b>" else $"s{i}")); Uncertainty = None }
          { Name = "at"; Unit = null; Values = Dates(Array.init rows (fun i -> DateTime(2026, 12, 10, 9, 0, i, DateTimeKind.Utc))); Uncertainty = None } ] }

let private bundleOf (t: Table) (accepts: string[]) =
    (t :> IRichDisplay).ToMimeBundle(DisplayContext(accepts, Nullable(), Nullable(), null))

[<Fact>]
let ``a table's HTML gives its columns with their units, its first rows and its row count, escaped`` () =
    let html = (bundleOf (table 25) [||]).GetText MimeTypes.Html

    Assert.Contains("<caption>runs &lt;1&gt; (4 columns, 25 rows)</caption>", html)
    Assert.Contains("<th title=\"float\">t<br/><small>s</small></th>", html)
    Assert.Contains("<th title=\"float\">V &amp; I<br/><small>µA</small></th>", html)
    Assert.Contains("<th title=\"string\">sample</th>", html)
    Assert.Contains("&lt;b&gt;&quot;a&quot;&lt;/b&gt;", html)
    Assert.DoesNotContain("<b>", html)
    Assert.Contains("2026-12-10T09:00:09Z", html)
    Assert.DoesNotContain("2026-12-10T09:00:10Z", html)
    Assert.Contains("… 15 rows more", html)
    // Ten rows of the body, a missing value as an empty cell.
    Assert.Equal(10, html.Split("<tr>").Length - 3)
    Assert.Contains("<td style=\"text-align:right\"></td>", html)

[<Fact>]
let ``a table's text is its summary and its first rows`` () =
    let plain = (bundleOf (table 3) [||]).GetText MimeTypes.Plain
    let lines = plain.Split '\n'

    Assert.Equal("runs <1>: 4 columns, 3 rows", lines.[0])
    Assert.Equal(5, lines.Length)
    Assert.StartsWith("t [s]  V & I [µA]  sample", lines.[1])
    Assert.Contains("2469.14", lines.[4])
    Assert.DoesNotContain("more", plain)

[<Fact>]
let ``a table reads alike in every culture`` () =
    let before = Thread.CurrentThread.CurrentCulture

    let shown (culture: string) =
        Thread.CurrentThread.CurrentCulture <- CultureInfo culture
        try
            let b = bundleOf (table 12) [||]
            b.GetText MimeTypes.Html, b.GetText MimeTypes.Plain
        finally
            Thread.CurrentThread.CurrentCulture <- before

    let invariant = shown ""
    Assert.Equal(invariant, shown "de-DE")
    Assert.Equal(invariant, shown "ar-SA")
    Assert.Contains("2469.14", fst invariant)

[<Fact>]
let ``a host that takes no HTML gets the text alone, and the host's resolver finds the table by name`` () =
    let b = bundleOf (table 2) [| MimeTypes.Svg; MimeTypes.Plain |]
    Assert.Equal<string seq>([ MimeTypes.Plain ], b.Keys)

    let resolved = Hosting.Resolve(table 2, DisplayContext([| MimeTypes.Plain |], Nullable(), Nullable(), null))
    Assert.Equal("runs <1>: 4 columns, 2 rows", resolved.GetText(MimeTypes.Plain).Split('\n').[0])

[<Fact>]
let ``an empty table still shows`` () =
    let empty = { Name = "none"; Columns = [] }
    let b = bundleOf empty [||]
    Assert.Equal("none: 0 columns, 0 rows", b.GetText MimeTypes.Plain)
    Assert.Contains("<caption>none (0 columns, 0 rows)</caption>", b.GetText MimeTypes.Html)

// ---- The app's side: what the worker sent, made ready to show ----------------------------------

let private sent (mime: string) (bytes: byte[]) : Tambour.Protocol.Displayed = { Name = "v"; Mime = mime; Bytes = bytes }

[<Fact>]
let ``an SVG is drawn to a PNG at the window's scaling, sized in the pane's units`` () =
    let svg = "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"120\" height=\"60\"><rect width=\"120\" height=\"60\" fill=\"#c00\"/></svg>"
    let s = Tambour.Displays.shown 2.0 (sent "image/svg+xml" (Text.Encoding.UTF8.GetBytes svg))
    Assert.NotNull s.Png
    Assert.Equal((120.0, 60.0), (s.Width, s.Height))
    use bitmap = SkiaSharp.SKBitmap.Decode s.Png
    Assert.Equal((240, 120), (bitmap.Width, bitmap.Height))
    Assert.Equal(SkiaSharp.SKColor(0xCCuy, 0uy, 0uy), bitmap.GetPixel(100, 50))

[<Fact>]
let ``an SVG that does not draw, and text, are shown as text`` () =
    let broken = Tambour.Displays.shown 1.0 (sent "image/svg+xml" "<svg"B)
    Assert.Null broken.Png
    Assert.StartsWith("The SVG v displays as did not draw", broken.Text)

    let text = Tambour.Displays.shown 1.0 (sent "text/plain" (Text.Encoding.UTF8.GetBytes "µ ok"))
    Assert.Null text.Png
    Assert.Equal("µ ok", text.Text)

[<Fact>]
let ``a value sent again takes its old place`` () =
    let a = Tambour.Displays.shown 1.0 (sent "text/plain" "a"B)
    let b = { a with Name = "w" }
    let a2 = { a with Text = "again" }
    let all = [||] |> Tambour.Displays.add a |> Tambour.Displays.add b |> Tambour.Displays.add a2
    Assert.Equal<string list>([ "again"; "a" ], all |> Array.map (fun s -> s.Text) |> List.ofArray)
