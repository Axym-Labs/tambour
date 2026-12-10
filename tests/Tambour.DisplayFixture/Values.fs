namespace Tambour.DisplayFixture

open RichDisplay

/// A gauge that shows itself: an SVG of its needle, and its reading as text.
type Gauge(reading: float) =
    member _.Reading = reading

    interface IRichDisplay with
        member _.ToMimeBundle(_context: DisplayContext) =
            MimeBundle.Builder()
                .Text(MimeTypes.Svg, $"<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"120\" height=\"60\"><rect width=\"120\" height=\"60\" fill=\"#eee\"/><line x1=\"60\" y1=\"60\" x2=\"{60.0 + 50.0 * reading}\" y2=\"10\" stroke=\"#c00\" stroke-width=\"3\"/></svg>")
                .Text(MimeTypes.Plain, $"gauge at {reading}")
                .Build()

/// A colour swatch from a library that cannot depend on RichDisplay: its display is declared by
/// the formatters below, found by the assembly attribute.
type Swatch = { Colours: string[] }

/// A value that shows as text alone, through a formatter.
type Note = { Text: string }

/// The formatters this assembly declares.
type Formatters =
    static member Swatch(s: Swatch, _context: DisplayContext) : MimeBundle =
        let rects =
            s.Colours
            |> Array.mapi (fun i c -> $"<rect x=\"{20 * i}\" width=\"20\" height=\"20\" fill=\"{c}\"/>")
            |> String.concat ""

        MimeBundle.Builder()
            .Text(MimeTypes.Svg, $"<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"{20 * s.Colours.Length}\" height=\"20\">{rects}</svg>")
            .Text(MimeTypes.Plain, $"{s.Colours.Length} colours")
            .Build()

    static member Note(n: Note, _context: DisplayContext) : MimeBundle =
        MimeBundle.Builder().Text(MimeTypes.Html, $"<p>{n.Text}</p>").Text(MimeTypes.Plain, $"note: {n.Text}").Build()

[<assembly: DisplayFormatters(typeof<Formatters>)>]
do ()
