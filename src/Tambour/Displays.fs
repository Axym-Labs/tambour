/// The app's side of RichDisplay: a value another library shows, as the worker resolved it, made
/// ready for the figure's side to draw. SVG is drawn to a bitmap here, PNG is taken as it is, and
/// text is shown as text.
module Tambour.Displays

open System
open SkiaSharp
open Svg.Skia
open Tambour.Protocol

/// A value's display as the app keeps it: what the worker sent, and for SVG and PNG a PNG of it
/// with its size in the pane's own units; for text, or an SVG that did not draw, no picture and the
/// text to show.
type Shown =
    { Name: string
      Mime: string
      /// A PNG to show, or null for text.
      Png: byte[]
      /// The picture's size, in the pane's units (device-independent pixels).
      Width: float
      Height: float
      /// The text to show where there is no picture: a text display's own, or why an SVG did not draw.
      Text: string }

/// The longest side an SVG is drawn at, in the pane's units: a picture without a size of its own,
/// or one far larger, is held to it.
[<Literal>]
let MaxSide = 4096.0

/// An SVG drawn to a PNG at a scaling (device pixels per pane unit), with its size in pane units,
/// or why it did not draw.
let rasterize (scale: float) (svg: string) : Result<byte[] * float * float, string> =
    try
        use doc = SKSvg.CreateFromSvg svg

        match doc.Picture with
        | null -> Error "the SVG has nothing to draw"
        | picture ->
            let bounds = picture.CullRect
            let w, h = float bounds.Width, float bounds.Height

            if not (w > 0.0 && h > 0.0) then
                Error "the SVG has no size"
            else
                let fit = min 1.0 (MaxSide / max w h)
                let width, height = w * fit, h * fit
                let scale = if scale > 0.0 && Double.IsFinite scale then scale else 1.0
                let info = SKImageInfo(max 1 (int (Math.Ceiling(width * scale))), max 1 (int (Math.Ceiling(height * scale))))
                use surface = SKSurface.Create info

                if isNull surface then
                    Error "the SVG is too large to draw"
                else
                    let canvas = surface.Canvas
                    canvas.Clear SKColors.Transparent
                    canvas.Scale(float32 (fit * scale), float32 (fit * scale))
                    canvas.Translate(-bounds.Left, -bounds.Top)
                    canvas.DrawPicture picture
                    canvas.Flush()
                    use image = surface.Snapshot()
                    use data = image.Encode(SKEncodedImageFormat.Png, 100)
                    Ok(data.ToArray(), width, height)
    with e ->
        Error e.Message

/// What the worker sent, made ready to show at a scaling.
let shown (scale: float) (d: Displayed) : Shown =
    let text () = Text.Encoding.UTF8.GetString d.Bytes
    let blank = { Name = d.Name; Mime = d.Mime; Png = null; Width = 0.0; Height = 0.0; Text = "" }

    match d.Mime with
    | "image/svg+xml" ->
        match rasterize scale (text ()) with
        | Ok(png, w, h) -> { blank with Png = png; Width = w; Height = h }
        | Error why -> { blank with Text = $"The SVG {d.Name} displays as did not draw: {why}" }
    | "image/png" ->
        try
            use bitmap = SKBitmap.Decode d.Bytes

            if isNull bitmap then
                { blank with Text = $"The PNG {d.Name} displays as did not decode." }
            else
                // A pixel of a library's PNG is a CSS pixel, as a notebook shows it: one pane unit.
                { blank with Png = d.Bytes; Width = float bitmap.Width; Height = float bitmap.Height }
        with e ->
            { blank with Text = $"The PNG {d.Name} displays as did not decode: {e.Message}" }
    | _ -> { blank with Text = text () }

/// The displays of a run with one more: a value sent again, as a run made again for a new worker
/// sends it, takes its old place.
let add (one: Shown) (all: Shown[]) : Shown[] =
    match all |> Array.tryFindIndex (fun s -> s.Name = one.Name) with
    | Some i -> Array.updateAt i one all
    | None -> Array.append all [| one |]
