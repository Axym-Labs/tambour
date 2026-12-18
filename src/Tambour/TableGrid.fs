namespace Tambour

open System
open System.Globalization
open System.Text
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.Input
open Avalonia.Input.Platform
open Avalonia.Layout
open Avalonia.Media
open Avalonia.Media.TextFormatting
open Tambour.Data

/// A cell's text: as the grid shows it, and as typed text is read into a column of a type.
module CellText =

    let private invariant = CultureInfo.InvariantCulture

    /// The text the grid shows for a cell.
    let shown (values: Values) (row: int) =
        match values with
        | Floats a -> if Double.IsNaN a.[row] then "" else a.[row].ToString("G10", invariant)
        | Ints a -> a.[row].ToString invariant
        | Texts a -> a.[row]
        | Bools a -> if a.[row] then "true" else "false"
        | Dates a -> a.[row].ToString("yyyy-MM-dd HH:mm:ss.FFFFFF", invariant)

    /// A row's own uncertainty in a column whose declaration states one, as stated (in the
    /// column's unit and the declaration's spread), and that spread; None where it has none.
    let ownUncertainty (t: Table) (j: int) (row: int) : (float * Spread) option =
        let c = t.Columns.[j]

        match c.Values, c.Uncertainty with
        | Floats _, Some { PerReading = Some p } when Uncertainty.fromColumn p ->
            match Uncertainty.companionIn t c with
            | Some(_, { Values = Floats us }) when row < us.Length && not (Double.IsNaN us.[row]) -> Some(us.[row], p.Spread)
            | _ -> None
        | Floats _, Some { PerReading = Some p } -> Some(p.Value, p.Spread)
        | _ -> None

    /// The text the grid shows for a cell of a table: a value with its own uncertainty as the
    /// preference writes it, where its column states one. A spread other than a standard
    /// uncertainty is written with ±, since the concise form means a standard uncertainty.
    let shownIn (t: Table) (j: int) (row: int) =
        match t.Columns.[j].Values, ownUncertainty t j row with
        | Floats a, Some(u, spread) when not (Double.IsNaN a.[row]) ->
            let form =
                if spread = Spread.Standard && Preferences.Live.Current.UncertaintyForm = "concise" then Uncertainty.Concise
                else Uncertainty.PlusMinus

            Uncertainty.format form a.[row] u
        | v, _ -> shown v row

    /// The text a cell is edited and copied as: every digit a float holds.
    let exact (values: Values) (row: int) =
        match values with
        | Floats a -> if Double.IsNaN a.[row] then "" else a.[row].ToString("R", invariant)
        | Dates a -> a.[row].ToString("o", invariant)
        | v -> shown v row

    /// The text a cell of a table is edited as: a value with its own uncertainty, every digit of
    /// each, where its column takes each row's from `u(name)`.
    let exactIn (t: Table) (j: int) (row: int) =
        match t.Columns.[j].Values, t.Columns.[j].Uncertainty with
        | Floats a, Some { PerReading = Some p } when Uncertainty.fromColumn p && not (Double.IsNaN a.[row]) ->
            match ownUncertainty t j row with
            | Some(u, _) -> a.[row].ToString("R", invariant) + " ± " + u.ToString("R", invariant)
            | None -> exact t.Columns.[j].Values row
        | v, _ -> exact v row

    /// Typed text as one value of a column's type, or why it is not one.
    let parse (kind: string) (text: string) : Result<Values, string> =
        let t = if isNull text then "" else text.Trim()

        match kind with
        | "float" when t = "" -> Ok(Floats [| nan |])
        | "float" ->
            match Double.TryParse(t, NumberStyles.Float, invariant) with
            | true, v -> Ok(Floats [| v |])
            | _ -> Error $"{t} is not a number"
        | "int" ->
            match Int32.TryParse(t, NumberStyles.Integer, invariant) with
            | true, v -> Ok(Ints [| v |])
            | _ -> Error $"{t} is not a whole number, and an int column has no missing values"
        | "string" -> Ok(Texts [| (if isNull text then "" else text) |])
        | "bool" ->
            match t.ToLowerInvariant() with
            | "true" | "1" | "yes" -> Ok(Bools [| true |])
            | "false" | "0" | "no" -> Ok(Bools [| false |])
            | _ -> Error $"{t} is not true or false"
        | _ ->
            match DateTime.TryParse(t, invariant, DateTimeStyles.RoundtripKind) with
            | true, v ->
                let utc =
                    match v.Kind with
                    | DateTimeKind.Utc -> v
                    | DateTimeKind.Local -> v.ToUniversalTime()
                    | _ -> DateTime.SpecifyKind(v, DateTimeKind.Utc)

                Ok(Dates [| DateTime(utc.Ticks / 10L * 10L, DateTimeKind.Utc) |])
            | _ -> Error $"{t} is not a date and time"

    /// A block of cells as a spreadsheet copies it: rows on lines, cells split by tabs, a cell
    /// holding a tab, a line break or a quote quoted. A row of one empty cell is written `""`, so a
    /// last such row is not taken for the text's end.
    let toTsv (rows: string[][]) =
        let cell (c: string) =
            if c.IndexOfAny [| '\t'; '\n'; '\r'; '"' |] >= 0 then "\"" + c.Replace("\"", "\"\"") + "\"" else c

        let row (r: string[]) =
            if r.Length = 1 && r.[0] = "" then "\"\"" else String.Join("\t", r |> Array.map cell)

        String.Join("\n", rows |> Array.map row)

    /// A block of cells from a spreadsheet's copy.
    let ofTsv (text: string) : string[][] =
        let rows = ResizeArray<string[]>()
        let row = ResizeArray<string>()
        let cell = StringBuilder()
        let mutable quoted = false
        // Whether the text's last line holds anything, if only a quoted empty cell.
        let mutable begun = false
        let mutable i = 0

        while i < text.Length do
            let c = text.[i]

            begun <- c <> '\n' && c <> '\r'

            if quoted then
                if c = '"' && i + 1 < text.Length && text.[i + 1] = '"' then
                    cell.Append '"' |> ignore
                    i <- i + 1
                elif c = '"' then
                    quoted <- false
                else
                    cell.Append c |> ignore
            else
                match c with
                | '"' when cell.Length = 0 -> quoted <- true
                | '\t' ->
                    row.Add(cell.ToString())
                    cell.Clear() |> ignore
                | '\r' -> ()
                | '\n' ->
                    row.Add(cell.ToString())
                    cell.Clear() |> ignore
                    rows.Add(row.ToArray())
                    row.Clear()
                | c -> cell.Append c |> ignore

            i <- i + 1

        if cell.Length > 0 || row.Count > 0 || begun then
            row.Add(cell.ToString())
            rows.Add(row.ToArray())

        rows.ToArray()

/// The grid's commands on a selection, as table edits that hold what they replace, each one entry
/// on the history. The grid's context menu, the Table menu and the grid's keys all take them.
module GridCommand =

    /// Columns `C0`..`C1` and rows `R0`..`R1`, both inclusive; the columns in `Hidden` are not on
    /// screen, and the commands on cells pass over them.
    type Selection = { C0: int; C1: int; R0: int; R1: int; Hidden: Set<int> }

    type Kind =
        | Copy
        | Cut
        | Paste
        | CopyRows
        | PasteRows
        | DuplicateRows
        | InsertRowAbove
        | InsertRowBelow
        | DeleteRows
        | FillDown
        | InsertColumn
        | RenameColumn
        | DeclareUncertainty
        | CombineReadings
        | DeleteColumns

    /// Each command's name in the menus and its key while the grid has the focus, in the menus'
    /// order: the cells, the rows, the columns.
    let all: (Kind * string * string) list =
        [ Copy, "_Copy", "Ctrl+C"
          Cut, "Cu_t", "Ctrl+X"
          Paste, "_Paste", "Ctrl+V"
          FillDown, "_Fill down", "Ctrl+D"
          CopyRows, "Copy _rows", "Ctrl+Shift+C"
          PasteRows, "Paste ro_ws", "Ctrl+Shift+V"
          DuplicateRows, "_Duplicate rows", "Ctrl+Shift+D"
          InsertRowAbove, "Insert row _above", "Ctrl+OemPlus"
          InsertRowBelow, "Insert row _below", "Ctrl+Shift+OemPlus"
          DeleteRows, "D_elete rows", "Ctrl+OemMinus"
          InsertColumn, "_Insert column", ""
          RenameColumn, "Re_name column", ""
          DeclareUncertainty, "_Uncertainty…", ""
          CombineReadings, "Co_mbine as readings", ""
          DeleteColumns, "Delete co_lumns", "" ]

    /// Where the menus draw a line: before the rows' commands and before the columns'.
    let startsGroup (kind: Kind) = kind = CopyRows || kind = InsertColumn

    let private count (s: Selection) = s.R1 - s.R0 + 1

    /// The selected columns on screen.
    let private shown (s: Selection) = [ for c in s.C0 .. s.C1 do if not (s.Hidden.Contains c) then c ]

    /// Values one after another, as one run.
    let private join (kind: string) (runs: Values seq) =
        runs |> Seq.fold (fun (acc: Values) v -> Values.insert acc.Length v acc) (Values.blank kind 0)

    /// The selected cells as a block of exact text.
    let copyCells (t: Table) (s: Selection) =
        CellText.toTsv [| for r in s.R0 .. s.R1 -> [| for c in shown s -> CellText.exact t.Columns.[c].Values r |] |]

    /// The selected rows, every column of them, as a block of exact text.
    let copyRows (t: Table) (s: Selection) =
        CellText.toTsv [| for r in s.R0 .. s.R1 -> [| for c in t.Columns -> CellText.exact c.Values r |] |]

    /// The selected cells emptied: a float's missing, a text's empty, an int's 0.
    let clear (t: Table) (s: Selection) =
        [ for c in shown s -> TableEdit.setCells t c s.R0 (Values.blank t.Columns.[c].Values.Kind (count s)) ]

    /// A column's run read from its cells' texts (a cell there is none of, blank), or why one is
    /// not of its type.
    let private read (column: Column) (cells: string option[]) : Result<Values, string> =
        let kind = column.Values.Kind
        let parsed = cells |> Array.map (function Some text -> CellText.parse kind text | None -> Ok(Values.blank kind 1))

        match parsed |> Array.tryPick (function Error e -> Some e | Ok _ -> None) with
        | Some why -> Error $"{column.Name}: {why}"
        | None -> Ok(parsed |> Array.choose (function Ok v -> Some v | Error _ -> None) |> join kind)

    /// A block pasted at the selection's corner: rows added where it runs past the end, each
    /// column's cells read as its type, and refused whole if one is not. Its columns go to the
    /// columns on screen from the corner on.
    let paste (t: Table) (s: Selection) (block: string[][]) : Result<TableEdit list, string> =
        if block.Length = 0 || t.Columns.IsEmpty then
            Ok []
        else
            let targets = [| for c in s.C0 .. t.Columns.Length - 1 do if not (s.Hidden.Contains c) then c |]
            let width = min (block |> Array.map Array.length |> Array.max) targets.Length
            let added = max 0 (s.R0 + block.Length - t.Rows)
            let grow = if added > 0 then [ TableEdit.addRows t t.Rows added ] else []
            let t' = (grow |> List.fold TableEdit.apply (Map.ofList [ t.Name, t ])).[t.Name]

            let cells =
                [ for j in 0 .. width - 1 ->
                      read t'.Columns.[targets.[j]] (block |> Array.map (fun r -> Some(if j < r.Length then r.[j] else "")))
                      |> Result.map (TableEdit.setCells t' targets.[j] s.R0) ]

            match cells |> List.tryPick (function Error e -> Some e | Ok _ -> None) with
            | Some why -> Error why
            | None -> Ok(grow @ (cells |> List.choose (function Ok e -> Some e | Error _ -> None)))

    /// Whole rows pasted, inserted before the selection's first row: each line of the block a row,
    /// its cells in the columns' order.
    let pasteRows (t: Table) (s: Selection) (block: string[][]) : Result<TableEdit list, string> =
        if block.Length = 0 || t.Columns.IsEmpty then
            Ok []
        else
            let runs = t.Columns |> List.mapi (fun j c -> read c (block |> Array.map (fun r -> if j < r.Length then Some r.[j] else None)))

            match runs |> List.tryPick (function Error e -> Some e | Ok _ -> None) with
            | Some why -> Error why
            | None -> Ok [ AddRows(t.Name, min s.R0 t.Rows, runs |> List.choose (function Ok v -> Some v | Error _ -> None)) ]

    /// The selected rows again, below them.
    let duplicateRows (t: Table) (s: Selection) =
        [ AddRows(t.Name, s.R1 + 1, t.Columns |> List.map (fun c -> Values.slice s.R0 (count s) c.Values)) ]

    let insertRowAbove (t: Table) (s: Selection) = [ TableEdit.addRows t (min s.R0 t.Rows) 1 ]
    let insertRowBelow (t: Table) (s: Selection) = [ TableEdit.addRows t (min (s.R1 + 1) t.Rows) 1 ]
    let deleteRows (t: Table) (s: Selection) = [ TableEdit.removeRows t s.R0 (count s) ]

    /// Whether a selection's cells on screen are all empty, as `clear` leaves them.
    let isEmpty (t: Table) (s: Selection) =
        shown s |> List.forall (fun c -> let v = t.Columns.[c].Values in (Values.slice s.R0 (count s) v).Equals(Values.blank v.Kind (count s)))

    /// The rows of several selections removed, each row once where they overlap, the lowest last so
    /// each removal's index holds.
    let deleteRowsOf (t: Table) (selections: Selection list) =
        selections
        |> List.map (fun s -> s.R0, s.R1)
        |> List.sort
        |> List.fold
            (fun runs (r0, r1) ->
                match runs with
                | (a, b) :: rest when r0 <= b + 1 -> (a, max b r1) :: rest
                | _ -> (r0, r1) :: runs)
            []
        |> List.map (fun (r0, r1) -> TableEdit.removeRows t r0 (r1 - r0 + 1))

    /// Each selected column's first selected cell copied into the cells below it.
    let fillDown (t: Table) (s: Selection) =
        [ if s.R1 > s.R0 then
              for c in shown s ->
                  let values = t.Columns.[c].Values
                  TableEdit.setCells t c (s.R0 + 1) (Seq.replicate (s.R1 - s.R0) (Values.slice s.R0 1 values) |> join values.Kind) ]

    /// The selected columns removed, right to left so each index holds; none where that would
    /// leave the table no column.
    let deleteColumns (t: Table) (s: Selection) =
        let gone = shown s
        if gone.Length >= t.Columns.Length then [] else [ for c in List.rev gone -> TableEdit.removeColumn t c ]

    /// The edits a command makes, for those that need no clipboard and no form.
    let edits (kind: Kind) (t: Table) (s: Selection) : TableEdit list =
        match kind with
        | Cut -> clear t s
        | DuplicateRows -> duplicateRows t s
        | InsertRowAbove -> insertRowAbove t s
        | InsertRowBelow -> insertRowBelow t s
        | DeleteRows -> deleteRows t s
        | FillDown -> fillDown t s
        | DeleteColumns -> deleteColumns t s
        | Copy
        | Paste
        | CopyRows
        | PasteRows
        | InsertColumn
        | RenameColumn
        | DeclareUncertainty
        | CombineReadings -> []

    /// The selected columns on screen, left to right.
    let columnsOf (s: Selection) = shown s

/// A cell of the grid, by column and row.
[<Struct>]
type CellRef = { Column: int; Row: int }

/// How a table's columns are shown, by column name: the widths dragged, the columns hidden, and
/// those collapsed to a strip that keeps their place.
type GridLayout =
    { Widths: Map<string, float>
      Hidden: Set<string>
      Collapsed: Set<string> }

    static member Empty = { Widths = Map.empty; Hidden = Set.empty; Collapsed = Set.empty }

/// What a point of the grid is over.
type private Hit =
    | OnCell of CellRef
    | OnColumnHeader of int
    | OnRowHeader of int

/// What the grid's context menu is for, as the right button picked it or, from the keyboard, as
/// the selection's shape says: the cells, whole rows, or whole columns.
type GridMenu =
    | CellMenu
    | RowMenu
    | ColumnMenu

/// What a drag with the left button, begun on the grid, selects as it goes.
type private Drag =
    | Cells
    | Columns
    | Rows

/// The table grid: a table drawn from its column arrays, only the cells in view, so a million rows
/// scroll as ten do. Cells are selected with the pointer and the keys, a block of them by dragging
/// and further blocks with Ctrl, edited in place (typed into, or Enter or F2), cleared with Delete,
/// copied and pasted as a spreadsheet does; Delete on whole rows already empty removes them. Every change is
/// reported as table edits, holding what they replace; the grid changes its table only when it is
/// given a new one.
type TableGrid() as this =
    inherit Control()

    static let rowHeight = Tokens.Height.gridRow
    /// A header's two lines, the column's name and its type, with a margin.
    static let headerHeight = 2.0 * Tokens.Type.smallLine + Tokens.Space.s2
    /// Where a line of text starts in a row.
    static let textTop = (rowHeight - Tokens.Type.uiLine) / 2.0 + Tokens.border
    static let resizeCursor = lazy (new Cursor(StandardCursorType.SizeWestEast))

    let edited = Event<TableEdit list>()
    let selectionChanged = Event<int list>()
    /// Rows marked from elsewhere, as picked in a figure.
    let mutable marked: Set<int> = Set.empty
    let refused = Event<string>()
    let header = Event<int>()
    /// What the right button last pressed on, for the context menu it opens.
    let mutable menuOn: GridMenu option = None
    let insertColumn = Event<int>()
    let uncertainty = Event<int>()

    let mutable table: Table option = None
    let mutable top = 0
    let mutable left = 0
    let mutable anchor = { Column = 0; Row = 0 }
    let mutable focus = { Column = 0; Row = 0 }
    /// The blocks selected before the one from `anchor` to `focus`, with Ctrl, latest first.
    let mutable others: (CellRef * CellRef) list = []
    let mutable dragging: Drag option = None
    let mutable editing: CellRef option = None
    /// A column edge being dragged: the column, where the drag began, and its width then.
    let mutable resizing: (int * float * float) option = None
    let mutable layout = GridLayout.Empty
    let layoutChanged = Event<GridLayout>()
    /// The table's columns in their order on screen, the hidden ones left out.
    let mutable order: int[] = [||]

    let vertical = ScrollBar(Orientation = Orientation.Vertical, Minimum = 0.0, SmallChange = 1.0, LargeChange = 20.0)
    let horizontal = ScrollBar(Orientation = Orientation.Horizontal, Minimum = 0.0, SmallChange = 1.0, LargeChange = 1.0)
    let editor = TextBox(IsVisible = false, BorderThickness = Thickness Tokens.border, Padding = Thickness(Tokens.Space.s2 - Tokens.border, 0.0), MinHeight = 0.0, VerticalContentAlignment = VerticalAlignment.Center)

    // The UI's font, Inter, where the app carries it.
    let font = FontFamily "fonts:Inter#Inter, $Default"
    let typeface = Typeface font
    let bold = Typeface(font, FontStyle.Normal, FontWeight.SemiBold)

    let text (s: string) (face: Typeface) (size: float) (brush: IBrush) =
        FormattedText(s, CultureInfo.InvariantCulture, FlowDirection.LeftToRight, face, size, brush)

    /// A column's type as its header shows it, read once per unit text rather than every frame.
    let kinds = Collections.Generic.Dictionary<string, string>()

    let kindOf (column: Column) =
        match column.Values with
        | Floats _ ->
            let unit = if isNull column.Unit then "" else column.Unit

            match kinds.TryGetValue unit with
            | true, k -> k
            | _ ->
                let k =
                    match Units.typing unit with
                    | NoUnit -> "float"
                    | Typed _ -> unit
                    | Untyped _ -> unit + " (untyped)"

                kinds.[unit] <- k
                k
        | v -> v.Kind

    let mutable lastRender = 0.0

    /// The glyphs a number is written with, each looked up and measured once, so a number is drawn
    /// as a run of them and never shaped. A cell holding anything else is shaped, once per text.
    /// The digits are given one width, the widest's, each centred in it, as tabular figures are,
    /// so the places of numbers aligned at their right edge stand under one another.
    let numerals (size: float) =
        lazy
            (let glyphs = typeface.GlyphTypeface
             let advanceOf (c: char) = (FormattedText(string c, CultureInfo.InvariantCulture, FlowDirection.LeftToRight, typeface, size, Brushes.Transparent)).WidthIncludingTrailingWhitespace
             let digit = "0123456789" |> Seq.map advanceOf |> Seq.max

             dict
                 [ for c in "0123456789.-+E" ->
                       let advance = advanceOf c
                       let glyph = glyphs.CharacterToGlyphMap.[int c]
                       if Char.IsDigit c then c, (glyph, digit, (digit - advance) / 2.0) else c, (glyph, advance, 0.0) ])

    let cellNumerals = numerals Tokens.Type.ui
    let rowNumerals = numerals Tokens.Type.small
    let shaped = Collections.Generic.Dictionary<string, FormattedText>()

    /// A cell's text at a size, at its left edge and the top of its line: as a run of numerals where
    /// it is a number, as text shaped once otherwise. Its width comes back, to align by.
    let cellText (s: string) (size: float) (glyphs: Lazy<Collections.Generic.IDictionary<char, uint16 * float * float>>) (brush: IBrush) =
        let map = glyphs.Value

        if s.Length > 0 && s |> Seq.forall map.ContainsKey then
            let infos = s |> Seq.mapi (fun i c -> let g, a, dx = map.[c] in GlyphInfo(g, i, a, Vector(dx, 0.0))) |> Array.ofSeq
            let width = infos |> Array.sumBy (fun g -> g.GlyphAdvance)
            let metrics = typeface.GlyphTypeface.Metrics
            let ascent = -float metrics.Ascent * size / float metrics.DesignEmHeight

            let draw (dc: DrawingContext) (at: Point) =
                use run = new GlyphRun(typeface.GlyphTypeface, size, s.AsMemory(), infos, Nullable(Point(at.X, at.Y + ascent)))
                dc.DrawGlyphRun(brush, run)

            width, draw
        else
            let key = $"{size}|{s}"

            let formatted =
                match shaped.TryGetValue key with
                | true, f -> f
                | _ ->
                    if shaped.Count > 20_000 then shaped.Clear()
                    let f = FormattedText(s, CultureInfo.InvariantCulture, FlowDirection.LeftToRight, typeface, size, brush)
                    shaped.[key] <- f
                    f

            formatted.Width, (fun (dc: DrawingContext) (at: Point) -> dc.DrawText(formatted, at))

    /// A text cut to a width with an ellipsis where it is longer, shaped once per text and width.
    let trimmed (s: string) (face: Typeface) (size: float) (width: float) (brush: IBrush) =
        let key = $"{size}|{width}|{face.Weight}|{s}"

        match shaped.TryGetValue key with
        | true, f -> f
        | _ ->
            if shaped.Count > 20_000 then shaped.Clear()
            let f = FormattedText(s, CultureInfo.InvariantCulture, FlowDirection.LeftToRight, face, size, brush)
            f.MaxTextWidth <- max 0.0 width
            f.MaxLineCount <- 1
            f.Trimming <- TextTrimming.CharacterEllipsis
            shaped.[key] <- f
            f

    let rows () = match table with Some t -> t.Rows | None -> 0
    let columns () = match table with Some t -> t.Columns.Length | None -> 0

    let nameOf (j: int) =
        match table with
        | Some t when j >= 0 && j < t.Columns.Length -> Some t.Columns.[j].Name
        | _ -> None

    let reorder () =
        order <-
            match table with
            | Some t -> [| for j in 0 .. t.Columns.Length - 1 do if not (layout.Hidden.Contains t.Columns.[j].Name) then j |]
            | None -> [||]

    let posOf (j: int) = Array.IndexOf(order, j)
    let isCollapsed (j: int) = nameOf j |> Option.exists layout.Collapsed.Contains
    /// The first column on screen stays at the left while the rest scroll, where there is a rest.
    let frozen () = if order.Length > 1 then 1 else 0

    /// Each column's width, fitted to its content when first shown, by its name, so the column an
    /// edit makes anew keeps it; a dragged width is the layout's.
    let fitted = Collections.Generic.Dictionary<string, float>()

    /// The width a column's name, type and cells ask for, within the tokens' bounds; at most 400
    /// cells are measured, spread over the column.
    let fit (column: Column) (count: int) =
        let ink = SolidColorBrush (Palette.forVariant this.ActualThemeVariant).Foreground
        let name = (text column.Name bold Tokens.Type.ui ink).WidthIncludingTrailingWhitespace
        let kind = (text (kindOf column) typeface Tokens.Type.small ink).WidthIncludingTrailingWhitespace
        let sample = if count <= 400 then seq { 0 .. count - 1 } else seq { for k in 0..399 -> int (int64 k * int64 (count - 1) / 399L) }

        let cells =
            sample
            |> Seq.map (fun i ->
                let shown = CellText.shown column.Values i
                if shown = "" then 0.0 else fst (cellText shown Tokens.Type.ui cellNumerals ink))
            |> Seq.fold max 0.0

        Math.Clamp(Math.Ceiling(max name (max kind cells)) + 2.0 * Tokens.Space.s2 + Tokens.border, Tokens.Width.columnMin, Tokens.Width.columnMax)

    let widthOf (j: int) =
        match table with
        | Some t when j >= 0 && j < t.Columns.Length ->
            let column = t.Columns.[j]

            if layout.Collapsed.Contains column.Name then
                Tokens.Space.s3
            else
                match layout.Widths.TryFind column.Name with
                | Some w -> w
                | None ->
                    match fitted.TryGetValue column.Name with
                    | true, w -> w
                    | _ ->
                        let w = fit column t.Rows
                        fitted.[column.Name] <- w
                        w
        | _ -> Tokens.Width.columnMin

    let widthAt (pos: int) = widthOf order.[pos]

    /// The width of the row numbers, by the digits of the last.
    let numberWidth () = 2.0 * Tokens.Space.s2 + Tokens.Space.s2 * float (string (max 1 (rows ()))).Length

    /// Where the scrolled columns begin: after the row numbers and the frozen column.
    let start () =
        let mutable x = numberWidth ()

        for pos in 0 .. frozen () - 1 do
            x <- x + widthAt pos

        x

    let visibleRows () =
        max 1 (int ((this.Bounds.Height - headerHeight - horizontal.Bounds.Height) / rowHeight))

    let available () = this.Bounds.Width - start () - vertical.Bounds.Width

    /// How many whole columns fit from the first scrolled one in view.
    let visibleColumns () =
        let mutable n = 0
        let mutable x = 0.0

        while left + n < order.Length && x + widthAt (left + n) <= available () do
            x <- x + widthAt (left + n)
            n <- n + 1

        max 1 n

    /// The first scrolled column in view when a column is the last whole one.
    let leftShowing (last: int) =
        let mutable pos = last
        let mutable x = widthAt last

        while pos > frozen () && x + widthAt (pos - 1) <= available () do
            pos <- pos - 1
            x <- x + widthAt pos

        pos

    let clampScroll () =
        let lastLeft = if order.Length <= frozen () then frozen () else leftShowing (order.Length - 1)
        top <- max 0 (min top (rows () - visibleRows ()))
        left <- max (frozen ()) (min left lastLeft)
        vertical.Maximum <- float (max 0 (rows () - visibleRows ()))
        vertical.ViewportSize <- float (visibleRows ())
        vertical.Value <- float top
        horizontal.Minimum <- float (frozen ())
        horizontal.Maximum <- float lastLeft
        horizontal.ViewportSize <- float (visibleColumns ())
        horizontal.Value <- float left

    /// The columns on screen, each with where it begins and its width: the frozen one, then the
    /// scrolled ones from the first in view.
    let spans () =
        [ let mutable x = numberWidth ()

          for pos in 0 .. frozen () - 1 do
              yield order.[pos], x, widthAt pos
              x <- x + widthAt pos

          let mutable pos = left

          while pos < order.Length && x < this.Bounds.Width do
              yield order.[pos], x, widthAt pos
              x <- x + widthAt pos
              pos <- pos + 1 ]

    /// Where a column begins on screen; far off it to the left where it is not on screen.
    let xOf (j: int) =
        match spans () |> List.tryFind (fun (c, _, _) -> c = j) with
        | Some(_, x, _) -> x
        | None -> -1e6

    /// Where a cell is drawn, when it is in view.
    let cellRect (c: CellRef) =
        let y = headerHeight + float (c.Row - top) * rowHeight
        Rect(xOf c.Column, y, widthOf c.Column, rowHeight)

    /// The column whose right edge, in the header, is under a point.
    let edgeAt (p: Point) =
        if p.Y < 0.0 || p.Y >= headerHeight then
            None
        else
            spans () |> List.tryFind (fun (_, x, w) -> abs (p.X - (x + w)) <= Tokens.Space.s1) |> Option.map (fun (c, _, _) -> c)

    /// A new layout: the columns on screen again, and told to whoever keeps it where `announce`.
    let relayout (next: GridLayout) (announce: bool) =
        if next <> layout then
            layout <- next
            reorder ()
            clampScroll ()
            this.InvalidateArrange()
            this.InvalidateVisual()
            if announce then layoutChanged.Trigger next

    let setWidth (j: int) (width: float) =
        match nameOf j with
        | Some name -> relayout { layout with Widths = layout.Widths.Add(name, Math.Clamp(width, Tokens.Width.columnMin, Tokens.Width.columnMax)) } true
        | None -> ()

    /// A column fitted to its content again, its dragged width forgotten.
    let autoFit (j: int) =
        match nameOf j with
        | Some name ->
            fitted.Remove name |> ignore
            if layout.Widths.ContainsKey name then relayout { layout with Widths = layout.Widths.Remove name } true
            else this.InvalidateVisual()
        | None -> ()

    /// A column hidden, unless it is the last one shown.
    let hide (j: int) =
        match nameOf j with
        | Some name when order.Length > 1 -> relayout { layout with Hidden = layout.Hidden.Add name } true
        | _ -> ()

    let toggleCollapsed (j: int) =
        match nameOf j with
        | Some name ->
            let collapsed = if layout.Collapsed.Contains name then layout.Collapsed.Remove name else layout.Collapsed.Add name
            relayout { layout with Collapsed = collapsed } true
        | None -> ()

    let showAll () = relayout { layout with Hidden = Set.empty; Collapsed = Set.empty } true

    /// A column's whole name and unit, as its header's tip shows them.
    let fullName (j: int) =
        match table with
        | Some t when j >= 0 && j < t.Columns.Length ->
            let c = t.Columns.[j]
            let collapsed = if isCollapsed j then " (collapsed: a click opens it)" else ""
            (if String.IsNullOrEmpty c.Unit then $"{c.Name} ({kindOf c})" else $"{c.Name} [{c.Unit}]")
            + collapsed
            + (match c.Uncertainty with Some u -> "\n" + Uncertainty.explain c.Name u | None -> "")
        | _ -> null

    let bringIntoView (c: CellRef) =
        // Not before the grid has a size: what fits is not known, and a hidden tab's grid has none.
        if this.Bounds.Width > 0.0 && this.Bounds.Height > 0.0 then
            if c.Row < top then top <- c.Row
            elif c.Row >= top + visibleRows () then top <- c.Row - visibleRows () + 1

            let pos = posOf c.Column

            if pos >= frozen () then
                if pos < left then left <- pos
                elif pos >= left + visibleColumns () then left <- leftShowing pos

            clampScroll ()

        this.InvalidateVisual()

    let boundsOf (a: CellRef, b: CellRef) =
        min a.Column b.Column, max a.Column b.Column, min a.Row b.Row, max a.Row b.Row

    let selectionBounds () = boundsOf (anchor, focus)

    /// Every block selected, the one being made first.
    let blocks () = (anchor, focus) :: others

    /// The columns any block covers, those on screen, in the table's order.
    let announce () =
        selectionChanged.Trigger(
            [ for block in blocks () do
                  let c0, c1, _, _ = boundsOf block
                  for j in c0..c1 do
                      if posOf j >= 0 then j ]
            |> List.distinct
            |> List.sort
        )

    /// The column on screen nearest a column, which may be hidden.
    let shownNear (j: int) =
        if order.Length = 0 then 0
        else order |> Array.minBy (fun c -> abs (c - j))

    /// The column on screen a number of places from one.
    let step (j: int) (by: int) =
        if order.Length = 0 then 0
        else order.[Math.Clamp(posOf (shownNear j) + by, 0, order.Length - 1)]

    let firstShown () = if order.Length = 0 then 0 else order.[0]
    let lastShown () = if order.Length = 0 then 0 else order.[order.Length - 1]

    let moveTo (c: CellRef) (extend: bool) =
        let c = { Column = shownNear (max 0 (min (columns () - 1) c.Column)); Row = max 0 (min (rows () - 1) c.Row) }
        focus <- c

        if not extend then
            anchor <- c
            others <- []

        bringIntoView c
        announce ()

    /// A new block from a cell, the ones selected before kept beside it.
    let addBlock (c: CellRef) =
        let kept = blocks ()
        moveTo c false
        others <- kept
        announce ()

    /// The column under a point's x; past the columns in view, the next one off screen that way,
    /// so a drag there scrolls to it.
    let columnNear (x: float) =
        match spans () with
        | [] -> 0
        | drawn ->
            match drawn |> List.tryFind (fun (_, x0, w) -> x >= x0 && x < x0 + w) with
            | Some(column, _, _) -> column
            | None ->
                let first, x0, _ = drawn.Head
                let last, _, _ = List.last drawn
                if x < x0 then (if left > frozen () then order.[left - 1] else first) else step last 1

    /// The row under a point's y; above or below the rows in view, the next one off screen.
    let rowNear (y: float) = top + int (floor ((y - headerHeight) / rowHeight))

    /// The cell under a point, or the column or row whose header it is over.
    let hit (p: Point) =
        let row = top + int (floor ((p.Y - headerHeight) / rowHeight))

        if p.X < numberWidth () then
            if p.Y >= headerHeight && row < rows () then Some(OnRowHeader row) else None
        else
            match spans () |> List.tryFind (fun (_, x, w) -> p.X >= x && p.X < x + w) with
            | None -> None
            | Some(column, _, _) ->
                if p.Y < headerHeight then Some(OnColumnHeader column)
                elif row < rows () then Some(OnCell { Column = column; Row = row })
                else None

    let endEdit (commit: bool) =
        match editing, table with
        | Some c, Some t when commit ->
            let column = t.Columns.[c.Column]

            match (match column.Values with Floats _ -> Uncertainty.parse editor.Text | _ -> None) with
            | Some(value, u) ->
                editing <- None
                editor.IsVisible <- false
                edited.Trigger(TableEdit.setMeasured t c.Column c.Row value u)
                this.Focus() |> ignore
                moveTo { c with Row = c.Row + 1 } false
            | None ->

            match CellText.parse column.Values.Kind editor.Text with
            | Ok value ->
                editing <- None
                editor.IsVisible <- false
                if not (value.Equals(Values.slice c.Row 1 column.Values)) then
                    edited.Trigger [ TableEdit.setCells t c.Column c.Row value ]
                this.Focus() |> ignore
                moveTo { c with Row = c.Row + 1 } false
            | Error why ->
                editor.BorderBrush <- SolidColorBrush (Palette.forVariant this.ActualThemeVariant).Error
                ToolTip.SetTip(editor, why)
                refused.Trigger why
        | _ ->
            editing <- None
            editor.IsVisible <- false
            this.Focus() |> ignore

        this.InvalidateArrange()
        this.InvalidateVisual()

    let beginEdit (initial: string option) =
        match table with
        | Some t when columns () > 0 && rows () > 0 ->
            bringIntoView focus
            editing <- Some focus
            editor.Text <- (match initial with Some s -> s | None -> CellText.exactIn t focus.Column focus.Row)
            editor.BorderBrush <- SolidColorBrush (Palette.forVariant this.ActualThemeVariant).Accent
            ToolTip.SetTip(editor, null)
            editor.IsVisible <- true
            this.InvalidateArrange()
            editor.Focus() |> ignore
            editor.CaretIndex <- editor.Text.Length
        | _ -> ()

    let selectionOf (block: CellRef * CellRef) : GridCommand.Selection =
        let c0, c1, r0, r1 = boundsOf block
        { C0 = c0; C1 = c1; R0 = r0; R1 = r1; Hidden = set [ for j in c0..c1 do if posOf j < 0 then j ] }

    let selection () = selectionOf (anchor, focus)

    /// The selection's cells as a block of exact text.
    let copied () =
        match table with
        | Some t when columns () > 0 && rows () > 0 -> GridCommand.copyCells t (selection ())
        | _ -> ""

    let report (result: Result<TableEdit list, string>) =
        match result with
        | Ok [] -> ()
        | Ok edits -> edited.Trigger edits
        | Error why -> refused.Trigger why

    /// A block pasted at the selection's corner.
    let paste (block: string[][]) =
        match table with
        | Some t when columns () > 0 -> report (GridCommand.paste t (selection ()) block)
        | _ -> ()

    /// Every block's cells emptied, as one change.
    let clear () =
        match table with
        | Some t when columns () > 0 && rows () > 0 -> report (Ok [ for block in List.rev (blocks ()) do yield! GridCommand.clear t (selectionOf block) ])
        | _ -> ()

    /// Delete: whole rows already empty are removed, and everything else is emptied, so a second
    /// Delete on whole rows removes what the first emptied.
    let delete () =
        match table with
        | Some t when columns () > 0 && rows () > 0 ->
            let selected = List.rev (blocks ())
            let wholeRows block = let c0, c1, _, _ = boundsOf block in c0 <= firstShown () && c1 >= lastShown ()

            if selected |> List.forall (fun block -> wholeRows block && GridCommand.isEmpty t (selectionOf block)) then
                let first = selected |> List.map (fun block -> let _, _, r0, _ = boundsOf block in r0) |> List.min
                report (Ok(GridCommand.deleteRowsOf t (selected |> List.map selectionOf)))
                moveTo { Column = firstShown (); Row = min first (rows () - 1) } false
            else
                clear ()
        | _ -> ()

    /// Copy and Cut take one block, as a spreadsheet does; the other commands take the latest.
    let oneBlock () =
        if others.IsEmpty then true
        else
            refused.Trigger $"Copy and Cut take one block of cells, and {others.Length + 1} are selected"
            false

    let clipboard () = TopLevel.GetTopLevel(this) |> Option.ofObj |> Option.map (fun top -> top.Clipboard)

    /// The clipboard's text, read and handed on on the UI thread, the one this was asked on.
    let withPasted (f: string[][] -> unit) =
        match clipboard () with
        | Some board ->
            let ui = Threading.Dispatcher.UIThread

            board.TryGetTextAsync().ContinueWith(fun (t: Threading.Tasks.Task<string>) ->
                if t.IsCompletedSuccessfully && not (isNull t.Result) then
                    ui.Post(fun () -> f (CellText.ofTsv t.Result)))
            |> ignore
        | None -> ()

    /// Takes a command on the selection.
    let run (kind: GridCommand.Kind) =
        match table with
        | Some t when columns () > 0 ->
            let s = selection ()
            let any = rows () > 0

            match kind with
            | GridCommand.Copy
            | GridCommand.Cut when any && not (oneBlock ()) -> ()
            | GridCommand.Copy when any -> clipboard () |> Option.iter (fun b -> b.SetTextAsync(copied ()) |> ignore)
            | GridCommand.Cut when any ->
                clipboard () |> Option.iter (fun b -> b.SetTextAsync(copied ()) |> ignore)
                clear ()
            | GridCommand.CopyRows when any -> clipboard () |> Option.iter (fun b -> b.SetTextAsync(GridCommand.copyRows t s) |> ignore)
            | GridCommand.Paste -> withPasted paste
            | GridCommand.PasteRows -> withPasted (fun block -> report (GridCommand.pasteRows t (selection ()) block))
            | GridCommand.InsertColumn -> insertColumn.Trigger s.C0
            | GridCommand.RenameColumn -> header.Trigger s.C0
            | GridCommand.DeclareUncertainty -> uncertainty.Trigger focus.Column
            | GridCommand.CombineReadings -> report (TableEdit.combineReadings t (GridCommand.columnsOf s))
            | GridCommand.InsertRowAbove
            | GridCommand.InsertRowBelow -> report (Ok(GridCommand.edits kind t s))
            | _ when any -> report (Ok(GridCommand.edits kind t s))
            | _ -> ()
        | _ -> ()


    do
        this.Focusable <- true
        this.ClipToBounds <- true

        // The shaped texts carry their colour.
        this.ActualThemeVariantChanged.Add(fun _ ->
            shaped.Clear()
            this.InvalidateVisual())

        for child in [ vertical :> Control; horizontal; editor ] do
            this.VisualChildren.Add child
            this.LogicalChildren.Add child

        vertical.Scroll.Add(fun e ->
            top <- int (Math.Round e.NewValue)
            clampScroll ()
            this.InvalidateVisual())

        horizontal.Scroll.Add(fun e ->
            left <- int (Math.Round e.NewValue)
            clampScroll ()
            this.InvalidateVisual())

        editor.KeyDown.Add(fun e ->
            match e.Key with
            | Key.Enter ->
                e.Handled <- true
                endEdit true
            | Key.Escape ->
                e.Handled <- true
                endEdit false
            | _ -> ())

        editor.LostFocus.Add(fun _ -> if editing.IsSome then endEdit true)

        // The context menu holds what applies to what it was opened on: a cell's menu, a row
        // header's, a column header's. The Table menu keeps every command.
        let menu = ContextMenu()

        menu.Opening.Add(fun _ ->
            menu.ItemsSource <- this.MenuItems(this.MenuTarget))

        menu.Closed.Add(fun _ -> menuOn <- None)
        this.ContextMenu <- menu

    /// Changes the grid makes to its table, as edits that hold what they replace.
    [<CLIEvent>]
    member _.Edited = edited.Publish

    /// An edit the grid would not make, and why.
    [<CLIEvent>]
    member _.Refused = refused.Publish

    /// The columns the selection covers, left to right, after each change to it.
    [<CLIEvent>]
    member _.SelectionChanged = selectionChanged.Publish

    /// Rows marked from elsewhere, drawn highlighted; the first is brought into view.
    member _.Marked
        with get () = marked
        and set (rows: Set<int>) =
            if rows <> marked then
                marked <- rows

                if not rows.IsEmpty then
                    let first = Set.minElement rows
                    if first < top || first >= top + visibleRows () then top <- max 0 (first - 2)
                    clampScroll ()

                this.InvalidateVisual()

    /// A column's header double-clicked, or Rename column taken, to edit the column.
    [<CLIEvent>]
    member _.HeaderActivated = header.Publish

    /// Insert column taken: where the new column goes.
    [<CLIEvent>]
    member _.InsertColumnAt = insertColumn.Publish

    /// Uncertainty… taken: the column whose uncertainty is to be declared.
    [<CLIEvent>]
    member _.UncertaintyOf = uncertainty.Publish

    /// Takes a command on the selection, as its menu entry or its key does.
    member _.Run(kind: GridCommand.Kind) = run kind

    /// What the context menu opens for: what the right button pressed on, or, opened from the
    /// keyboard, whole columns or whole rows where the selection is those, and the cells otherwise.
    member _.MenuTarget: GridMenu =
        match menuOn with
        | Some target -> target
        | None ->
            let c0, c1, r0, r1 = selectionBounds ()

            if rows () > 1 && r0 = 0 && r1 = rows () - 1 then ColumnMenu
            elif columns () > 1 && c0 <= firstShown () && c1 >= lastShown () then RowMenu
            else CellMenu

    /// The context menu's items for what it is opened on, each command with its keys as the
    /// preferences have them.
    member _.MenuItems(target: GridMenu) : Control list =
        let s = selection ()
        let rowCount = s.R1 - s.R0 + 1
        let shown = [ for c in s.C0 .. s.C1 do if not (s.Hidden.Contains c) then c ]
        let plural (n: int) (one: string) (many: string) = if n = 1 then one else many

        let item (label: string) (keys: string) (enabled: bool) (act: unit -> unit) =
            let m = MenuItem(Header = label, IsEnabled = enabled)
            if keys <> "" then (try m.InputGesture <- KeyGesture.Parse keys with _ -> ())
            m.Click.Add(fun _ -> act ())
            m :> Control

        let command (label: string) (kind: GridCommand.Kind) =
            let _, name, keys = GridCommand.all |> List.find (fun (k, _, _) -> k = kind)
            let keys = Preferences.Live.Current.Keys.TryFind name |> Option.defaultValue keys
            item label keys true (fun () -> run kind)

        let line () = Separator() :> Control
        let deleteRows = command (plural rowCount "D_elete row" "D_elete rows") GridCommand.DeleteRows
        let insertRows = [ command "Insert row _above" GridCommand.InsertRowAbove; command "Insert row _below" GridCommand.InsertRowBelow ]

        match target with
        | CellMenu ->
            [ command "Cu_t" GridCommand.Cut
              command "_Copy" GridCommand.Copy
              command "_Paste" GridCommand.Paste
              item "C_lear" "Delete" true delete
              command "_Fill down" GridCommand.FillDown
              line ()
              yield! insertRows
              line ()
              deleteRows ]
        | RowMenu ->
            [ command (plural rowCount "_Copy row" "_Copy rows") GridCommand.CopyRows
              command (plural rowCount "_Paste row" "_Paste rows") GridCommand.PasteRows
              command (plural rowCount "_Duplicate row" "_Duplicate rows") GridCommand.DuplicateRows
              line ()
              yield! insertRows
              line ()
              deleteRows ]
        | ColumnMenu ->
            let floats =
                match table with
                | Some t -> not shown.IsEmpty && shown |> List.forall (fun c -> c < t.Columns.Length && t.Columns.[c].Values.Kind = "float")
                | None -> false

            let one = shown.Length = 1
            let collapsed = shown |> List.forall isCollapsed

            [ item "Re_name column…" "" one (fun () -> header.Trigger s.C0)
              // A float column's readings: how uncertain each is, and repeated ones taken together.
              if floats then
                  item "_Uncertainty…" "" one (fun () -> uncertainty.Trigger focus.Column)
                  command "Co_mbine as readings" GridCommand.CombineReadings
              line ()
              command "_Copy" GridCommand.Copy
              line ()
              item "Insert column _left" "" true (fun () -> insertColumn.Trigger s.C0)
              item "Insert column _right" "" true (fun () -> insertColumn.Trigger(s.C1 + 1))
              line ()
              item "Fit _width" "" true (fun () -> for c in shown do autoFit c)
              item (if collapsed then "Ex_pand" else "Colla_pse") "" true (fun () -> for c in shown do toggleCollapsed c)
              item (plural shown.Length "_Hide column" "_Hide columns") "" (order.Length > shown.Length) (fun () -> for c in shown do hide c)
              if not layout.Hidden.IsEmpty || not layout.Collapsed.IsEmpty then
                  item "Show all colum_ns" "" true showAll
              line ()
              command (plural shown.Length "Delete co_lumn" "Delete co_lumns") GridCommand.DeleteColumns ]

    /// The table shown.
    member _.Table
        with get () = table
        and set (value: Table option) =
            if not (obj.ReferenceEquals(value, table)) then
                table <- value
                reorder ()
                if focus.Row >= rows () || focus.Column >= columns () then
                    anchor <- { Column = 0; Row = 0 }
                    focus <- anchor
                others <- others |> List.filter (fun block -> let _, c1, _, r1 = boundsOf block in c1 < columns () && r1 < rows ())
                clampScroll ()
                this.InvalidateVisual()

    /// The first row in view.
    member _.Top
        with get () = top
        and set (value: int) =
            top <- value
            clampScroll ()
            this.InvalidateVisual()

    /// The selected cells: the corner the selection began at, and the one it reaches.
    member _.Selection = anchor, focus

    /// Every block selected, each from the corner it began at, the earliest first.
    member _.Blocks = List.rev (blocks ())

    member _.Select(a: CellRef, b: CellRef) =
        anchor <- a
        others <- []
        moveTo b true

    /// The selection as a spreadsheet would copy it.
    member _.Copied = copied ()

    /// Pastes a block of text at the selection.
    member _.Paste(text: string) = paste (CellText.ofTsv text)

    /// How the columns are shown: set from where it is kept, without telling it back.
    member _.Layout
        with get () = layout
        and set (value: GridLayout) = relayout value false

    /// The layout changed in the grid: a column resized, fitted, hidden, collapsed or shown again.
    [<CLIEvent>]
    member _.LayoutChanged = layoutChanged.Publish

    member _.Hide(j: int) = hide j
    member _.ToggleCollapsed(j: int) = toggleCollapsed j
    member _.ShowAll() = showAll ()

    /// The column under a point of the grid, as a click there would find it.
    member _.ColumnAt(p: Point) =
        match hit p with
        | Some(OnColumnHeader c) -> Some c
        | Some(OnCell c) -> Some c.Column
        | _ -> None

    /// The first column in view after the frozen one.
    member _.Left
        with get () = left
        and set (value: int) =
            left <- value
            clampScroll ()
            this.InvalidateVisual()

    /// A column's width now.
    member _.ColumnWidth(j: int) = widthOf j

    /// Where a column in view ends: its edge in the header.
    member _.ColumnEdge(j: int) = xOf j + widthOf j

    /// A column's width set, as a drag of its edge sets it.
    member _.SetColumnWidth(j: int, width: float) = setWidth j width

    /// A column fitted to its content again, as a double-click on its edge does.
    member _.AutoFit(j: int) = autoFit j

    /// Types into the selected cell, as keys would.
    member _.TypeInto(text: string) =
        beginEdit (Some text)
        endEdit true

    override _.MeasureOverride(available: Size) =
        for c in [ vertical :> Control; horizontal; editor ] do
            c.Measure available

        Size(0.0, 0.0)

    override _.ArrangeOverride(size: Size) =
        let bar = Tokens.Space.s4 - Tokens.Space.s1 / 2.0
        vertical.Arrange(Rect(size.Width - bar, headerHeight, bar, max 0.0 (size.Height - headerHeight - bar)))
        horizontal.Arrange(Rect(numberWidth (), size.Height - bar, max 0.0 (size.Width - numberWidth () - bar), bar))

        match editing with
        | Some c -> editor.Arrange(cellRect c)
        | None -> editor.Arrange(Rect())

        clampScroll ()
        size

    /// How long the last `Render` took, in milliseconds: recording the frame, not rasterising it.
    member _.LastRender = lastRender

    override _.Render(dc: DrawingContext) =
        let clock = Diagnostics.Stopwatch.StartNew()
        let bounds = Rect(this.Bounds.Size)
        let look = Palette.forVariant this.ActualThemeVariant
        let ink = SolidColorBrush look.Foreground
        let dim = SolidColorBrush look.Dim
        dc.FillRectangle(SolidColorBrush look.Background, bounds)

        match table with
        | None -> ()
        | Some t ->
            let line = Pen(SolidColorBrush look.Line, Tokens.border)
            let headerBrush = SolidColorBrush look.Raised
            let numbers = numberWidth ()
            let shownRows = min (visibleRows () + 1) (t.Rows - top)
            let drawn = spans ()

            // The table ends at its last column and its last row: the lines stop there, and the
            // page beyond is left blank rather than ruled as more of it.
            let right = drawn |> List.fold (fun r (_, x, w) -> max r (x + w)) numbers |> min bounds.Width
            let bottom = min bounds.Height (headerHeight + float (max 0 shownRows) * rowHeight)
            // Between rows, a line fainter than the columns', which carry the reading down.
            let rowLine = Pen(SolidColorBrush(Palette.mix look.Line look.Background 0.45), Tokens.border)

            dc.FillRectangle(headerBrush, Rect(0.0, 0.0, right, headerHeight))
            dc.FillRectangle(headerBrush, Rect(0.0, 0.0, numbers, bottom))

            // Marked rows, then the selection, under the text.
            for i in 0 .. shownRows - 1 do
                if marked.Contains(top + i) then
                    dc.FillRectangle(SolidColorBrush look.Marked, Rect(0.0, headerHeight + float i * rowHeight, bounds.Width, rowHeight))

            for block in List.rev (blocks ()) do
                let c0, c1, r0, r1 = boundsOf block

                if r1 >= top then
                    let y0 = headerHeight + float (max r0 top - top) * rowHeight
                    let y1 = headerHeight + float (r1 - top + 1) * rowHeight

                    for column, x, w in drawn do
                        if column >= c0 && column <= c1 then
                            dc.FillRectangle(SolidColorBrush look.Selected, Rect(x, y0, w, max 0.0 (y1 - y0)))

            if focus.Row >= top && posOf focus.Column >= 0 then
                dc.DrawRectangle(Pen(SolidColorBrush look.Accent, 2.0 * Tokens.border), cellRect focus)

            for j, x, columnWidth in drawn do
                let column = t.Columns.[j]

                if layout.Collapsed.Contains column.Name then
                    // A collapsed column: a strip in its place, its header's tip naming it.
                    dc.FillRectangle(headerBrush, Rect(x, 0.0, columnWidth, bottom))
                else
                    let inner = columnWidth - 2.0 * Tokens.Space.s2
                    dc.DrawText(trimmed column.Name bold Tokens.Type.ui inner (SolidColorBrush look.Text), Point(x + Tokens.Space.s2, Tokens.Space.s1))
                    dc.DrawText(trimmed (kindOf column + Uncertainty.mark column) typeface Tokens.Type.small inner dim, Point(x + Tokens.Space.s2, headerHeight - Tokens.Space.s1 - Tokens.Type.smallLine))

                    // The column's cells in view, clipped to it.
                    use _ = dc.PushClip(Rect(x + Tokens.border, headerHeight, columnWidth - 2.0 * Tokens.border, bounds.Height - headerHeight))

                    let numeric =
                        match column.Values with
                        | Floats _
                        | Ints _ -> true
                        | _ -> false

                    for i in 0 .. shownRows - 1 do
                        let shown = (CellText.shownIn t j (top + i)).Replace('\n', '⏎').Replace('\r', '⏎')

                        if shown <> "" then
                            let y = headerHeight + float i * rowHeight + textTop

                            if numeric then
                                let width, draw = cellText shown Tokens.Type.ui cellNumerals ink
                                draw dc (Point(x + columnWidth - Tokens.Space.s2 - width, y))
                            else
                                dc.DrawText(trimmed shown typeface Tokens.Type.ui inner ink, Point(x + Tokens.Space.s2, y))

                dc.DrawLine(line, Point(x + columnWidth, 0.0), Point(x + columnWidth, bottom))

            // The frozen column's edge, firmer than the others.
            if frozen () > 0 then
                let edge = start ()
                dc.DrawLine(Pen(SolidColorBrush look.Roles.LineStrong, Tokens.border), Point(edge, 0.0), Point(edge, bottom))

            for i in 0 .. shownRows - 1 do
                let y = headerHeight + float i * rowHeight
                let width, draw = cellText (string (top + i + 1)) Tokens.Type.small rowNumerals dim
                draw dc (Point(numbers - Tokens.Space.s2 - width, y + textTop + Tokens.border))
                dc.DrawLine(rowLine, Point(0.0, y + rowHeight), Point(right, y + rowHeight))

            dc.DrawLine(line, Point(0.0, headerHeight), Point(right, headerHeight))
            dc.DrawLine(line, Point(numbers, 0.0), Point(numbers, bottom))

        lastRender <- clock.Elapsed.TotalMilliseconds

    override _.OnPointerPressed(e: PointerPressedEventArgs) =
        base.OnPointerPressed e
        this.Focus() |> ignore

        match edgeAt (e.GetPosition this) with
        | Some j when e.GetCurrentPoint(this).Properties.IsLeftButtonPressed ->
            // A column's edge: a drag resizes it, a double-click fits it to its content.
            if e.ClickCount = 2 then
                resizing <- None
                autoFit j
            else
                resizing <- Some(j, (e.GetPosition this).X, widthOf j)
                e.Pointer.Capture this

            e.Handled <- true
        | _ -> this.Pressed e

    override _.OnPointerMoved(e: PointerEventArgs) =
        base.OnPointerMoved e
        let p = e.GetPosition this

        match resizing, dragging with
        | Some(j, x0, w0), _ -> setWidth j (w0 + p.X - x0)
        | None, Some drag ->
            match drag with
            | Cells -> moveTo { Column = columnNear p.X; Row = rowNear p.Y } true
            | Columns -> moveTo { Column = columnNear p.X; Row = rows () - 1 } true
            | Rows -> moveTo { Column = lastShown (); Row = rowNear p.Y } true

            this.InvalidateVisual()
        | None, None ->
            this.Cursor <- (if (edgeAt p).IsSome then resizeCursor.Value else null)

            let tip =
                match hit p, table with
                | Some(OnColumnHeader c), _ -> fullName c
                // A value with its uncertainty: every digit of each, and what the uncertainty is.
                | Some(OnCell cell), Some t when cell.Column < t.Columns.Length && t.Columns.[cell.Column].Uncertainty.IsSome && cell.Row < t.Rows ->
                    let c = t.Columns.[cell.Column]
                    let value = CellText.exact c.Values cell.Row

                    match CellText.ownUncertainty t cell.Column cell.Row with
                    | Some(u, spread) when value <> "" ->
                        let standard = Uncertainty.standard spread u
                        let unit = if String.IsNullOrEmpty c.Unit then "" else " " + c.Unit
                        let stated = if spread = Spread.Standard then "" else $" ({Uncertainty.describe spread}: {u.ToString(CultureInfo.InvariantCulture)})"
                        $"{value} ± {standard.ToString(CultureInfo.InvariantCulture)}{unit}, a standard uncertainty{stated}"
                    | _ -> if value = "" then null else value
                | _ -> null

            if not (Object.Equals(ToolTip.GetTip this, tip)) then ToolTip.SetTip(this, tip)

    override _.OnPointerReleased(e: PointerReleasedEventArgs) =
        base.OnPointerReleased e

        if resizing.IsSome || dragging.IsSome then
            resizing <- None
            dragging <- None
            e.Pointer.Capture null

    override _.OnPointerCaptureLost(e: PointerCaptureLostEventArgs) =
        base.OnPointerCaptureLost e
        resizing <- None
        dragging <- None

    /// A press anywhere but on a column's edge: selects, edits, or opens a header.
    member private _.Pressed(e: PointerPressedEventArgs) =
        let shift = e.KeyModifiers.HasFlag KeyModifiers.Shift
        let control = e.KeyModifiers.HasFlag KeyModifiers.Control
        let leftButton = e.GetCurrentPoint(this).Properties.IsLeftButtonPressed

        // A drag with the left button from here selects as it goes.
        let drags (drag: Drag) =
            if leftButton && e.ClickCount = 1 then
                dragging <- Some drag
                e.Pointer.Capture this

        // A right click on what is selected keeps the selection for the menu it opens; elsewhere it
        // selects what it is on first.
        let c0, c1, r0, r1 = selectionBounds ()

        if e.GetCurrentPoint(this).Properties.IsRightButtonPressed then
            menuOn <-
                match hit (e.GetPosition this) with
                | Some(OnColumnHeader _) -> Some ColumnMenu
                | Some(OnRowHeader _) -> Some RowMenu
                | Some(OnCell _) -> Some CellMenu
                | None -> None

        let keep =
            e.GetCurrentPoint(this).Properties.IsRightButtonPressed
            && (match hit (e.GetPosition this) with
                | Some(OnCell c) ->
                    blocks () |> List.exists (fun block -> let c0, c1, r0, r1 = boundsOf block in c.Column >= c0 && c.Column <= c1 && c.Row >= r0 && c.Row <= r1)
                | Some(OnRowHeader r) -> r >= r0 && r <= r1 && c0 <= firstShown () && c1 >= lastShown ()
                | Some(OnColumnHeader c) -> c >= c0 && c <= c1 && r0 = 0 && r1 = rows () - 1
                | None -> true)

        if not keep then
            match hit (e.GetPosition this) with
            | Some(OnCell c) ->
                if editing.IsSome then endEdit true
                // Ctrl begins another block, keeping those selected; Shift stretches this one.
                if control && not shift && leftButton then addBlock c else moveTo c shift
                if e.ClickCount = 2 then beginEdit None
                drags Cells
            | Some(OnColumnHeader column) when isCollapsed column -> toggleCollapsed column
            | Some(OnColumnHeader column) when e.ClickCount = 2 -> header.Trigger column
            | Some(OnColumnHeader column) ->
                // A whole column; Shift extends the columns from the one the selection began at,
                // and Ctrl begins another block of them.
                if control && not shift then addBlock { Column = column; Row = 0 }
                elif not shift then anchor <- { Column = column; Row = 0 }
                anchor <- { anchor with Row = 0 }
                moveTo { Column = column; Row = rows () - 1 } true
                drags Columns
            | Some(OnRowHeader row) ->
                // A whole row, as a column above.
                if control && not shift then addBlock { Column = firstShown (); Row = row }
                elif not shift then anchor <- { Column = firstShown (); Row = row }
                anchor <- { anchor with Column = firstShown () }
                moveTo { Column = lastShown (); Row = row } true
                drags Rows
            | None -> ()

    override _.OnPointerWheelChanged(e: PointerWheelEventArgs) =
        base.OnPointerWheelChanged e
        top <- top - int (e.Delta.Y * 3.0)
        left <- left - int e.Delta.X
        clampScroll ()
        this.InvalidateVisual()
        e.Handled <- true

    override _.OnKeyDown(e: KeyEventArgs) =
        base.OnKeyDown e
        let shift = e.KeyModifiers.HasFlag KeyModifiers.Shift
        let control = e.KeyModifiers.HasFlag KeyModifiers.Control

        if editing.IsNone then
            match e.Key with
            | Key.Up -> moveTo { focus with Row = focus.Row - 1 } shift; e.Handled <- true
            | Key.Down -> moveTo { focus with Row = focus.Row + 1 } shift; e.Handled <- true
            | Key.Left -> moveTo { focus with Column = step focus.Column -1 } shift; e.Handled <- true
            | Key.Right
            | Key.Tab -> moveTo { focus with Column = step focus.Column 1 } shift; e.Handled <- true
            | Key.PageUp -> moveTo { focus with Row = focus.Row - visibleRows () } shift; e.Handled <- true
            | Key.PageDown -> moveTo { focus with Row = focus.Row + visibleRows () } shift; e.Handled <- true
            | Key.Home when control -> moveTo { Column = focus.Column; Row = 0 } shift; e.Handled <- true
            | Key.End when control -> moveTo { Column = focus.Column; Row = rows () - 1 } shift; e.Handled <- true
            | Key.Enter
            | Key.F2 -> beginEdit None; e.Handled <- true
            | Key.Delete -> delete (); e.Handled <- true
            | _ when control ->
                // A command's keys as the preferences have them, or its own.
                let keysOf (name: string) (keys: string) = Preferences.Live.Current.Keys.TryFind name |> Option.defaultValue keys

                match GridCommand.all |> List.tryFind (fun (_, name, keys) -> let keys = keysOf name keys in keys <> "" && (try let g = KeyGesture.Parse keys in g.Key = e.Key && g.KeyModifiers = e.KeyModifiers with _ -> false)) with
                | Some(kind, _, _) ->
                    run kind
                    e.Handled <- true
                | None -> ()
            | _ -> ()

    override _.OnTextInput(e: TextInputEventArgs) =
        base.OnTextInput e

        if editing.IsNone && not (String.IsNullOrEmpty e.Text) && not (Char.IsControl e.Text.[0]) then
            beginEdit (Some e.Text)
            e.Handled <- true
