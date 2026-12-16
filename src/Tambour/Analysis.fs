/// `tambour --analysis <socket> <app pid>`: the language service. An `FSharpChecker` over the
/// script as the worker runs it, the prelude before it, against the assemblies this app ships
/// with, so it needs no SDK. A process of its own, so that ending a worker never ends completion.
module Tambour.Analysis

open System
open System.Diagnostics
open System.IO
open System.Net.Sockets
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.EditorServices
open FSharp.Compiler.Symbols
open FSharp.Compiler.Text
open FSharp.Compiler.Tokenization
open Tambour.Protocol

let private shorten = Evaluation.shorten

let private kindOf (glyph: FSharpGlyph) =
    match glyph with
    | FSharpGlyph.Class
    | FSharpGlyph.Struct
    | FSharpGlyph.Union
    | FSharpGlyph.Type
    | FSharpGlyph.Typedef
    | FSharpGlyph.Interface
    | FSharpGlyph.Exception
    | FSharpGlyph.Enum
    | FSharpGlyph.Delegate -> "type"
    | FSharpGlyph.Module -> "module"
    | FSharpGlyph.NameSpace -> "namespace"
    | FSharpGlyph.Method
    | FSharpGlyph.OverridenMethod
    | FSharpGlyph.ExtensionMethod -> "method"
    | FSharpGlyph.Property -> "property"
    | FSharpGlyph.Field -> "field"
    | FSharpGlyph.Event -> "event"
    | FSharpGlyph.EnumMember
    | FSharpGlyph.Constant -> "constant"
    | FSharpGlyph.Variable -> "value"
    | _ -> "other"

let private text (tagged: TaggedText[]) = tagged |> Array.map (fun t -> t.Text) |> String.concat ""

/// The semantic token type a class of FCS's is drawn as, and whether what it names is mutable;
/// none for a class drawn as the grammar has it.
let classOf (c: SemanticClassificationType) : (string * bool) option =
    match c with
    | SemanticClassificationType.ReferenceType
    | SemanticClassificationType.ConstructorForReferenceType
    | SemanticClassificationType.DisposableType -> Some("class", false)
    | SemanticClassificationType.ValueType
    | SemanticClassificationType.ConstructorForValueType -> Some("struct", false)
    | SemanticClassificationType.Type
    | SemanticClassificationType.TypeDef
    | SemanticClassificationType.Exception
    | SemanticClassificationType.Delegate -> Some("type", false)
    | SemanticClassificationType.Enumeration -> Some("enum", false)
    | SemanticClassificationType.Interface -> Some("interface", false)
    | SemanticClassificationType.TypeArgument -> Some("typeParameter", false)
    | SemanticClassificationType.Module
    | SemanticClassificationType.Namespace -> Some("namespace", false)
    | SemanticClassificationType.UnionCase -> Some("enumMember", false)
    | SemanticClassificationType.Function
    | SemanticClassificationType.IntrinsicFunction -> Some("function", false)
    | SemanticClassificationType.Method
    | SemanticClassificationType.ExtensionMethod -> Some("method", false)
    | SemanticClassificationType.Property
    | SemanticClassificationType.Field
    | SemanticClassificationType.RecordField
    | SemanticClassificationType.RecordFieldAsFunction
    | SemanticClassificationType.UnionCaseField -> Some("property", false)
    | SemanticClassificationType.MutableRecordField -> Some("property", true)
    | SemanticClassificationType.MutableVar -> Some("variable", true)
    | SemanticClassificationType.Event -> Some("event", false)
    | SemanticClassificationType.NamedArgument -> Some("parameter", false)
    | SemanticClassificationType.Operator -> Some("operator", false)
    | SemanticClassificationType.ComputationExpression -> Some("keyword", false)
    | SemanticClassificationType.Literal
    | SemanticClassificationType.Value
    | SemanticClassificationType.LocalValue
    | SemanticClassificationType.DisposableTopLevelValue
    | SemanticClassificationType.DisposableLocalValue -> Some("variable", false)
    | _ -> None

/// The script's tokens from FCS's classes: one line each, in the script's own lines, none
/// overlapping. Where classes overlap, the narrower one is drawn, and of two alike the later.
let tokensOf (offset: int) (items: SemanticClassificationItem[]) : Token[] =
    let tokens = ResizeArray()

    items
    |> Array.choose (fun i ->
        let r = i.Range

        if r.StartLine > offset && r.StartLine = r.EndLine && r.EndColumn > r.StartColumn then
            classOf i.Type |> Option.map (fun c -> r.StartLine - offset, r.StartColumn, r.EndColumn, c)
        else
            None)
    |> Array.groupBy (fun (line, _, _, _) -> line)
    |> Array.sortBy fst
    |> Array.iter (fun (line, spans) ->
        // An attribute's constructor comes as a method one column into its type's name and ending
        // with it (`[<Literal>]`); the name is the type's, drawn whole.
        let isType (kind: string) = kind = "class" || kind = "struct" || kind = "type"

        let spans =
            spans
            |> Array.filter (fun (_, s, e, (kind, _)) ->
                not (kind = "method" && spans |> Array.exists (fun (_, s', e', (k, _)) -> isType k && e' = e && s' < s)))

        let width = spans |> Array.map (fun (_, _, e, _) -> e) |> Array.max
        let cells: (string * bool) option[] = Array.create width None

        for _, s, e, c in spans |> Array.sortBy (fun (_, s, e, _) -> -(e - s)) do
            for i in s .. e - 1 do
                cells.[i] <- Some c

        let mutable i = 0

        while i < width do
            match cells.[i] with
            | None -> i <- i + 1
            | Some(kind, mutable') as c ->
                let s = i

                while i < width && cells.[i] = c do
                    i <- i + 1

                tokens.Add
                    { Line = line
                      StartColumn = s
                      EndColumn = i
                      Kind = kind
                      Mutable = mutable' })

    tokens.ToArray()

/// Documentation as a reader reads it, as Markdown: the summary's lines as they were written, less
/// their common indent; a code element as code, a reference by its name, paragraphs apart. Inside
/// a fenced block every space is kept; outside, a run of them is one.
let readable (xml: string) =
    try
        let root = Xml.Linq.XElement.Parse("<doc>" + xml + "</doc>", Xml.Linq.LoadOptions.PreserveWhitespace)
        let summary = root.Element(Xml.Linq.XName.Get "summary") |> Option.ofObj |> Option.defaultValue root
        let out = Text.StringBuilder()

        let rec walk (node: Xml.Linq.XNode) =
            match node with
            | :? Xml.Linq.XText as t -> out.Append(t.Value.Replace("\r", "")) |> ignore
            | :? Xml.Linq.XElement as e ->
                match e.Name.LocalName with
                | "see"
                | "seealso"
                | "paramref"
                | "typeparamref" when e.IsEmpty ->
                    let name =
                        [ "cref"; "name"; "langword" ]
                        |> List.tryPick (fun a -> e.Attribute(Xml.Linq.XName.Get a) |> Option.ofObj)
                        |> Option.map (fun a -> a.Value)
                        |> Option.defaultValue ""

                    // `T:Marey.Plot.Geom` reads as `Geom`.
                    let name = if name.Length > 2 && name.[1] = ':' then name.Substring 2 else name
                    out.Append(name.Split('.') |> Array.last) |> ignore
                | "c" -> out.Append('`').Append(e.Value).Append('`') |> ignore
                | "code" -> out.Append("\n```\n").Append(e.Value.Trim('\n', '\r')).Append("\n```\n") |> ignore
                | "para" ->
                    out.Append "\n\n" |> ignore

                    for n in e.Nodes() do
                        walk n

                    out.Append "\n\n" |> ignore
                | _ ->
                    for n in e.Nodes() do
                        walk n
            | _ -> ()

        for n in summary.Nodes() do
            walk n

        let lines = out.ToString().Split('\n')
        let indent (l: string) = l.Length - l.TrimStart(' ').Length

        let common =
            lines |> Array.filter (fun l -> l.Trim() <> "") |> Array.map indent |> Array.fold min Int32.MaxValue

        let mutable fenced = false

        let kept =
            [ for l in lines ->
                  let l = if l.Trim() = "" then "" else l.Substring(min common (indent l)).TrimEnd()

                  if l.TrimStart().StartsWith "```" then
                      fenced <- not fenced
                      l.Trim()
                  elif fenced then
                      l
                  else
                      let lead = indent l
                      l.Substring(0, lead) + Text.RegularExpressions.Regex.Replace(l.Substring lead, @"\s+", " ") ]

        Text.RegularExpressions.Regex.Replace(String.Join("\n", kept), @"\n{3,}", "\n\n").Trim('\n', ' ')
    with _ ->
        ""

/// Each library's documentation file, read once, by member signature.
let private documented = Collections.Concurrent.ConcurrentDictionary<string, Map<string, string>>()

let private docOf (doc: FSharpXmlDoc) =
    match doc with
    | FSharpXmlDoc.FromXmlText x -> readable (String.concat "\n" (x.GetElaboratedXmlLines()))
    | FSharpXmlDoc.FromXmlFile(dll, signature) ->
        let file = Path.ChangeExtension(dll, ".xml")

        let members =
            documented.GetOrAdd(
                file,
                fun file ->
                    try
                        Xml.Linq.XDocument.Load(file).Descendants(Xml.Linq.XName.Get "member")
                        |> Seq.choose (fun m ->
                            m.Attribute(Xml.Linq.XName.Get "name")
                            |> Option.ofObj
                            |> Option.map (fun n -> n.Value, String.concat "" (m.Nodes() |> Seq.map string)))
                        |> Seq.distinctBy fst
                        |> Map.ofSeq
                    with _ ->
                        Map.empty
            )

        members.TryFind signature |> Option.map readable |> Option.defaultValue ""
    | FSharpXmlDoc.None -> ""

let private glyphNames = Collections.Concurrent.ConcurrentDictionary<FSharpGlyph, string>()

/// Once for each glyph: `string` of a union case goes through reflection, slow enough over the
/// thousand entries of a list for its owner to wait on it.
let private glyphOf (glyph: FSharpGlyph) = glyphNames.GetOrAdd(glyph, fun g -> string g)

/// The assemblies this app supplies a script: FSharp.Core and Marey from its directory, and the
/// table binder a project's prelude reads its tables with, and RichDisplay, which a table implements
/// and a script may register displays with, as the worker's session has it.
let private ownReferences () =
    [| Path.Combine(AppContext.BaseDirectory, "FSharp.Core.dll")
       yield! Directory.GetFiles(AppContext.BaseDirectory, "Marey*.dll") |> Array.sort
       Path.Combine(AppContext.BaseDirectory, "Tambour.Data.dll")
       Path.Combine(AppContext.BaseDirectory, "Apache.Arrow.dll")
       Path.Combine(AppContext.BaseDirectory, "RichDisplay.dll") |]

/// The assemblies a script is checked against: the runtime's own, this app's, and whatever else
/// the app states. The runtime's are its implementation assemblies, as FSI compiles against them;
/// no reference pack is needed.
let private referencesFor (stated: string[]) =
    let runtime = Path.GetDirectoryName(typeof<obj>.Assembly.Location)

    [| for f in Directory.GetFiles(runtime, "*.dll") do
           let n = Path.GetFileName f

           if (n.StartsWith "System." || n = "netstandard.dll" || n = "mscorlib.dll") && not (n.Contains "Native") then
               f
       yield! ownReferences ()
       yield! stated |]

/// A script's options without the references its directives make to an assembly this app
/// supplies. `#r "nuget: Marey.Sim"` restores the newest Marey on nuget.org, which the checker
/// would take before the app's, while the worker's session runs on the app's, loaded first.
let withoutShadowed (own: string[]) (options: string[]) =
    let names = own |> Array.map Path.GetFileName |> Set.ofArray |> Set.map (fun n -> n.ToLowerInvariant())

    options
    |> Array.filter (fun o ->
        not (o.StartsWith "-r:" && names.Contains((Path.GetFileName(o.Substring 3)).ToLowerInvariant())))

/// A plain identifier: what a theme, a placement or a geom is named by.
let private identifier = Text.RegularExpressions.Regex(@"^[A-Za-z_][A-Za-z0-9_]*$")

/// A time zone's id as a script may name it: `utc`, `local`, `Europe/Berlin`, `Etc/GMT+5`.
let private zoneId = Text.RegularExpressions.Regex(@"^[A-Za-z0-9_+\-/]*$")

/// The edit an action names, or why there is none.
let actionOf (spec: ActionSpec) : Result<Tambour.Edits.Edits.Action, string> =
    let named (make: string -> Tambour.Edits.Edits.Action) =
        if not (isNull spec.Text) && identifier.IsMatch spec.Text then Ok(make spec.Text)
        else Error $"{spec.Kind} wants a name, not {spec.Text}"

    let text (make: string -> Tambour.Edits.Edits.Action) = Ok(make (if isNull spec.Text then "" else spec.Text))

    match spec.Kind with
    | "title" -> text Tambour.Edits.Edits.Title
    | "x label" -> text Tambour.Edits.Edits.XLabel
    | "y label" -> text Tambour.Edits.Edits.YLabel
    | "log y" -> Ok Tambour.Edits.Edits.YLog
    | "y domain" when Double.IsFinite spec.Lo && Double.IsFinite spec.Hi && spec.Lo < spec.Hi ->
        Ok(Tambour.Edits.Edits.YDomain(spec.Lo, spec.Hi))
    | "y domain" -> Error "a domain wants two finite ends, the lower first"
    | "theme" -> named Tambour.Edits.Edits.ThemeIs
    | "legend" -> named Tambour.Edits.Edits.Legend
    | "colour by" -> named Tambour.Edits.Edits.ColorBy
    | "facet" -> named Tambour.Edits.Edits.Facet
    | "fit" -> Ok Tambour.Edits.Edits.Fit
    | "layer" -> named Tambour.Edits.Edits.AddLayer
    | "time x" when isNull spec.Text || zoneId.IsMatch spec.Text -> Ok(Tambour.Edits.Edits.XTime(if isNull spec.Text then "" else spec.Text))
    | "time x" -> Error $"time x wants a zone: utc, local or an id such as Europe/Berlin, not {spec.Text}"
    | "logit y" -> Ok Tambour.Edits.Edits.YLogit
    | "asinh y" -> Ok(Tambour.Edits.Edits.YAsinh(if Double.IsFinite spec.Lo && spec.Lo > 0.0 then spec.Lo else 1.0))
    | "log colour" -> Ok Tambour.Edits.Edits.ColorLog
    | "colorbar below" -> Ok Tambour.Edits.Edits.ColorbarBelow
    | "rasterize" -> Ok(Tambour.Edits.Edits.Rasterized(if Double.IsFinite spec.Lo && spec.Lo > 0.0 then spec.Lo else 300.0))
    | other -> Error $"no action is called {other}"

let private outcomeOf (kind: string) (outcome: Tambour.Edits.Edits.Outcome) : ActionOutcome =
    match outcome with
    | Tambour.Edits.Edits.Structural note -> { Kind = kind; Outcome = "structural"; Note = note }
    | Tambour.Edits.Edits.Fallback note -> { Kind = kind; Outcome = "fallback"; Note = note }
    | Tambour.Edits.Edits.Refused note -> { Kind = kind; Outcome = "refused"; Note = note }

/// A tooltip's text: each overload's signature, and the first one's documentation; the others are
/// listed by their signatures alone.
let private tipOf (id: int) (elements: ToolTipElement list) : Hovered =
    let shown =
        elements
        |> List.collect (function
            | ToolTipElement.Group items -> items |> List.map (fun i -> text i.MainDescription)
            | ToolTipElement.CompositionError e -> [ e ]
            | ToolTipElement.None -> [])
        |> String.concat "\n"

    let doc =
        elements
        |> List.tryPick (function
            | ToolTipElement.Group(i :: _) -> Some(docOf i.XmlDoc)
            | _ -> None)
        |> Option.defaultValue ""

    { Id = id; Text = shorten shown; Doc = doc }

/// Whether a script opens with a top-level `module Name`: its first line that is not blank or a
/// line comment.
let ownsModule (script: string) =
    let first =
        (if isNull script then "" else script).Split('\n')
        |> Array.map (fun l -> l.Trim())
        |> Array.tryFind (fun l -> l <> "" && not (l.StartsWith "//"))

    match first with
    | Some l -> Text.RegularExpressions.Regex.IsMatch(l, @"^module\s+(rec\s+)?[A-Za-z_][\w.`]*$")
    | None -> false

/// Marey's findings in the script's own lines, from the text the checker saw, `offset` lines of
/// prelude before the script. A finding in the prelude is dropped, and so is a fix with an edit
/// there, since the script cannot make it.
let findingsOf (offset: int) (findings: Marey.Witnesses.Finding list) : Finding[] =
    let inScript (r: range) = r.StartLine > offset

    findings
    |> List.filter (fun f -> inScript f.Range)
    |> List.map (fun f ->
        { Code = f.Code
          Message = shorten f.Message
          StartLine = f.Range.StartLine - offset
          StartColumn = f.Range.StartColumn
          EndLine = f.Range.EndLine - offset
          EndColumn = f.Range.EndColumn
          Fixes =
            f.Fixes
            |> List.filter (fun fix -> fix.Edits |> List.forall (fun e -> inScript e.Range))
            |> List.map (fun fix ->
                { Title = fix.Title
                  Edits =
                    fix.Edits
                    |> List.map (fun e ->
                        { StartLine = e.Range.StartLine - offset
                          StartColumn = e.Range.StartColumn
                          EndLine = e.Range.EndLine - offset
                          EndColumn = e.Range.EndColumn
                          Text = e.Text })
                    |> Array.ofList })
            |> Array.ofList })
    |> Array.ofList

/// The script after a fix: its edits made together, each where it was in the script before, from
/// the last so that the earlier ones stay where they are. Two at one place go in in their order.
let applyFix (script: string) (fix: Fix) =
    let starts =
        let lines = script.Split('\n')
        Array.scan (fun s (l: string) -> s + l.Length + 1) 0 lines

    let offsetOf line column =
        let line = max 1 (min (starts.Length - 1) line)
        min script.Length (starts.[line - 1] + max 0 column)

    fix.Edits
    |> Array.indexed
    |> Array.sortByDescending (fun (i, e) -> e.StartLine, e.StartColumn, i)
    |> Array.fold
        (fun (text: string) (_, e) ->
            let s = offsetOf e.StartLine e.StartColumn
            let t = max s (offsetOf e.EndLine e.EndColumn)
            text.Substring(0, s) + e.Text + text.Substring t)
        script

/// Whether a script is given its directory's table prelude without loading it: there is one beside
/// it, and the script has no `#load` of it of its own.
let loadsTables (path: string) (script: string) =
    let directory = Path.GetDirectoryName(Path.GetFullPath path)

    File.Exists(Path.Combine(directory, Tambour.Data.Prelude.FileName))
    && Path.GetFileName path <> Tambour.Data.Prelude.FileName
    && not (Tambour.Data.Prelude.loaded script)

/// The last check of a script: what was checked, as the checker saw it, and what it found.
type private Recent =
    { /// The path the script was asked about, empty for none.
      Key: string
      /// The text checked, the prelude's lines before the script, cut into its lines.
      Lines: string[]
      /// The file the checker was told the text is.
      File: string
      Parsing: FSharpParsingOptions
      Parse: FSharpParseFileResults
      Results: FSharpCheckFileResults }

/// Whether a completion's qualifier, if it has one, is a name and not an expression: `a.b.` and not
/// `(f x).` or `xs.[0].`. A name is looked up in the scope a check left; an expression needs the
/// text it is in checked.
let namedQualifier (lineText: string) (partial: PartialLongName) =
    match partial.LastDotPos with
    | None -> true
    | Some dot ->
        let c = if dot > 0 && dot <= lineText.Length then lineText.[dot - 1] else ' '
        Char.IsLetterOrDigit c || c = '_' || c = '\''

/// Where a text, as lines, differs from an earlier one: the lines the two have the same before,
/// then how many lines differ in the text, and how many in the earlier one.
let edited (earlier: string[]) (now: string[]) =
    let same (a: string) (b: string) = String.Equals(a, b, StringComparison.Ordinal)
    let n, m = now.Length, earlier.Length
    let mutable before = 0

    while before < n && before < m && same now.[before] earlier.[before] do
        before <- before + 1

    let mutable after = 0

    while after < n - before && after < m - before && same now.[n - 1 - after] earlier.[m - 1 - after] do
        after <- after + 1

    before, n - before - after, m - before - after

/// Whether a text, as lines, differs from an earlier one only about a line of it (from 0): the
/// lines that differ, the line among them, at most two of them on either side. One line edited,
/// a line broken in two or two joined, a line put in or taken out.
let nearby (earlier: string[]) (now: string[]) (line: int) =
    let before, changedNow, changedEarlier = edited earlier now
    (changedNow = 0 && changedEarlier = 0) || (changedNow <= 2 && changedEarlier <= 2 && line >= before && line < before + changedNow)

/// A line's code, roughly: its strings and its line comment blanked out.
let private codeOf (line: string) =
    Text.RegularExpressions.Regex.Replace(line, "\"(?:[^\"\\\\]|\\\\.)*\"|//.*$", fun m -> String(' ', m.Length))

/// The names a line's code uses that do not follow a dot: a member's are not names in scope.
let private namesIn = Text.RegularExpressions.Regex(@"(?<![\w'.])[A-Za-z_][\w']*")
let private keywords = set FSharpKeywords.KeywordNames

/// What a check of lines `earlier` says of the completion at `column` of line `line` (from 0) of
/// lines `now`, where they differ only about it: nothing, where those lines open something, or
/// make the name a qualifier begins with, so that it may now mean another thing than the check
/// knew; else the names those lines use that the check may not have seen, but for the one being
/// typed, to put beside the names in scope it found.
let unseen (earlier: string[]) (now: string[]) (line: int) (column: int) (qualifier: string list) : string list option =
    let before, changedNow, changedEarlier = edited earlier now
    let codeNow = now.[before .. before + changedNow - 1] |> Array.map codeOf
    let codeEarlier = earlier.[before .. before + changedEarlier - 1] |> Array.map codeOf

    let directive (l: string) =
        let l = l.TrimStart()
        l.StartsWith "#" || l.StartsWith "open "

    if Array.exists directive codeNow || Array.exists directive codeEarlier then
        None
    else
        // The name being typed and the qualifier before it, `a.b.c` from where `a` begins.
        let typing =
            if line >= before && line < before + changedNow then
                let l = codeNow.[line - before]
                let mutable s = min column l.Length

                while s > 0 && (Char.IsLetterOrDigit l.[s - 1] || l.[s - 1] = '_' || l.[s - 1] = '\'' || l.[s - 1] = '.') do
                    s <- s - 1

                s
            else
                -1

        let used =
            codeNow
            |> Array.mapi (fun i l ->
                namesIn.Matches l
                |> Seq.filter (fun m -> not (before + i = line && m.Index >= typing && m.Index <= column))
                |> Seq.map (fun m -> m.Value)
                |> Array.ofSeq)
            |> Array.concat

        match qualifier with
        | root :: _ when used |> Array.contains root -> None
        | _ :: _ -> Some []
        | [] -> Some(used |> Array.filter (fun n -> not (keywords.Contains n)) |> Array.distinct |> List.ofArray)

/// The language service for one prelude.
type Service(init: AnalysisInit) =
    let checker = FSharpChecker.Create()

    let prelude =
        match init.Prelude with
        | null -> ""
        | p when p.EndsWith "\n" -> p
        | p -> p + "\n"

    /// The lines put before the script: the prelude's, and one each side for a workspace's tables.
    let offset = prelude.Split('\n').Length + 1
    let references = referencesFor init.References |> Array.map (fun r -> "-r:" + r)
    let own = ownReferences ()

    let mutable options: (string * string * FSharpProjectOptions) option = None

    /// The options for a script, made again only when its path or its directives change.
    let optionsFor (path: string) (full: string) =
        let directives =
            full.Split('\n') |> Array.filter (fun l -> l.TrimStart().StartsWith "#") |> String.concat "\n"

        match options with
        | Some(p, d, o) when p = path && d = directives -> o
        | _ ->
            let o, _ =
                checker.GetProjectOptionsFromScript(
                    path,
                    SourceText.ofString full,
                    assumeDotNetFramework = false,
                    useSdkRefs = false,
                    otherFlags = [| "--targetprofile:netcore"; "--simpleresolution"; "--noframework"; "--define:TAMBOUR" |]
                )
                |> Async.RunSynchronously

            let o = { o with OtherOptions = Array.append (withoutShadowed own o.OtherOptions) references }
            options <- Some(path, directives, o)
            o

    let pathOf (path: string) = if String.IsNullOrEmpty path then Path.Combine(Environment.CurrentDirectory, "script.fsx") else path

    /// What goes before a script: the prelude, and where the script's directory has the prelude of
    /// its tables and the script does not load it itself, that loaded before and opened after, so
    /// every script there has its tables without saying so; blank lines in their place otherwise,
    /// the same number always. Only blank lines where the script opens with a module of its own
    /// (the project's prelude.fsx), which must come first and is compiled, under `#load`, without
    /// the prelude's opens.
    let before (path: string) (script: string) =
        if ownsModule script then
            String.replicate offset "\n"
        elif not (String.IsNullOrEmpty path) && loadsTables path script then
            $"#load \"{Tambour.Data.Prelude.FileName}\"\n" + prelude + "open Prelude\n"
        else
            "\n" + prelude + "\n"

    /// The options for a carried Marey file's project, made once per project: its files in
    /// order, against the app's assemblies but the project's own, named as its own so the
    /// assemblies it is a friend of let it see their internals.
    let carriedOptions = Collections.Generic.Dictionary<string, FSharpProjectOptions>()

    let optionsOfProject (files: string[]) (assembly: string) =
        match carriedOptions.TryGetValue assembly with
        | true, o -> o
        | _ ->
            let own = assembly + ".dll"

            let references =
                [| yield! referencesFor [||] |> Array.filter (fun r -> not (String.Equals(Path.GetFileName r, own, StringComparison.OrdinalIgnoreCase)))
                   // The one third-party library a Marey project uses, as the app ships it.
                   for pattern in [ "SkiaSharp*.dll"; "HarfBuzzSharp*.dll" ] do
                       yield! Directory.GetFiles(AppContext.BaseDirectory, pattern) |]
                |> Array.distinct
                |> Array.map (fun r -> "-r:" + r)

            let argv =
                [| "--noframework"
                   "--targetprofile:netcore"
                   "--target:library"
                   $"--out:{own}"
                   "--nowarn:FS0044;FS0057;FS3370"
                   yield! references
                   yield! files |]

            let project = Path.Combine(Path.GetDirectoryName files.[0], assembly + ".fsproj")
            let o = checker.GetProjectOptionsFromCommandLineArgs(project, argv)
            carriedOptions.[assembly] <- o
            o

    /// The lines before what the editor shows: the prelude's for a script, none for a carried file.
    let offsetOf (path: string) = if Sources.isCarried path then 0 else offset

    let lineOf (full: string) (line: int) =
        let lines = full.Split('\n')
        if line >= 1 && line <= lines.Length then lines.[line - 1].TrimEnd('\r') else ""

    /// The last check of each of the scripts checked last, the latest first, read without waiting
    /// by a completion answered beside a check under way.
    let mutable recent: Recent list = []
    let keyOf (path: string) = if isNull path then "" else path

    let checkWith (key: string) (path: string) (full: string) (options: FSharpProjectOptions) =
        let parse, answer =
            checker.ParseAndCheckFileInProject(path, full.GetHashCode(), SourceText.ofString full, options)
            |> Async.RunSynchronously

        match answer with
        | FSharpCheckFileAnswer.Succeeded results ->
            let latest =
                { Key = key
                  Lines = full.Split '\n'
                  File = path
                  Parsing = fst (checker.GetParsingOptionsFromProjectOptions options)
                  Parse = parse
                  Results = results }

            // Checks are made one at a time, so this is the only writer.
            Threading.Volatile.Write(&recent, latest :: (recent |> List.filter (fun r -> r.Key <> key) |> List.truncate 3))

            path, full, parse, results
        | FSharpCheckFileAnswer.Aborted -> failwith "the check was aborted"

    /// A script as the checker sees it: what goes before it, then the script; a carried file as it is.
    let fullOf (path: string) (script: string) =
        if Sources.isCarried path then script else before path script + script

    /// A script checked with what goes before it; a carried file of Marey's in its project.
    let check (path: string) (script: string) =
        if Sources.isCarried path then
            match Sources.projectOf path with
            | Some(files, file, assembly) -> checkWith (keyOf path) file script (optionsOfProject files assembly)
            | None -> failwith $"{path} is not in a project the app can check"
        else
            let full = fullOf path script
            checkWith (keyOf path) (pathOf path) full (optionsFor (pathOf path) full)

    /// The completion list at a place from the last check of the script, where the script has
    /// changed since only about the place: the text parsed again, a matter of milliseconds, and the
    /// names in scope as that check found them, so that the list need not wait for a check of each
    /// letter typed. None where that check is not one to go by: of another script, changed
    /// elsewhere too, a qualifier that is an expression, or a list that comes out empty.
    let recently (path: string) (script: string) (line: int) (column: int) =
        match Threading.Volatile.Read &recent |> List.tryFind (fun r -> r.Key = keyOf path) with
        | Some r when line >= 1 ->
            let full = fullOf path script
            let lines = full.Split '\n'

            if line > lines.Length || not (nearby r.Lines lines (line - 1)) then
                None
            else
                let lineText = lines.[line - 1].TrimEnd '\r'
                let partial = QuickParse.GetPartialLongNameEx(lineText, column - 1)

                match (if namedQualifier lineText partial then unseen r.Lines lines (line - 1) column partial.QualifyingIdents else None) with
                | None -> None
                | Some extra ->
                    let parse =
                        if lines.Length = r.Lines.Length && Array.forall2 (fun (a: string) b -> String.Equals(a, b, StringComparison.Ordinal)) lines r.Lines then
                            r.Parse
                        else
                            checker.ParseFile(r.File, SourceText.ofString full, r.Parsing) |> Async.RunSynchronously

                    let decls = r.Results.GetDeclarationListInfo(Some parse, line, lineText, partial)

                    if decls.Items.Length = 0 then
                        None
                    else
                        let listed = decls.Items |> Array.map (fun i -> i.NameInList) |> set
                        Some(decls, extra |> List.filter (fun n -> not (listed.Contains n)))
        | _ -> None

    /// The completion list at a place: from the last check where it will do, else from a check.
    let declarations (path: string) (script: string) (line: int) (column: int) =
        match (try recently path script line column with _ -> None) with
        | Some found -> found
        | None ->
            let _, full, parse, results = check path script
            let lineText = lineOf full line
            let partial = QuickParse.GetPartialLongNameEx(lineText, column - 1)
            results.GetDeclarationListInfo(Some parse, line, lineText, partial), []

    /// The list's entries, and after them the names the lines edited since the check use.
    let completionsOf (at: At) (decls: DeclarationListInfo, extra: string list) : Completions =
        { Id = at.Id
          Items =
            Array.append
                (decls.Items
                 |> Array.map (fun i ->
                     { Name = i.NameInList
                       Insert = i.NameInCode
                       Kind = kindOf i.Glyph
                       Glyph = glyphOf i.Glyph }))
                (extra
                 |> Array.ofList
                 |> Array.map (fun n ->
                     { Name = n
                       Insert = n
                       Kind = "value"
                       Glyph = glyphOf FSharpGlyph.Variable })) }

    let describedBy (entry: Entry) (decls: DeclarationListInfo, _: string list) =
        decls.Items |> Array.tryFind (fun i -> i.NameInList = entry.Name)

    /// The identifier at a column, as FCS wants it: its names and the column just past it.
    let island (lineText: string) (column: int) =
        QuickParse.GetCompleteIdentifierIsland false lineText column
        |> Option.orElse (if column > 0 then QuickParse.GetCompleteIdentifierIsland false lineText (column - 1) else None)
        |> Option.map (fun (ident, columnEnd, _) -> List.ofArray (ident.Split '.'), columnEnd)

    member _.Offset = offset

    member _.Check(source: Source) : Checked =
        let carried = Sources.isCarried source.Path
        let offset = offsetOf source.Path
        let path, _, parse, results = check source.Path source.Text

        // The tables beside the script, read only for a message that a name is not defined.
        let tables =
            lazy
                (let file = Path.Combine(Path.GetDirectoryName(Path.GetFullPath path), Tambour.Data.Prelude.FileName)
                 if File.Exists file then Tambour.Data.Prelude.tablesIn (File.ReadAllText file) else [])

        let diagnostics =
            results.Diagnostics
            |> Array.filter (fun d -> String.Equals(Path.GetFullPath d.FileName, Path.GetFullPath path, StringComparison.Ordinal))
            |> Array.map (fun d ->
                let inPrelude = d.StartLine <= offset

                { Severity =
                    match d.Severity with
                    | FSharpDiagnosticSeverity.Error -> "error"
                    | FSharpDiagnosticSeverity.Warning -> "warning"
                    | _ -> "info"
                  Code = d.ErrorNumberText
                  Message =
                    (if inPrelude then "in the prelude: " else "")
                    + (if d.Message.Contains "is not defined" then Tambour.Data.Prelude.hint (tables.Force()) (shorten d.Message) else shorten d.Message)
                  StartLine = (if inPrelude then 1 else d.StartLine - offset)
                  StartColumn = (if inPrelude then 0 else d.StartColumn)
                  EndLine = (if inPrelude then 1 else d.EndLine - offset)
                  EndColumn = (if inPrelude then 0 else d.EndColumn) })

        { Id = source.Id
          // Marey's own source is shown, not edited: its problems and fixes are not the reader's.
          Diagnostics = (if carried then [||] else diagnostics)
          Findings = (if carried then [||] else findingsOf offset (Marey.Witnesses.Findings.ofFile parse results))
          Tokens = tokensOf offset (results.GetSemanticClassification None) }

    member _.Complete(at: At) : Completions =
        completionsOf at (declarations at.Path at.Text (at.Line + offsetOf at.Path) at.Column)

    /// The completion list at a place from the last check alone, without a check of its own;
    /// none where that check will not do.
    member _.TryComplete(at: At) : Completions option =
        recently at.Path at.Text (at.Line + offsetOf at.Path) at.Column |> Option.map (completionsOf at)

    member _.Hover(at: At) : Hovered =
        let offset = offsetOf at.Path
        let _, full, _, results = check at.Path at.Text
        let line = at.Line + offset
        let lineText = lineOf full line

        let elements =
            match island lineText at.Column with
            | None -> []
            | Some(names, columnEnd) ->
                let (ToolTipText elements) = results.GetToolTip(line, columnEnd, lineText, names, FSharpTokenTag.Identifier)
                elements

        tipOf at.Id elements

    /// A completion list's entry as its tooltip shows it: the entry of that name in the list at the
    /// place, nothing where there is none.
    member _.Describe(entry: Entry) : Hovered =
        match describedBy entry (declarations entry.Path entry.Text (entry.Line + offsetOf entry.Path) entry.Column) with
        | Some item ->
            let (ToolTipText elements) = item.Description
            tipOf entry.Id elements
        | None -> { Id = entry.Id; Text = ""; Doc = "" }

    /// An entry's description from the last check alone; none where that check will not do or
    /// does not have the entry.
    member _.TryDescribe(entry: Entry) : Hovered option =
        recently entry.Path entry.Text (entry.Line + offsetOf entry.Path) entry.Column
        |> Option.bind (describedBy entry)
        |> Option.map (fun item ->
            let (ToolTipText elements) = item.Description
            tipOf entry.Id elements)

    member _.Signature(at: At) : Signatures =
        let offset = offsetOf at.Path
        let _, full, _, results = check at.Path at.Text
        let line = at.Line + offset
        let lineText = lineOf full line

        // The unclosed parenthesis before the place, and the commas between them at its depth.
        let mutable depth = 0
        let mutable commas = 0
        let mutable opening = -1
        let mutable i = min (at.Column - 1) (lineText.Length - 1)

        while opening < 0 && i >= 0 do
            match lineText.[i] with
            | ')' -> depth <- depth + 1
            | '(' when depth = 0 -> opening <- i
            | '(' -> depth <- depth - 1
            | ',' when depth = 0 -> commas <- commas + 1
            | _ -> ()

            i <- i - 1

        let before = if opening > 0 then lineText.Substring(0, opening).TrimEnd().Length else 0

        match (if before > 0 then island lineText (before - 1) else None) with
        | None ->
            { Id = at.Id
              Methods = [||]
              Active = 0
              Parameter = 0 }
        | Some(names, columnEnd) ->
            let group = results.GetMethods(line, columnEnd, lineText, Some names)

            let shown =
                group.Methods
                |> Array.map (fun m ->
                    let parameters = m.Parameters |> Array.map (fun p -> text p.Display) |> String.concat ", "
                    shorten $"{group.MethodName}({parameters}) : {text m.ReturnTypeText}")

            let active =
                group.Methods
                |> Array.tryFindIndex (fun m -> m.Parameters.Length > commas)
                |> Option.defaultValue 0

            { Id = at.Id
              Methods = shown
              Active = active
              Parameter = commas }

    member _.Uses(at: At) : Used =
        let offset = offsetOf at.Path
        let path, full, _, results = check at.Path at.Text
        let line = at.Line + offset
        let lineText = lineOf full line

        let none =
            { Id = at.Id
              Name = ""
              Spans = [||]
              Renamable = false }

        match island lineText at.Column with
        | None -> none
        | Some(names, columnEnd) ->
            match results.GetSymbolUseAtLocation(line, columnEnd, lineText, names) with
            | None -> none
            | Some symbolUse ->
                let symbol = symbolUse.Symbol
                let name = symbol.DisplayName

                let spans =
                    results.GetUsesOfSymbolInFile symbol
                    |> Array.map (fun u -> u.Range)
                    |> Array.filter (fun r -> r.StartLine > offset && r.StartLine = r.EndLine)
                    // A use spelled `Module.name` covers the whole path; the name is its end.
                    |> Array.map (fun r ->
                        { StartLine = r.StartLine - offset
                          StartColumn = max r.StartColumn (r.EndColumn - name.Length)
                          EndLine = r.EndLine - offset
                          EndColumn = r.EndColumn })
                    |> Array.distinct

                let renamable =
                    match symbol.DeclarationLocation with
                    | Some r -> String.Equals(Path.GetFullPath r.FileName, Path.GetFullPath path, StringComparison.Ordinal) && r.StartLine > offset
                    | None -> false

                { Id = at.Id
                  Name = name
                  Spans = spans
                  Renamable = renamable }

    /// Where the symbol at a place is defined: in the script, in a file beside it, or in the source
    /// the app carries of Marey or FSharp.Core; nowhere it can show for the rest (.NET's own).
    member _.Definition(at: At) : Defined =
        let offset = offsetOf at.Path
        let path, full, _, results = check at.Path at.Text
        let line = at.Line + offset
        let lineText = lineOf full line

        let found kind file line column name assembly =
            { Id = at.Id
              Kind = kind
              File = file
              Line = line
              Column = column
              Name = name
              Assembly = assembly }

        match island lineText at.Column |> Option.bind (fun (names, columnEnd) -> results.GetSymbolUseAtLocation(line, columnEnd, lineText, names)) with
        | None -> found "none" "" 0 0 "" ""
        | Some u ->
            let symbol = u.Symbol
            let assembly = try symbol.Assembly.SimpleName with _ -> ""
            let name = try symbol.FullName with _ -> symbol.DisplayName
            let none () = found "none" "" 0 0 name assembly

            match symbol.DeclarationLocation with
            | None -> none ()
            // In a carried file of Marey's, checked from where it is written on disk.
            | Some r when (Sources.carriedOf r.FileName).IsSome -> found "source" (Sources.carriedOf r.FileName).Value r.StartLine r.StartColumn name assembly
            | Some r when String.Equals(Path.GetFullPath r.FileName, Path.GetFullPath path, StringComparison.Ordinal) ->
                // Before the script are only the prelude's opens, which define nothing to go to.
                if r.StartLine > offset then found "script" "" (r.StartLine - offset) r.StartColumn name assembly else none ()
            | Some r ->
                match Sources.locate assembly r.FileName with
                | Some file -> found "source" file r.StartLine r.StartColumn name assembly
                | None when File.Exists r.FileName -> found "file" (Path.GetFullPath r.FileName) r.StartLine r.StartColumn name assembly
                | None -> none ()

    /// What each action would come to for a figure, and the columns its rows have.
    member _.Actions(f: FigureIn) : ActionsFor =
        let outcomes =
            Tambour.Edits.Edits.outcomes f.Path f.Figure f.Text
            |> List.map (fun (kind, outcome) -> outcomeOf kind outcome)
            |> Array.ofList

        // The block is found in the text the checker saw, the prelude before the script.
        let path, full, _, results = check f.Path f.Text

        let columns =
            Tambour.Edits.Edits.blockRange path f.Figure full
            |> Option.map (Tambour.Edits.Edits.columns results)
            |> Option.defaultValue []
            |> Array.ofList

        { Id = f.Id
          Outcomes = outcomes
          Columns = columns }

    /// An action done to a figure: the new script, or the old one where it was refused.
    member _.Act(a: ActionOn) : Acted =
        match actionOf a.Action with
        | Error why ->
            { Id = a.Id
              Text = a.Text
              Outcome = { Kind = a.Action.Kind; Outcome = "refused"; Note = why } }
        | Ok action ->
            let text, outcome = Tambour.Edits.Edits.apply a.Path a.Figure action a.Text

            { Id = a.Id
              Text = text
              Outcome = outcomeOf a.Action.Kind outcome }

/// The script the service checks as it starts, so that the first script the editor asks about does
/// not pay for compiling the checker's paths: records, units, lambdas, a pipeline, Marey's plot.
let private warmup =
    """type Row = { Time: float<s>; Displacement: float<m>; Sample: string }
let rows = Array.init 200 (fun i -> let t = float i * 0.01<s> in { Time = t; Displacement = 0.5 * 9.81<m/s^2> * t * t; Sample = string (i % 3) })
let peak = rows |> Array.maxBy (fun r -> r.Displacement) |> fun r -> $"{r.Sample}: {r.Displacement}"
let figure =
    plot rows {
        x U.second (fun r -> r.Time)
        y U.metre (fun r -> r.Displacement)
        color (fun r -> r.Sample)
        layer GeomPoint
    }
"""

/// Connects to the app's socket and answers it until it closes or the app's process `app` ends.
let run (socketPath: string) (app: int) : int =
    Worker.outlive app
    use socket = new Socket(AddressFamily.Unix, SocketType.Stream, ProtocolType.Unspecified)
    socket.Connect(UnixDomainSocketEndPoint socketPath)
    use connection = new Connection(new NetworkStream(socket, true))
    let send (reply: AnalysisReply) = connection.Send(Codec.encodeAnalysisReply reply)
    let mutable service: Service option = None

    let idOf (request: AnalysisRequest) =
        match request with
        | AnalysisRequest.Start _ -> 0
        | AnalysisRequest.Check s -> s.Id
        | AnalysisRequest.Complete a
        | AnalysisRequest.Hover a
        | AnalysisRequest.Signature a
        | AnalysisRequest.Uses a
        | AnalysisRequest.Definition a -> a.Id
        | AnalysisRequest.Actions f -> f.Id
        | AnalysisRequest.Act a -> a.Id
        | AnalysisRequest.Plotted f -> f.Id
        | AnalysisRequest.Describe e -> e.Id

    let handle (request: AnalysisRequest) =
        match request, service with
        | AnalysisRequest.Start init, _ ->
            let s = Service init
            // The first check and completion compile the checker's own paths; done here, on a
            // script like the user's, before the editor asks.
            s.Check { Id = 0; Text = warmup; Path = null } |> ignore
            let typed = warmup + "let mean = rows |> Array.averageBy (fun r -> r.Dis"
            let at: At = { Id = 0; Text = typed; Path = null; Line = typed.Split('\n').Length; Column = typed.Length - typed.LastIndexOf '\n' - 1 }
            s.TryComplete at |> ignore
            service <- Some s
            send (AnalysisReply.Started (DateTime.Now - Process.GetCurrentProcess().StartTime).TotalMilliseconds)
        | _, None -> send (AnalysisReply.Failed(idOf request, "the language service has not been started"))
        | AnalysisRequest.Check s, Some service -> send (AnalysisReply.Checked(service.Check s))
        | AnalysisRequest.Complete a, Some service -> send (AnalysisReply.Completions(service.Complete a))
        | AnalysisRequest.Hover a, Some service -> send (AnalysisReply.Hovered(service.Hover a))
        | AnalysisRequest.Describe e, Some service -> send (AnalysisReply.Hovered(service.Describe e))
        | AnalysisRequest.Signature a, Some service -> send (AnalysisReply.Signatures(service.Signature a))
        | AnalysisRequest.Uses a, Some service -> send (AnalysisReply.Used(service.Uses a))
        | AnalysisRequest.Definition a, Some service -> send (AnalysisReply.Defined(service.Definition a))
        | AnalysisRequest.Actions f, Some service -> send (AnalysisReply.Actions(service.Actions f))
        | AnalysisRequest.Act a, Some service -> send (AnalysisReply.Acted(service.Act a))
        | AnalysisRequest.Plotted f, Some _ ->
            let rows, x, y = Tambour.Edits.Edits.plotted f.Path f.Figure f.Text |> Option.defaultValue ("", "", "")
            send (AnalysisReply.Plotted { Id = f.Id; Rows = rows; X = x; Y = y })

    /// The script a request is about and its text, for a request that only tells the editor about
    /// that text: answered for a text since edited, the editor sets it aside. None for the rest.
    let viewOf (request: AnalysisRequest) =
        match request with
        | AnalysisRequest.Check s -> Some(s.Path, s.Text)
        | AnalysisRequest.Complete a
        | AnalysisRequest.Hover a
        | AnalysisRequest.Signature a
        | AnalysisRequest.Uses a
        | AnalysisRequest.Definition a -> Some(a.Path, a.Text)
        | AnalysisRequest.Describe e -> Some(e.Path, e.Text)
        | _ -> None

    // Requests are read as they come and answered in turn on this thread, but a completion the
    // last check will do for is answered at once, beside a check under way.
    let waiting = Collections.Generic.List<AnalysisRequest>()
    let arrived = new Threading.SemaphoreSlim(0)
    let mutable closed = false

    let quickly (request: AnalysisRequest) =
        match request, service with
        | AnalysisRequest.Complete a, Some s ->
            match (try s.TryComplete a with _ -> None) with
            | Some c -> send (AnalysisReply.Completions c); true
            | None -> false
        | AnalysisRequest.Describe e, Some s ->
            match (try s.TryDescribe e with _ -> None) with
            | Some h -> send (AnalysisReply.Hovered h); true
            | None -> false
        | _ -> false

    let reader =
        Threading.Thread(
            (fun () ->
                try
                    try
                        let mutable reading = true

                        while reading do
                            match connection.Receive() with
                            | None -> reading <- false
                            | Some bytes ->
                                match (try Ok(Codec.decodeAnalysisRequest bytes) with ProtocolException m -> Error m) with
                                | Error message -> send (AnalysisReply.Failed(0, message))
                                | Ok request ->
                                    if not (quickly request) then
                                        lock waiting (fun () -> waiting.Add request)
                                        arrived.Release() |> ignore
                    with :? IOException -> ()
                finally
                    closed <- true
                    arrived.Release() |> ignore),
            IsBackground = true,
            Name = "analysis requests"
        )

    reader.Start()

    /// The next request to answer, those before it a later request for an edited text has made
    /// moot answered as failed; none once the app has gone.
    let rec next () =
        arrived.Wait()

        let request, moot =
            lock waiting (fun () ->
                if waiting.Count = 0 then
                    None, false
                else
                    let request = waiting.[0]
                    waiting.RemoveAt 0

                    let moot =
                        match viewOf request with
                        | Some(path, text) ->
                            waiting
                            |> Seq.exists (fun later ->
                                match viewOf later with
                                | Some(p, t) -> String.Equals(p, path, StringComparison.Ordinal) && not (String.Equals(t, text, StringComparison.Ordinal))
                                | None -> false)
                        | None -> false

                    Some request, moot)

        match request with
        | None when closed -> None
        | None -> next ()
        | Some r when moot ->
            (try send (AnalysisReply.Failed(idOf r, "the text was edited since")) with :? IOException -> ())
            next ()
        | Some r -> Some r

    let rec loop () =
        match next () with
        | None -> 0
        | Some request ->
            // A completion the check before it has made quick.
            if not (quickly request) then
                try
                    handle request
                with e ->
                    send (AnalysisReply.Failed(idOf request, e.Message))

            loop ()

    try
        loop ()
    with :? IOException ->
        0
