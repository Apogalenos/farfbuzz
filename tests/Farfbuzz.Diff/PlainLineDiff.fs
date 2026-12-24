module Farfbuzz.Diff.PlainLineDiff

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.IO
open System.Linq
open System.Text
open Expecto
open Farfbuzz.Harness
open Farfbuzz.Harness.ShapeRequest
open Farfbuzz
open Farfbuzz.Diff.HarfBuzzSharpShaper

/// <summary>The copies of each font with damaged substitutions, unless <c>PLAIN_LINE_COPIES</c> asks for more.</summary>
let private copies =
    match Environment.GetEnvironmentVariable "PLAIN_LINE_COPIES" with
    | null | "" -> 1
    | text -> int text

/// <summary>The random lines of each font and copy.</summary>
[<Literal>]
let private LinesPerFont = 40

/// <summary>The size above which an upstream font is left out, for the time it takes to read.</summary>
[<Literal>]
let private LargestFont = 3_000_000L

/// <summary>The features some of the plans ask for, on or off.</summary>
let private tags =
    [| "liga"; "calt"; "clig"; "ccmp"; "locl"; "kern"; "palt"; "smcp"; "frac"; "ss01"; "dlig"; "halt"; "vert"; "jp78"; "trad"; "test"; "hwid"; "rlig"; "case"; "zero"; "salt" |]

/// <summary>The fonts: the pinned ones of writings without marks on their letters, and the upstream ones.</summary>
let private fonts =
    lazy
        (let bench = Path.Combine(RepositoryPaths.root (), "artifacts", "bench-data", "fonts")
         let plain = [ "NotoSansKR"; "NotoSansJP"; "NotoSansSC"; "NotoSansYi"; "NotoSansOlChiki"; "MarckScript"; "NotoSansArmenian"; "NotoSansGeorgian"; "NotoSansHebrew" ]
         let isFont (path: string) = path.EndsWith ".ttf" || path.EndsWith ".otf"
         let pinned = Directory.GetFiles bench |> Array.filter (fun path -> isFont path && plain |> List.exists (fun name -> path.Contains $"{Path.DirectorySeparatorChar}{name}-"))
         let folders = [ "perf/fonts"; "test/shape/data/aots/fonts"; "test/shape/data/in-house/fonts"; "test/shape/data/text-rendering-tests/fonts"; "test/api/fonts"; "test/subset/data/fonts" ]
         let upstream = folders |> Seq.collect (fun folder -> Directory.GetFiles(Path.Combine(RepositoryPaths.upstream (), folder))) |> Seq.filter (fun path -> isFont path && FileInfo(path).Length < LargestFont)
         Array.append pinned (upstream |> Seq.sortWith (fun a b -> String.CompareOrdinal(a, b)) |> Seq.toArray))

/// <summary>The place of a table in a font file.</summary>
/// <param name="bytes">The file.</param>
/// <param name="tag">The table's tag.</param>
/// <returns>Its offset and length, or none when the file does not hold it whole.</returns>
let private tableAt (bytes: byte array) (tag: string) =
    let number at = Buffers.Binary.BinaryPrimitives.ReadInt32BigEndian(ReadOnlySpan(bytes, at, 4))
    let entries = match bytes.Length < 12 with | true -> 0 | false -> int bytes[4] * 256 + int bytes[5]
    seq { for entry in 0 .. entries - 1 -> 12 + 16 * entry }
    |> Seq.filter (fun at -> at + 16 <= bytes.Length && Encoding.ASCII.GetString(bytes, at, 4) = tag)
    |> Seq.map (fun at -> struct (number (at + 8), number (at + 12)))
    |> Seq.tryFind (fun (struct (offset, length)) -> offset > 0 && length > 0 && length <= bytes.Length && offset <= bytes.Length - length)

/// <summary>Damages the substitutions and the glyph classes of a font: a few bytes of each become others, half of them small ones, as counts, offsets and classes are.</summary>
/// <param name="rnd">The random numbers.</param>
/// <param name="bytes">The file, which is changed.</param>
let private damage (rnd: Random) (bytes: byte array) =
    for tag in [ "GSUB"; "GSUB"; "GSUB"; "GDEF" ] do
        match tableAt bytes tag with
        | Some (struct (offset, length)) when rnd.Next 2 = 0 ->
            for _ in 1 .. 1 + rnd.Next 6 do
                bytes[offset + rnd.Next length] <- (match rnd.Next 2 with | 0 -> byte (rnd.Next 256) | _ -> byte (rnd.Next 8))
        | Some _ | None -> ()

/// <summary>The features a plan asks for: mostly none.</summary>
/// <param name="rnd">The random numbers.</param>
/// <returns>The features.</returns>
let private someFeatures (rnd: Random) =
    let one () =
        let text = tags[rnd.Next tags.Length] + (match rnd.Next 3 with | 0 -> "=0" | _ -> "=1")
        match Feature.parse text with
        | Ok feature -> feature
        | Error error -> failtest $"{text}: {error}"
    match rnd.Next 3 with
    | 0 -> ImmutableArray.CreateRange(Seq.init (1 + rnd.Next 3) (fun _ -> one ()) |> Seq.toArray)
    | _ -> ImmutableArray.Empty

/// <summary>The random lines of a font: mostly a few of its characters over and over, so that rules of several glyphs find theirs, with spaces, further characters and now and
/// then a mark.</summary>
/// <param name="rnd">The random numbers.</param>
/// <param name="font">The font.</param>
/// <returns>The lines, none for a font without a character.</returns>
let private linesOf (rnd: Random) (font: Font) =
    let beyond = Seq.init 3000 (fun _ -> rnd.Next(0x3400, 0x1FFFF)) |> Seq.toArray
    let mapped = Seq.append (seq { 0x20 .. 0x33FF }) beyond |> Seq.map uint32 |> Seq.filter (fun codepoint -> Rune.IsValid codepoint && ValueOption.isSome (Font.nominalGlyph font codepoint)) |> Seq.toArray
    let letters = mapped |> Array.filter (fun codepoint -> not (UnicodeProps.isMark (Unicode.generalCategory codepoint)))
    let chosen = match letters with | [||] -> mapped | _ -> letters
    match chosen with
    | [||] -> [||]
    | _ ->
        let few = Array.init 12 (fun _ -> chosen[rnd.Next chosen.Length])
        let space = match Array.contains 0x20u mapped with | true -> [| 0x20u |] | false -> few
        let character () =
            match rnd.Next 72 with
            | draw when draw < 12 -> space[rnd.Next space.Length]
            | draw when draw < 24 -> chosen[rnd.Next chosen.Length]
            | 24 -> mapped[rnd.Next mapped.Length]
            | _ -> few[rnd.Next few.Length]
        Array.init LinesPerFont (fun _ ->
            let most = match rnd.Next 4 with | 0 -> 70 | _ -> 14
            Array.init (1 + rnd.Next most) (fun _ -> character ()))

/// <summary>The run of a line with random limits, flags and cluster level, mostly those of a new buffer.</summary>
/// <param name="rnd">The random numbers.</param>
/// <param name="text">The line.</param>
/// <returns>The run.</returns>
let runOf (rnd: Random) (text: uint32 array) =
    let run = GlyphRun.addCodepoints (ReadOnlySpan text) 0 text.Length GlyphRun.empty |> GlyphRun.guessSegmentProperties Language.cLocale
    let flags =
        match rnd.Next 5 with
        | 0 -> BufferFlags.ProduceUnsafeToConcat
        | 1 -> BufferFlags.ProduceUnsafeToConcat ||| BufferFlags.ProduceSafeToInsertTatweel
        | _ -> BufferFlags.Default
    let level =
        match rnd.Next 5 with
        | 0 -> ClusterLevel.MonotoneCharacters
        | 1 -> ClusterLevel.Characters
        | 2 -> ClusterLevel.Graphemes
        | _ -> ClusterLevel.MonotoneGraphemes
    let limited = match rnd.Next 4 with | 0 -> { run with MaxOps = rnd.Next(4 * text.Length + 40) } | _ -> run
    { limited with Flags = flags; ClusterLevel = level }

/// <summary>Whether two shaped runs are the same in every field, or both the same error.</summary>
/// <param name="one">The run.</param>
/// <param name="other">The other run.</param>
/// <returns>True when they are.</returns>
let private isSame (one: Result<GlyphRun, ShapeError>) (other: Result<GlyphRun, ShapeError>) =
    match one, other with
    | Ok one, Ok other ->
        one.Infos.SequenceEqual other.Infos && one.Positions.SequenceEqual other.Positions && one.Props.SequenceEqual other.Props
        && one.Successful = other.Successful && one.ScratchFlags = other.ScratchFlags && one.HavePositions = other.HavePositions
        && one.MaxOps = other.MaxOps && one.ContentType = other.ContentType
    | Error one, Error other -> one = other
    | _ -> false

/// <summary>What the lines of one font showed.</summary>
type Shown =
    { Direct: int  // the lines the plain route took
      Compared: int  // those held against HarfBuzz
      Failures: string list }

/// <summary>The lines of a font shaped as a document: each is the line shaped alone, or the same failure.</summary>
/// <param name="rnd">The random numbers.</param>
/// <param name="font">The font.</param>
/// <param name="asked">The features.</param>
/// <param name="lines">The lines.</param>
/// <returns>The lines that differ.</returns>
let private documentFailures (rnd: Random) (font: Font) asked (lines: uint32 array array) =
    let settings =
        { GlyphRun.empty with
            Flags = (match rnd.Next 3 with | 0 -> BufferFlags.ProduceUnsafeToConcat | _ -> BufferFlags.Default)
            MaxOps = (match rnd.Next 3 with | 0 -> rnd.Next 300 | _ -> GlyphRun.MaxOpsDefault) }
    let all = Array.concat lines
    let starts = lines |> Array.scan (fun start line -> start + line.Length) 0
    let places = ImmutableArray.CreateRange(lines |> Seq.mapi (fun line text -> struct (starts[line], text.Length)))
    let struct (document, _) = LineShape.codepointsFrom 0 1 PlanCache.empty font asked ValueNone Language.cLocale settings (ReadOnlyMemory all) places
    [ for line in 0 .. lines.Length - 1 do
          let run = GlyphRun.addCodepoints (ReadOnlySpan all) starts[line] lines[line].Length settings |> GlyphRun.guessSegmentProperties Language.cLocale
          let struct (alone, _) = Shape.shapeCached PlanCache.empty font asked ValueNone run
          let agrees =
              match alone, ShapedDocument.errorOf document line with
              | Ok shaped, ValueNone ->
                  shaped.Infos.AsSpan().SequenceEqual((ShapedDocument.infosOf document line).Span) && shaped.Positions.AsSpan().SequenceEqual((ShapedDocument.positionsOf document line).Span)
              | Error _, ValueSome _ -> true
              | Ok _, ValueSome _ | Error _, ValueNone -> false
          match agrees with
          | true -> ()
          | false -> $"line {line} of a document with {settings.MaxOps} operations and {settings.Flags}" ]

/// <summary>Whether HarfBuzz makes of a line what Farfbuzz does.</summary>
/// <param name="face">HarfBuzz's face.</param>
/// <param name="path">The path of the font.</param>
/// <param name="text">The line.</param>
/// <param name="shaped">The shaped run.</param>
/// <returns>True when it does.</returns>
let private agreesWithHarfBuzz (face: HbFace) path (text: uint32 array) (shaped: Result<GlyphRun, ShapeError>) =
    match shapeOnce face (defaults path text), shaped with
    | Ok (ValueSome (struct (infos, positions, font))), Ok run ->
        font.Dispose()
        let flags = uint32 GlyphFlags.Defined
        infos.Length = run.Infos.Length
        && Seq.forall2 (fun (theirs: GlyphInfo) (ours: GlyphInfo) -> theirs.Codepoint = ours.Codepoint && theirs.Cluster = ours.Cluster && theirs.Mask &&& flags = (ours.Mask &&& flags)) infos run.Infos
        && Seq.forall2 (fun (theirs: GlyphPosition) (ours: GlyphPosition) ->
            struct (theirs.XAdvance, theirs.YAdvance, theirs.XOffset, theirs.YOffset) = struct (ours.XAdvance, ours.YAdvance, ours.XOffset, ours.YOffset)) positions run.Positions
    | _ -> false

/// <summary>Checks lines on a font: every line, shaped by the route the library picks for it, is in every field what the general engine makes of it; a line of a new buffer on a
/// whole font is what HarfBuzz makes of it; and the lines shaped as a document are the lines shaped alone.</summary>
/// <param name="path">The path of the font.</param>
/// <param name="copy">The copy's number, zero for the font as it is.</param>
/// <param name="font">The font, whole or damaged.</param>
/// <param name="asked">The features.</param>
/// <param name="rnd">The random numbers.</param>
/// <param name="lines">The lines.</param>
/// <param name="enter">Makes the run of a line.</param>
/// <returns>What it showed.</returns>
let checkLines (path: string) copy (font: Font) (asked: ImmutableArray<Feature>) (rnd: Random) (lines: uint32 array array) (enter: Random -> uint32 array -> GlyphRun) =
    use blob = HbBlob.FromFile path
    use face = new HbFace(blob, 0)
    let failures = List<string>()
    let mutable direct = 0
    let mutable held = 0
    for text in lines do
        let run = enter rnd text
        let shown = text |> Array.map (fun codepoint -> $"{codepoint:X4}") |> String.concat " "
        match ShapePlan.create font (GlyphRun.segmentProperties run) asked ValueNone with
        | Error _ -> ()
        | Ok plan ->
            let shaped = Execute.run plan font asked run
            match SimpleRun.tryShapePath plan font run with
            | ValueSome _ -> direct <- direct + 1
            | ValueNone -> ()
            match isSame shaped (Execute.runGeneral plan font asked run) with
            | true -> ()
            | false -> failures.Add $"{run.MaxOps} operations, {run.Flags}, {run.ClusterLevel}, {asked.Length} features: the general engine differs on {shown}"
            let isNew = run.MaxOps = GlyphRun.MaxOpsDefault && run.Flags = BufferFlags.Default && run.ClusterLevel = ClusterLevel.MonotoneGraphemes && Seq.forall2 (fun (info: GlyphInfo) index -> info.Cluster = uint32 index) run.Infos (Seq.init run.Infos.Length id)
            match copy = 0 && asked.IsEmpty && isNew with
            | false -> ()
            | true ->
                held <- held + 1
                match agreesWithHarfBuzz face path text shaped with
                | true -> ()
                | false -> failures.Add $"HarfBuzz differs on {shown}"
    failures.AddRange(documentFailures rnd font asked lines)
    { Direct = direct; Compared = held; Failures = failures |> Seq.map (fun failure -> $"{Path.GetFileName path}, copy {copy}: {failure}") |> Seq.toList }

/// <summary>Checks random lines on one font, whole or as a damaged copy, see <see cref="checkLines"/>.</summary>
/// <param name="path">The path of the font.</param>
/// <param name="copy">The copy's number, zero for the font as it is.</param>
/// <returns>What it showed.</returns>
let private checkFont (path: string) copy =
    let bytes = File.ReadAllBytes path
    let rnd = Random(bytes.Length * 31 + copy)
    match copy with
    | 0 -> ()
    | _ -> damage rnd bytes
    let font = Font.create (Face.create (ReadOnlyMemory bytes) 0u)
    let asked = someFeatures rnd
    let lines = linesOf rnd font
    checkLines path copy font asked rnd lines runOf

/// <summary>The differential of the lines without marks, which the library shapes without the general engine: with kept entries for each character and one loop for the
/// substitutions it can apply directly.</summary>
/// <returns>The tests.</returns>
let tests () =
    testList "plain lines" [
        testCase "random lines of every font are those of the general engine, of HarfBuzz and of a document" (fun () ->
            let cases = [| for path in fonts.Value do for copy in 0 .. copies -> struct (path, copy) |]
            let shown = cases |> Array.Parallel.map (fun (struct (path, copy)) -> checkFont path copy)
            let direct, held = Array.sumBy _.Direct shown, Array.sumBy _.Compared shown
            Console.WriteLine $"Plain lines: {cases.Length * LinesPerFont} lines of {fonts.Value.Length} fonts and {copies} damaged for each, {direct} without the general engine, {held} held against HarfBuzz."
            let failures = shown |> Seq.collect _.Failures |> Seq.toArray
            let listed = failures |> Array.truncate 8 |> String.concat "\n"
            Expect.isTrue (Array.isEmpty failures) $"{failures.Length} lines differ, the first of them:\n{listed}"
            Expect.isGreaterThan direct (cases.Length * 5) "the plain route takes lines"
            Expect.isGreaterThan held (fonts.Value.Length * 2) "lines are held against HarfBuzz")
    ]
