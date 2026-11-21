module Farfbuzz.Diff.ComplexShapers.UnitReuseDiff

open System
open System.Collections.Immutable
open System.IO
open System.Linq
open Expecto
open FsCheck
open FsCheck.FSharp
open Farfbuzz.Harness
open Farfbuzz.Harness.ShapeRequest
open Farfbuzz
open Farfbuzz.Diff.HarfBuzzSharpShaper
open Farfbuzz.Diff.ComplexShapers.UnitProofDiff

/// <summary>The random lines of each kind, font and seed, unless <c>UNIT_REUSE_CASES</c> asks for more.</summary>
let private caseCount =
    match Environment.GetEnvironmentVariable "UNIT_REUSE_CASES" with
    | null | "" -> 250
    | text -> int text

/// <summary>The seeds of the random lines, fixed so a failure replays.</summary>
let private seeds = [ 0x554E4954UL; 0x52455553UL; 0x4A4F494EUL ]

/// <summary>A table that is asked from the first line on and never rests.</summary>
let private eager = { Fill = UnitTableSize.Fill; WarmUp = 0; MostMissing = 100 }

/// <summary>The same, full after so few units that most lines find some of theirs and not the others.</summary>
let private crowded = { eager with Fill = 24 }

/// <summary>One line of the differential, with the buffer's flags and cluster level, the size of the font and the text around the line.</summary>
type private ReuseLine =
    { Text: uint32 array
      Flags: BufferFlags
      Level: int
      Size: struct (double * double) voption
      Before: uint32 array
      After: uint32 array }

/// <summary>The words of the Persian word list, the pieces the glued lines are made of.</summary>
let private words = lazy (corpusLines "fa-words.txt" 10_000)

/// <summary>What a glued line puts between its words, and in place of some of them: digits of three kinds, Latin, Hebrew, brackets and punctuation.</summary>
let private strangers =
    [ "123"; "۱۲۳"; "٤٥٦"; "abc"; "("; ")"; "«"; "»"; "،"; "؟"; "-"; "לשון"; "á"; "\u0600١٢" ] |> List.map (fun text -> text.EnumerateRunes() |> Seq.map (fun rune -> uint32 rune.Value) |> Seq.toArray)

/// <summary>Vowel marks, and what joins or is ignored: joiners, tatweel, the soft hyphen, the word joiner, the letter mark.</summary>
let private marks, private joiners = [ 0x064B .. 0x065F ] @ [ 0x0670; 0x06D6; 0x06E1 ], [ 0x200C; 0x200D; 0x034F; 0x200B; 0x2060; 0x00AD; 0x0640; 0x061C ]

/// <summary>Generates a word of the Persian list, plain, with vowel marks after some letters, or with joiners between some.</summary>
let private genWord =
    let within share (extra: int list) (word: uint32 array) =
        gen {
            let! chosen = Gen.arrayOfLength word.Length (Gen.frequency [ share, Gen.map (fun c -> [| uint32 c |]) (Gen.elements extra); 100 - share, Gen.constant [||] ])
            return Array.collect id (Array.map2 (fun letter added -> Array.append [| letter |] added) word chosen)
        }
    gen {
        let! word = Gen.elements words.Value
        return! Gen.frequency [ 5, Gen.constant word; 3, within 60 marks word; 2, within 20 joiners word; 1, Gen.elements strangers ]
    }

/// <summary>Generates a line of words, mostly with one space between two.</summary>
let private genGlued =
    let space = Gen.frequency [ 14, Gen.constant [| 0x20u |]; 1, Gen.elements [ [||]; [| 0x20u; 0x20u |]; [| 0xA0u |] ] ]
    gen {
        let! count = Gen.choose (1, 9)
        let! drawn = Gen.arrayOfLength count genWord
        let! spaces = Gen.arrayOfLength count space
        return Array.collect id (Array.map2 Array.append drawn spaces)
    }

/// <summary>Generates the text on one side of a line: mostly none or a line end, now and then marks, joiners or letters that join.</summary>
let private genContext =
    let around = Gen.elements [ [| 0x0Au |]; [| 0x20u; 0x0628u |]; [| 0x0628u |]; [| 0x0627u |]; [| 0x064Eu; 0x20u |]; [| 0x064Eu; 0x0628u |]; [| 0x200Cu |]; [| 0x200Du |]; [| 0x064Eu |]; [| 0x0640u |] ]
    Gen.frequency [ 5, Gen.constant [||]; 3, Gen.constant [| 0x0Au |]; 2, around ]

/// <summary>Gives a line flags, a cluster level, a size and a context, mostly those of a new buffer.</summary>
/// <param name="text">The line.</param>
/// <returns>The generator.</returns>
let private genSettings text =
    gen {
        let! flags =
            Gen.frequency
                [ 8, Gen.constant BufferFlags.Default
                  4, Gen.constant (BufferFlags.Bot ||| BufferFlags.Eot)
                  1, Gen.elements [ BufferFlags.Bot; BufferFlags.Eot; BufferFlags.DoNotInsertDottedCircle; BufferFlags.ProduceUnsafeToConcat; BufferFlags.PreserveDefaultIgnorables; BufferFlags.RemoveDefaultIgnorables; BufferFlags.ProduceSafeToInsertTatweel ] ]
        let! level = Gen.frequency [ 8, Gen.constant 0; 3, Gen.constant 1; 1, Gen.elements [ 2; 3 ] ]
        let! size = Gen.frequency [ 3, Gen.constant ValueNone; 1, Gen.constant (ValueSome (struct (640.0, 1111.0))) ]
        let! before = genContext
        let! after = genContext
        return { Text = text; Flags = flags; Level = level; Size = size; Before = before; After = after }
    }

/// <summary>The lines of a seed: glued words, and characters drawn at random as the proof's differential draws them.</summary>
/// <param name="seed">The seed.</param>
/// <returns>The lines.</returns>
let private linesOf (seed: uint64) =
    let glued = Gen.sampleWithSeed (Rnd seed) 30 caseCount genGlued |> Array.ofSeq
    let texts = Array.append glued (Array.ofSeq (randomLines seed caseCount)) |> Array.filter (fun text -> text.Length > 0)
    Gen.sampleWithSeed (Rnd (seed + 1UL)) 30 texts.Length (genSettings [||]) |> Array.ofSeq |> Array.map2 (fun text settings -> { settings with Text = text }) texts

/// <summary>The glyphs of a line as both sides are compared: glyph, flags, cluster and position.</summary>
/// <param name="infos">The glyphs.</param>
/// <param name="positions">Their positions.</param>
/// <returns>The compared values.</returns>
let private compared (infos: GlyphInfo array) (positions: GlyphPosition array) =
    Array.map2 (fun (info: GlyphInfo) (p: GlyphPosition) -> struct (info.Codepoint, info.Mask &&& uint32 GlyphFlags.Defined, info.Cluster, struct (p.XAdvance, p.YAdvance, p.XOffset, p.YOffset))) infos positions

/// <summary>What HarfBuzz makes of a request.</summary>
/// <param name="face">HarfBuzz's face.</param>
/// <param name="request">The request.</param>
/// <returns>The compared values.</returns>
let private byHarfBuzz (face: HbFace) request =
    match shapeOnce face request with
    | Ok (ValueSome (struct (infos, positions, font))) ->
        font.Dispose()
        compared infos positions
    | Ok ValueNone | Error _ -> failwith "HarfBuzz did not shape the line"

/// <summary>The font of Farfbuzz for a request: the size and the variations of the request.</summary>
/// <param name="font">The font at its own size.</param>
/// <param name="size">The size, or none for the font's own.</param>
/// <returns>The font.</returns>
let private sized (font: Font) (size: struct (double * double) voption) =
    match size with
    | ValueNone -> font
    | ValueSome (struct (x, y)) -> Font.withScale (int x) (int y) font

/// <summary>The cluster level of a request's number.</summary>
/// <param name="level">The number.</param>
/// <returns>The level.</returns>
let private levelOf level =
    match level with
    | 1 -> ClusterLevel.MonotoneCharacters
    | 2 -> ClusterLevel.Characters
    | 3 -> ClusterLevel.Graphemes
    | _ -> ClusterLevel.MonotoneGraphemes

/// <summary>The run of a line: Arabic, right to left, the text around it added as hb-shape adds it, so that the line's clusters start at zero.</summary>
/// <param name="line">The line.</param>
/// <returns>The run.</returns>
let private runOf (line: ReuseLine) =
    GlyphRun.empty
    |> GlyphRun.addCodepoints (ReadOnlySpan line.Before) line.Before.Length 0
    |> GlyphRun.addCodepoints (ReadOnlySpan line.Text) 0 line.Text.Length
    |> GlyphRun.addCodepoints (ReadOnlySpan line.After) 0 0
    |> GlyphRun.withDirection Rtl
    |> GlyphRun.withScript Scripts.Arabic
    |> GlyphRun.withLanguage (Language.ofString "c")
    |> GlyphRun.withFlags line.Flags
    |> GlyphRun.withClusterLevel (levelOf line.Level)

/// <summary>A new buffer without text.</summary>
let private blank = { Text = [||]; Flags = BufferFlags.Default; Level = 0; Size = ValueNone; Before = [||]; After = [||] }

/// <summary>What one font's check found: the lines the reuse shaped, and those it left to the ordinary route.</summary>
[<Struct>]
type private Counted = { Reused: int; Declined: int }

/// <summary>Checks lines on one plan of a font: what the reuse makes of a line is what HarfBuzz makes of it, and every field is that of the reference
/// pipeline.</summary>
/// <param name="name">The font's name for the message.</param>
/// <param name="font">The font at its own size.</param>
/// <param name="plan">The plan, with the reuse to check.</param>
/// <param name="lines">The lines with HarfBuzz's answers.</param>
/// <returns>The counts.</returns>
let private checkLines name (font: Font) (plan: ShapePlan) (lines: struct (ReuseLine * struct (uint32 * uint32 * uint32 * struct (int * int * int * int)) array) array) =
    let plain = Execute.withoutUnitReuse plan
    let check (struct (line: ReuseLine, expected)) =
        let run = runOf line
        let used = sized font line.Size
        match UnitReuse.tryShape plan (ValueOption.get plan.Ot) used run with
        | ValueNone -> false
        | ValueSome set ->
            let reused = GlyphRun.runOf set
            let made = compared (Array.ofSeq reused.Infos) (Array.ofSeq reused.Positions)
            match made = expected with
            | true -> ()
            | false -> failtest $"{name}, {line.Flags}, level {line.Level}, size %A{line.Size}: the reuse differs from HarfBuzz on [{spelled line.Before}] {spelled line.Text} [{spelled line.After}]\n  HarfBuzz: %A{expected}\n  reuse:    %A{made}"
            match Execute.runGeneral plain used ImmutableArray.Empty run with
            | Error error -> failtest $"{name}: {error}"
            | Ok reference ->
                Expect.isTrue (reused.Infos.SequenceEqual reference.Infos && reused.Positions.SequenceEqual reference.Positions) $"{name}: every field of the glyphs of {spelled line.Text}"
                Expect.equal struct (reused.HavePositions, reused.Successful, reused.ContentType, reused.MaxOps, reused.MaxLen, reused.Serial, reused.Flags, reused.ClusterLevel) struct (reference.HavePositions, reference.Successful, reference.ContentType, reference.MaxOps, reference.MaxLen, reference.Serial, reference.Flags, reference.ClusterLevel) $"{name}: the run's own fields of {spelled line.Text}"
            true
    let reused = lines |> Array.filter check |> Array.length
    { Reused = reused; Declined = lines.Length - reused }

/// <summary>A plan of a font for the lines of the differential, with tables of given settings.</summary>
/// <param name="font">The font.</param>
/// <param name="settings">The settings.</param>
/// <returns>The plan, or none when the font is refused.</returns>
let private planOf (font: Font) settings =
    let props = GlyphRun.segmentProperties (runOf blank)
    match ShapePlan.create font props ImmutableArray.Empty ValueNone with
    | Error error -> failtest $"no plan: {error}"
    | Ok plan ->
        match UnitProver.create (ValueOption.get plan.Ot) font with
        | ValueNone -> ValueNone
        | ValueSome _ -> ValueSome { plan with Units = UnitReuse.programWith settings (ValueOption.get plan.Ot) font }

/// <summary>Checks a font at one place of its design space, on a first pass, a second one with everything learned, and two with a table that is full almost at
/// once.</summary>
/// <param name="font">The font.</param>
/// <param name="variations">The place, or none for the font's own.</param>
/// <param name="lines">The lines.</param>
/// <returns>The counts over all passes, or none when the font is refused.</returns>
let private checkFont (font: ArabicFont) (variations: string voption) (lines: ReuseLine array) =
    let place = match variations with | ValueSome text -> ImmutableArray.CreateRange (text.Split ',' |> Seq.choose (fun item -> match Variation.parse item with | Ok variation -> Some variation | Error _ -> None)) | ValueNone -> ImmutableArray.Empty
    let created = Font.create (Face.create (ReadOnlyMemory (File.ReadAllBytes font.Path)) 0u) |> Font.setVariations place
    match planOf created eager, planOf created crowded with
    | ValueSome plan, ValueSome small ->
        use blob = HbBlob.FromFile font.Path
        use face = new HbFace(blob, 0)
        let expected = lines |> Array.map (fun line -> struct (line, byHarfBuzz face { requestOf font with Text = line.Text; Before = line.Before; After = line.After; Flags = LanguagePrimitives.EnumOfValue (uint32 line.Flags); ClusterLevel = line.Level; FontSize = line.Size; Variations = variations }))
        let name = match variations with | ValueSome text -> $"{font.Name} at {text}" | ValueNone -> font.Name
        let passes = [ checkLines name created plan expected; checkLines $"{name}, second pass" created plan expected; checkLines $"{name}, full table" created small expected; checkLines $"{name}, full table, second pass" created small expected ]
        ValueSome { Reused = List.sumBy _.Reused passes; Declined = List.sumBy _.Declined passes }
    | _ -> ValueNone

/// <summary>Checks texts alone in their buffers on a font at its own size.</summary>
/// <param name="font">The font, which the proof serves.</param>
/// <param name="texts">The texts.</param>
/// <returns>The lines the reuse shaped, over all passes.</returns>
let checkTexts (font: ArabicFont) (texts: uint32 array array) =
    match checkFont font ValueNone (texts |> Array.map (fun text -> { blank with Text = text })) with
    | ValueSome count -> count.Reused
    | ValueNone -> failtest $"{font.Name} is refused"

/// <summary>Checks fonts side by side and prints what was covered.</summary>
/// <param name="what">What the fonts are, for the printed line.</param>
/// <param name="cases">The fonts and their places.</param>
/// <returns>The lines the reuse shaped, over all passes.</returns>
let private checkAll what (cases: struct (ArabicFont * string voption) list) =
    let lines = seeds |> List.toArray |> Array.collect linesOf
    let counted = cases |> List.toArray |> Array.Parallel.map (fun (struct (font, place)) -> struct (font.Name, checkFont font place lines))
    let served = counted |> Array.choose (fun (struct (_, count)) -> match count with | ValueSome count -> Some count | ValueNone -> None)
    let reused = Array.sumBy _.Reused served
    Console.WriteLine $"Arabic unit reuse, {what}: {reused} lines of {served.Length} of {counted.Length} fonts agree with HarfBuzz, {Array.sumBy _.Declined served} left to the ordinary route."
    match Environment.GetEnvironmentVariable "UNIT_PROOF_VERBOSE" with
    | null | "" -> ()
    | _ -> counted |> Array.iter (fun (struct (name, count)) -> Console.WriteLine $"  {name}: %A{count}")
    reused

/// <summary>The three fonts of the shaping benchmark.</summary>
let private benchmarked = [ "Amiri-Regular.ttf"; "NotoNastaliqUrdu-Regular.ttf"; "NotoNaskhArabic-Regular.ttf" ]

/// <summary>The variable fonts and the places of their design space they are checked at.</summary>
let private places = [ "wght=250"; "wght=633.5"; "wght=900,wdth=80" ]

/// <summary>Shapes a whole text three times through the document route on all cores, sharing one plan cache, and expects every line of each pass to be what
/// HarfBuzz makes of it, and the last pass to have found units.</summary>
/// <param name="font">The font.</param>
/// <param name="name">The text's file.</param>
let private checkDocument (font: ArabicFont) name =
    let created = Font.create (Face.create (ReadOnlyMemory (File.ReadAllBytes font.Path)) 0u)
    let lines = corpusLines name Int32.MaxValue
    let text = lines |> Array.collect (fun line -> Array.append line [| 0x0Au |])
    let starts = lines |> Array.scan (fun at line -> at + line.Length + 1) 0
    let windows = ImmutableArray.CreateRange (Array.map2 (fun start (line: uint32 array) -> struct (start, line.Length)) starts[.. lines.Length - 1] lines)
    let settings = runOf blank
    use blob = HbBlob.FromFile font.Path
    use face = new HbFace(blob, 0)
    let expected = lines |> Array.map (fun line -> byHarfBuzz face { requestOf font with Text = line })
    let pass (cache: PlanCache) number =
        let struct (document, kept) = LineShape.codepoints Shape.AllCores cache created ImmutableArray.Empty ValueNone Language.cLocale settings (ReadOnlyMemory text) windows
        expected
        |> Array.iteri (fun index glyphs ->
            let shifted = ShapedDocument.infosOf document index |> _.ToArray() |> Array.map (fun info -> { info with Cluster = info.Cluster - uint32 starts[index] })
            match compared shifted (ShapedDocument.positionsOf document index |> _.ToArray()) = glyphs with
            | true -> ()
            | false -> failtest $"{font.Name}, {name}, pass {number}, line {index}: {spelled lines[index]}")
        kept
    let cache = [ 1 .. 3 ] |> List.fold pass PlanCache.empty
    let struct (plan, _) = Shape.planFromCache cache created ImmutableArray.Empty ValueNone settings
    match plan with
    | Error error -> failtest $"no plan: {error}"
    | Ok plan ->
        let program = ValueOption.get plan.Units
        Expect.isGreaterThan (UnitReuse.tableOf program created ClusterLevel.MonotoneGraphemes).Count 500 "the plan learned units"

/// <summary>The differential: a line put together from the units of a plan is what HarfBuzz makes of the line, whatever the table holds.</summary>
/// <returns>The tests.</returns>
let tests () =
    let all = fonts ()
    let isVariable (font: ArabicFont) = (Face.referenceTable (Face.create (ReadOnlyMemory (File.ReadAllBytes font.Path)) 0u) (Tag.ofString "fvar")).Length > 0
    testList "Arabic unit reuse" [
        testCase "lines put together from units are HarfBuzz's for every Arabic font, on a first and a second pass and with a full table" (fun () ->
            Expect.isGreaterThan (checkAll "fonts as they are" (all |> List.map (fun font -> struct (font, ValueNone)))) 50_000 "the reuse shapes lines")
        testCase "lines put together from units are HarfBuzz's at other places of the variable fonts" (fun () ->
            let cases = List.allPairs (List.filter isVariable all) places |> List.map (fun (font, place) -> struct (font, ValueSome place))
            Expect.isGreaterThan (checkAll "variable fonts" cases) 1_000 "the reuse shapes lines of variable fonts")
        for font in all |> List.filter (fun font -> List.contains (Path.GetFileName font.Path) benchmarked && not (font.Name.Contains "subset")) do
            for name in [ "fa-thelittleprince.txt"; "fa-words.txt" ] do
                testCase $"three passes over a document on all cores are HarfBuzz's, {font.Name}, {name}" (fun () -> checkDocument font name)
    ]
