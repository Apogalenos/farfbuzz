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
open Farfbuzz.Diff.ComplexShapers.EasternWritings

/// <summary>The random lines of each kind, font and seed, unless <c>UNIT_REUSE_CASES</c> asks for more.</summary>
let private caseCount =
    match Environment.GetEnvironmentVariable "UNIT_REUSE_CASES" with
    | null | "" -> 250
    | text -> int text

/// <summary>The seeds of the random lines, fixed so a failure replays.</summary>
let private seeds = [ 0x554E4954UL; 0x52455553UL; 0x4A4F494EUL ]

/// <summary>A table that is asked from the first line on and never rests.</summary>
let private eager = { Fill = UnitTableSize.Fill; WarmUp = 0; MostMissing = 100 }

/// <summary>The same, full after so few units that lines find some of theirs and not the others.</summary>
/// <param name="fill">The units the table holds.</param>
/// <returns>The settings.</returns>
let private crowded fill = { eager with Fill = fill }

/// <summary>One line of the differential, with the buffer's flags and cluster level, the size of the font and the text around the line.</summary>
type private ReuseLine =
    { Text: uint32 array
      Flags: BufferFlags
      Level: int
      Size: struct (double * double) voption
      Before: uint32 array
      After: uint32 array }

/// <summary>The code points of a string.</summary>
/// <param name="text">The string.</param>
/// <returns>The code points.</returns>
let private codepoints (text: string) = text.EnumerateRunes() |> Seq.map (fun rune -> uint32 rune.Value) |> Seq.toArray

/// <summary>What the glued lines of a writing are made of.</summary>
type private Pieces =
    { Words: Lazy<uint32 array array>
      Strangers: uint32 array list  // what stands in place of some words
      Marks: int list
      Joiners: int list
      Around: uint32 array list  // the text on one side of a line that may change it or must not
      Crowd: int }  // the units after which the small table is full

/// <summary>The words of the Persian word list, and among them digits of three kinds, Latin, Hebrew, brackets and punctuation, vowel marks, and what joins or
/// is ignored: joiners, tatweel, the soft hyphen, the word joiner, the letter mark.</summary>
let private arabicPieces =
    { Words = lazy (corpusLines "fa-words.txt" 10_000)
      Strangers = [ "123"; "۱۲۳"; "٤٥٦"; "abc"; "("; ")"; "«"; "»"; "،"; "؟"; "-"; "לשון"; "á"; "\u0600١٢" ] |> List.map codepoints
      Marks = [ 0x064B .. 0x065F ] @ [ 0x0670; 0x06D6; 0x06E1 ]
      Joiners = [ 0x200C; 0x200D; 0x034F; 0x200B; 0x2060; 0x00AD; 0x0640; 0x061C ]
      Around = [ [| 0x0Au |]; [| 0x20u; 0x0628u |]; [| 0x0628u |]; [| 0x0627u |]; [| 0x064Eu; 0x20u |]; [| 0x064Eu; 0x0628u |]; [| 0x200Cu |]; [| 0x200Du |]; [| 0x064Eu |]; [| 0x0640u |] ]
      Crowd = 24 }

/// <summary>Common Thai words, many with a sara am, a tall consonant under a mark, a descending one over a vowel, or a vowel written before its consonant; among
/// them digits, Latin, signs, brackets, a lone sara am and Lao; vowel and tone marks with the sara am; and what is ignored.</summary>
let private thaiPieces =
    let words =
        "น้ำ ทำ คำ สำหรับ จำนวน ผู้ ที่ มนุษย์ ทั้งหลาย เกิด มา อิสระ และ เสมอภาค กัน ศักดิ์ศรี สิทธิ ต่าง มี เหตุผล มโนธรรม ควร ปฏิบัติ ต่อ ด้วย เจตนารมณ์ แห่ง ป่า ฝ้า ฟ้า ปี่ ฝั่ง ฐาน ญาติ กู้ ปู่ เก่ง ไม่ ใหญ่ "
        + "โรงเรียน กฎหมาย ฎีกา ญี่ปุ่น พิเศษ ค่ำ ก้ำกึ่ง ย่ำ ล้ำ ต่ำ ประเทศไทย ภาษา ตัวอย่าง ร้อยละ เปี๊ยก จ๋า เป็น เห็น ก็ สีน้ำเงิน อำนาจ ตำรวจ รัฐธรรมนูญ สัปดาห์ วิทยาศาสตร์ ฤๅษี กตัญญู ปฏิญญา ฝีมือ พี่น้อง"
    { Words = lazy (words.Split ' ' |> Array.map codepoints)
      Strangers = [ "123"; "๑๒๓"; "abc"; "("; ")"; "“"; "”"; "ฯลฯ"; "ๆ"; "฿"; "-"; "á"; "\u0E33"; "ຄຳ"; "\u0E01\u0E3B\u0E33" ] |> List.map codepoints
      Marks = 0x0E31 :: 0x0E33 :: [ 0x0E34 .. 0x0E3A ] @ [ 0x0E47 .. 0x0E4E ]
      Joiners = [ 0x200B; 0x200B; 0x200C; 0x200D; 0x034F; 0x2060; 0x00AD ]
      Around = [ [| 0x0Au |]; [| 0x20u; 0x0E01u |]; [| 0x0E01u |]; [| 0x0E40u |]; [| 0x0E33u |]; [| 0x0E48u |]; [| 0x0E48u; 0x0E1Bu |]; [| 0x200Du |] ]
      Crowd = 200 }

/// <summary>The made-up words of each syllabic writing.</summary>
[<Literal>]
let private MadeWords = 400

/// <summary>Generates a word of one to four syllables: a letter, now and then a stacking mark and a letter under it, and up to three marks.</summary>
/// <param name="eastern">The writing.</param>
/// <returns>The generator.</returns>
let private genSyllables (eastern: EasternWriting) =
    let stackers = eastern.Marks |> Array.filter (fun mark -> Unicode.combiningClass mark = 9uy)
    let some = function | [||] -> Gen.constant [||] | codepoints -> Gen.map Array.singleton (Gen.elements codepoints)
    let syllable =
        gen {
            let! head = some eastern.Letters
            let! stacked = Gen.frequency [ 3, Gen.constant [||]; 1, Gen.map2 Array.append (some stackers) (some eastern.Letters) ]
            let! count = Gen.frequency [ 4, Gen.constant 0; 4, Gen.constant 1; 2, Gen.choose (2, 3) ]
            let! marks = Gen.arrayOfLength count (some eastern.Marks)
            return Array.concat [ head; stacked; Array.concat marks ]
        }
    gen {
        let! count = Gen.choose (1, 4)
        let! syllables = Gen.arrayOfLength count syllable
        return Array.concat syllables
    }

/// <summary>Words of a syllabic writing, those of its text and made-up ones; among them digits, Latin, signs, a danda, a dotted circle, a fraction, an emoji and other
/// writings; its marks after letters; and what is ignored or joins.</summary>
/// <param name="eastern">The writing.</param>
/// <returns>The pieces.</returns>
let private easternPieces (eastern: EasternWriting) =
    let first (codepoints: uint32 array) = codepoints |> Array.truncate 1
    { Words = lazy (Array.append eastern.Words (Gen.sampleWithSeed (Rnd (uint64 eastern.Writing.Script)) 30 MadeWords (genSyllables eastern) |> Seq.filter (fun word -> word.Length > 0) |> Seq.toArray))
      Strangers = [ "123"; "०१२"; "abc"; "("; ")"; "“"; "”"; "।"; "॥"; "-"; "á"; "\u25CC"; "1\u20442"; "\U0001F600"; "ก็"; "کا"; "中" ] |> List.map codepoints
      Marks = (match eastern.Marks with | [||] -> eastern.Letters | marks -> marks) |> Array.map int |> Array.toList
      Joiners = [ 0x200C; 0x200C; 0x200D; 0x200D; 0x200B; 0x034F; 0x2060; 0x00AD; 0x25CC ]
      Around = [ [| 0x0Au |]; [| 0x20u |]; first eastern.Letters; first eastern.Marks; [| 0x200Du |]; Array.append (first eastern.Letters) (first eastern.Marks) ]
      Crowd = 200 }

/// <summary>The pieces of each syllabic writing by its script.</summary>
let private easternPiecesOf = eastern |> List.map (fun eastern -> eastern.Writing.Script, easternPieces eastern) |> dict

/// <summary>What the glued lines of a writing are made of.</summary>
/// <param name="writing">The writing.</param>
/// <returns>The pieces.</returns>
let private piecesOf (writing: Writing) =
    match writing.Script with
    | Scripts.Thai -> thaiPieces
    | Scripts.Arabic -> arabicPieces
    | script -> easternPiecesOf[script]

/// <summary>Generates a word, plain, with marks after some letters, or with joiners between some.</summary>
let private genWord (pieces: Pieces) =
    let within share (extra: int list) (word: uint32 array) =
        gen {
            let! chosen = Gen.arrayOfLength word.Length (Gen.frequency [ share, Gen.map (fun c -> [| uint32 c |]) (Gen.elements extra); 100 - share, Gen.constant [||] ])
            return Array.collect id (Array.map2 (fun letter added -> Array.append [| letter |] added) word chosen)
        }
    gen {
        let! word = Gen.elements pieces.Words.Value
        return! Gen.frequency [ 5, Gen.constant word; 3, within 60 pieces.Marks word; 2, within 20 pieces.Joiners word; 1, Gen.elements pieces.Strangers ]
    }

/// <summary>Generates a line of words, mostly with one space between two. A few lines are long: whether HarfBuzz flags a glyph can depend on how many glyphs a
/// lookup has added or taken away before it in the line.</summary>
let private genGlued (pieces: Pieces) =
    let space = Gen.frequency [ 14, Gen.constant [| 0x20u |]; 1, Gen.elements [ [||]; [| 0x20u; 0x20u |]; [| 0xA0u |] ] ]
    gen {
        let! count = Gen.frequency [ 15, Gen.choose (1, 9); 1, Gen.choose (40, 160) ]
        let! drawn = Gen.arrayOfLength count (genWord pieces)
        let! spaces = Gen.arrayOfLength count space
        return Array.collect id (Array.map2 Array.append drawn spaces)
    }

/// <summary>Generates the text on one side of a line: mostly none or a line end, now and then marks, joiners or letters.</summary>
let private genContext (pieces: Pieces) =
    Gen.frequency [ 5, Gen.constant [||]; 3, Gen.constant [| 0x0Au |]; 2, Gen.elements pieces.Around ]

/// <summary>Gives a line flags, a cluster level, a size and a context, mostly those of a new buffer.</summary>
/// <param name="pieces">What the lines are made of.</param>
/// <param name="text">The line.</param>
/// <returns>The generator.</returns>
let private genSettings (pieces: Pieces) text =
    gen {
        let! flags =
            Gen.frequency
                [ 8, Gen.constant BufferFlags.Default
                  4, Gen.constant (BufferFlags.Bot ||| BufferFlags.Eot)
                  1, Gen.elements [ BufferFlags.Bot; BufferFlags.Eot; BufferFlags.DoNotInsertDottedCircle; BufferFlags.ProduceUnsafeToConcat; BufferFlags.PreserveDefaultIgnorables; BufferFlags.RemoveDefaultIgnorables; BufferFlags.ProduceSafeToInsertTatweel ] ]
        let! level = Gen.frequency [ 8, Gen.constant 0; 3, Gen.constant 1; 1, Gen.elements [ 2; 3 ] ]
        let! size = Gen.frequency [ 3, Gen.constant ValueNone; 1, Gen.constant (ValueSome (struct (640.0, 1111.0))) ]
        let! before = genContext pieces
        let! after = genContext pieces
        return { Text = text; Flags = flags; Level = level; Size = size; Before = before; After = after }
    }

/// <summary>The lines of a seed: glued words, and characters drawn at random as the proof's differential draws them.</summary>
/// <param name="writing">The writing.</param>
/// <param name="seed">The seed.</param>
/// <returns>The lines.</returns>
let private linesOf (writing: Writing) (seed: uint64) =
    let pieces = piecesOf writing
    let glued = Gen.sampleWithSeed (Rnd seed) 30 caseCount (genGlued pieces) |> Array.ofSeq
    let texts = Array.append glued (Array.ofSeq (randomLines writing seed caseCount)) |> Array.filter (fun text -> text.Length > 0)
    Gen.sampleWithSeed (Rnd (seed + 1UL)) 30 texts.Length (genSettings pieces [||]) |> Array.ofSeq |> Array.map2 (fun text settings -> { settings with Text = text }) texts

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

/// <summary>The run of a line of a writing, the text around it added as hb-shape adds it, so that the line's clusters start at zero.</summary>
/// <param name="writing">The writing.</param>
/// <param name="line">The line.</param>
/// <returns>The run.</returns>
let private runOf (writing: Writing) (line: ReuseLine) =
    GlyphRun.empty
    |> GlyphRun.addCodepoints (ReadOnlySpan line.Before) line.Before.Length 0
    |> GlyphRun.addCodepoints (ReadOnlySpan line.Text) 0 line.Text.Length
    |> GlyphRun.addCodepoints (ReadOnlySpan line.After) 0 0
    |> GlyphRun.withDirection writing.Direction
    |> GlyphRun.withScript writing.Script
    |> GlyphRun.withLanguage (Language.ofString "c")
    |> GlyphRun.withFlags line.Flags
    |> GlyphRun.withClusterLevel (levelOf line.Level)

/// <summary>A new buffer without text.</summary>
let private blank = { Text = [||]; Flags = BufferFlags.Default; Level = 0; Size = ValueNone; Before = [||]; After = [||] }

/// <summary>What one font's check found: the lines the reuse shaped, those of them the full table served, and those left to the ordinary route.</summary>
[<Struct>]
type private Counted = { Reused: int; Crowded: int; Declined: int }

/// <summary>Checks lines on one plan of a font: what the reuse makes of a line is what HarfBuzz makes of it, and every field is that of the reference
/// pipeline.</summary>
/// <param name="writing">The writing.</param>
/// <param name="name">The font's name for the message.</param>
/// <param name="font">The font at its own size.</param>
/// <param name="plan">The plan, with the reuse to check.</param>
/// <param name="lines">The lines with HarfBuzz's answers.</param>
/// <returns>How many the reuse shaped.</returns>
let private checkLines writing name (font: Font) (plan: ShapePlan) (lines: struct (ReuseLine * struct (uint32 * uint32 * uint32 * struct (int * int * int * int)) array) array) =
    let plain = Execute.withoutUnitReuse plan
    let check (struct (line: ReuseLine, expected)) =
        let run = runOf writing line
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
    lines |> Array.filter check |> Array.length

/// <summary>A plan of a font for the lines of the differential, with tables of given settings.</summary>
/// <param name="writing">The writing.</param>
/// <param name="font">The font.</param>
/// <param name="settings">The settings.</param>
/// <returns>The plan, or none when the font is refused.</returns>
let private planOf writing (font: Font) settings =
    let props = GlyphRun.segmentProperties (runOf writing blank)
    match ShapePlan.create font props ImmutableArray.Empty ValueNone with
    | Error error -> failtest $"no plan: {error}"
    | Ok plan ->
        let otPlan = ValueOption.get plan.Ot
        let isCovered = (UnitProver.serves otPlan font && ValueOption.isSome (UnitProver.create otPlan font)) || (SyllableProver.serves otPlan && ValueOption.isSome (SyllableProver.create otPlan font))
        match isCovered with
        | false -> ValueNone
        | true -> ValueSome { plan with Units = UnitReuse.programWith settings otPlan font }

/// <summary>Checks a font at one place of its design space, on a first pass, a second one with everything learned, and two with a table that is full almost at
/// once.</summary>
/// <param name="font">The font.</param>
/// <param name="variations">The place, or none for the font's own.</param>
/// <param name="lines">The lines.</param>
/// <returns>The counts over all passes, or none when the font is refused.</returns>
let private checkFont (font: LayoutFont) (variations: string voption) (lines: ReuseLine array) =
    let place = match variations with | ValueSome text -> ImmutableArray.CreateRange (text.Split ',' |> Seq.choose (fun item -> match Variation.parse item with | Ok variation -> Some variation | Error _ -> None)) | ValueNone -> ImmutableArray.Empty
    let created = Font.create (Face.create (ReadOnlyMemory (File.ReadAllBytes font.Path)) 0u) |> Font.setVariations place
    match planOf font.Writing created eager, planOf font.Writing created (crowded (piecesOf font.Writing).Crowd) with
    | ValueSome plan, ValueSome small ->
        use blob = HbBlob.FromFile font.Path
        use face = new HbFace(blob, 0)
        let expected = lines |> Array.map (fun line -> struct (line, byHarfBuzz face { requestOf font with Text = line.Text; Before = line.Before; After = line.After; Flags = LanguagePrimitives.EnumOfValue (uint32 line.Flags); ClusterLevel = line.Level; FontSize = line.Size; Variations = variations }))
        let name = match variations with | ValueSome text -> $"{font.Name} at {text}" | ValueNone -> font.Name
        let checkLines = checkLines font.Writing
        let learning = [ checkLines name created plan expected; checkLines $"{name}, second pass" created plan expected ]
        let full = [ checkLines $"{name}, full table" created small expected; checkLines $"{name}, full table, second pass" created small expected ]
        let reused = List.sum learning + List.sum full
        ValueSome { Reused = reused; Crowded = List.sum full; Declined = 4 * lines.Length - reused }
    | _ -> ValueNone

/// <summary>Checks texts alone in their buffers on a font at its own size.</summary>
/// <param name="font">The font.</param>
/// <param name="texts">The texts.</param>
/// <returns>The lines the reuse shaped, over all passes, or none when the font is refused.</returns>
let tryTexts (font: LayoutFont) (texts: uint32 array array) =
    checkFont font ValueNone (texts |> Array.map (fun text -> { blank with Text = text })) |> ValueOption.map _.Reused

/// <summary>Checks texts alone in their buffers on a font at its own size.</summary>
/// <param name="font">The font, which the proof serves.</param>
/// <param name="texts">The texts.</param>
/// <returns>The lines the reuse shaped, over all passes.</returns>
let checkTexts (font: LayoutFont) (texts: uint32 array array) =
    match tryTexts font texts with
    | ValueSome count -> count
    | ValueNone -> failtest $"{font.Name} is refused"

/// <summary>Checks fonts side by side and prints what was covered.</summary>
/// <param name="writing">The writing.</param>
/// <param name="what">What the fonts are, for the printed line.</param>
/// <param name="cases">The fonts and their places.</param>
/// <returns>The lines the reuse shaped, over all passes.</returns>
let private checkAll (writing: Writing) what (cases: struct (LayoutFont * string voption) list) =
    let lines = seeds |> List.toArray |> Array.collect (linesOf writing)
    let counted = cases |> List.toArray |> Array.Parallel.map (fun (struct (font, place)) -> struct (font.Name, checkFont font place lines))
    let served = counted |> Array.choose (fun (struct (_, count)) -> match count with | ValueSome count -> Some count | ValueNone -> None)
    let reused = Array.sumBy _.Reused served
    Console.WriteLine $"{writing.Title} unit reuse, {what}: {reused} lines of {served.Length} of {counted.Length} fonts agree with HarfBuzz, {Array.sumBy _.Crowded served} of them from a full table, {Array.sumBy _.Declined served} left to the ordinary route."
    match Environment.GetEnvironmentVariable "UNIT_PROOF_VERBOSE" with
    | null | "" -> ()
    | _ -> counted |> Array.iter (fun (struct (name, count)) -> Console.WriteLine $"  {name}: %A{count}")
    reused

/// <summary>The variable fonts and the places of their design space they are checked at.</summary>
let private places = [ "wght=250"; "wght=633.5"; "wght=900,wdth=80" ]

/// <summary>Shapes a whole text three times through the document route on all cores, sharing one plan cache, and expects every line of each pass to be what
/// HarfBuzz makes of it, and the last pass to have found units.</summary>
/// <param name="font">The font.</param>
/// <param name="name">The text's file.</param>
/// <param name="learned">The units the plan must have learned from it.</param>
let private checkDocument (font: LayoutFont) name learned =
    let created = Font.create (Face.create (ReadOnlyMemory (File.ReadAllBytes font.Path)) 0u)
    let lines = corpusLines name Int32.MaxValue
    let text = lines |> Array.collect (fun line -> Array.append line [| 0x0Au |])
    let starts = lines |> Array.scan (fun at line -> at + line.Length + 1) 0
    let windows = ImmutableArray.CreateRange (Array.map2 (fun start (line: uint32 array) -> struct (start, line.Length)) starts[.. lines.Length - 1] lines)
    let settings = runOf font.Writing blank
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
        Expect.isGreaterThan (UnitReuse.tableOf program (ValueOption.get plan.Ot) created ClusterLevel.MonotoneGraphemes).Count learned "the plan learned units"

/// <summary>The differential for one writing.</summary>
/// <param name="writing">The writing.</param>
/// <param name="lines">The lines the reuse must shape over all fonts and passes.</param>
/// <param name="learned">The units a plan must learn from a text of the benchmark.</param>
/// <returns>The tests.</returns>
let private testsOf (writing: Writing) lines learned =
    let all = fonts writing
    let isVariable (font: LayoutFont) = (Face.referenceTable (Face.create (ReadOnlyMemory (File.ReadAllBytes font.Path)) 0u) (Tag.ofString "fvar")).Length > 0
    let variable = List.filter isVariable all
    testList $"{writing.Title} unit reuse" [
        testCase $"lines put together from units are HarfBuzz's for every {writing.Title} font, on a first and a second pass and with a full table" (fun () ->
            Expect.isGreaterThan (checkAll writing "fonts as they are" (all |> List.map (fun font -> struct (font, ValueNone)))) lines "the reuse shapes lines")
        if not variable.IsEmpty then
            testCase "lines put together from units are HarfBuzz's at other places of the variable fonts" (fun () ->
                let cases = List.allPairs variable places |> List.map (fun (font, place) -> struct (font, ValueSome place))
                Expect.isGreaterThan (checkAll writing "variable fonts" cases) 1_000 "the reuse shapes lines of variable fonts")
        for font in benchmarkedOf writing all do
            for name, _ in writing.Texts do
                testCase $"three passes over a document on all cores are HarfBuzz's, {font.Name}, {name}" (fun () -> checkDocument font name learned)
    ]

/// <summary>The lines the reuse must shape of each font of a syllabic writing it serves, over all passes, for the comparison to say something.</summary>
[<Literal>]
let private EasternLines = 500

/// <summary>The differential for one syllabic writing, over the fonts that are there: HarfBuzz has none in its own folders for some.</summary>
/// <param name="eastern">The writing.</param>
/// <returns>The tests.</returns>
let private easternTestsOf (eastern: EasternWriting) =
    let writing = eastern.Writing
    let all = fonts writing
    testList $"{writing.Title} unit reuse" [
        if not all.IsEmpty then
            testCase $"lines put together from units are HarfBuzz's for every {writing.Title} font, on a first and a second pass and with a full table" (fun () ->
                Expect.isGreaterThan (checkAll writing "fonts as they are" (all |> List.map (fun font -> struct (font, ValueNone)))) EasternLines "the reuse shapes lines")
        for font in benchmarkedOf writing all do
            for name, _ in writing.Texts do
                testCase $"three passes over a document on all cores are HarfBuzz's, {font.Name}, {name}" (fun () -> checkDocument font name 50)
    ]

/// <summary>The differential: a line put together from the units of a plan is what HarfBuzz makes of the line, whatever the table holds.</summary>
/// <returns>The tests.</returns>
let tests () = testList "unit reuse" (testsOf arabic 50_000 500 :: testsOf thai 3_000 200 :: List.map easternTestsOf eastern)
