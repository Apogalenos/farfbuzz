module Farfbuzz.Diff.ComplexShapers.UnitProofDiff

open System
open System.Collections.Concurrent
open System.Collections.Immutable
open System.IO
open System.Text
open Expecto
open FsCheck
open FsCheck.FSharp
open Farfbuzz
open Farfbuzz.Harness
open Farfbuzz.Harness.ShapeRequest
open Farfbuzz.Diff.HarfBuzzSharpShaper

/// <summary>The random lines of each font and seed, unless <c>UNIT_PROOF_CASES</c> asks for more.</summary>
let private caseCount =
    match Environment.GetEnvironmentVariable "UNIT_PROOF_CASES" with
    | null | "" -> 600
    | text -> int text

/// <summary>The seeds of the random lines, fixed so a failure replays.</summary>
let private seeds = [ 0x41524142UL; 0x46415253UL; 0x55524455UL ]

/// <summary>What the Arabic lines are drawn from: letters that join, letters that end a joining, marks, joiners, tatweel, digits of both kinds, punctuation,
/// spaces, a little Latin and the presentation forms.</summary>
let private arabicPools =
    [ 30, [ 0x0628, 0x0628; 0x062A, 0x062E; 0x0633, 0x063A; 0x0641, 0x0647; 0x0649, 0x064A; 0x067E, 0x067E; 0x0686, 0x0686; 0x06A9, 0x06A9; 0x06AF, 0x06AF; 0x06BE, 0x06BE; 0x06C1, 0x06C1; 0x06CC, 0x06CC ]
      18, [ 0x0622, 0x0627; 0x062F, 0x0632; 0x0648, 0x0648; 0x0691, 0x0691; 0x0698, 0x0698; 0x06C0, 0x06C0; 0x06D2, 0x06D3 ]
      6, [ 0x064B, 0x0655; 0x0670, 0x0670 ]
      2, [ 0x0610, 0x061A; 0x0656, 0x065F; 0x06D6, 0x06ED; 0x08E3, 0x08FF ]
      3, [ 0x200C, 0x200D ]
      2, [ 0x0640, 0x0640 ]
      5, [ 0x20, 0x20 ]
      2, [ 0x0660, 0x0669; 0x06F0, 0x06F9; 0x30, 0x39 ]
      3, [ 0x060C, 0x060C; 0x061B, 0x061B; 0x061F, 0x061F; 0x06D4, 0x06D4; 0x28, 0x2F; 0x5B, 0x5D; 0xAB, 0xAB; 0xBB, 0xBB; 0x2010, 0x201F ]
      1, [ 0x41, 0x5A; 0x61, 0x7A; 0xE0, 0xFF ]
      1, [ 0x0600, 0x061C; 0x066A, 0x06FF ]
      1, [ 0x0750, 0x077F; 0x08A0, 0x08C9; 0x0870, 0x0891 ]
      1, [ 0xFB50, 0xFDFF; 0xFE70, 0xFEFF; 0x2000, 0x206F ] ]

/// <summary>What the Thai lines are drawn from: consonants, tall and descending ones more often, vowels before, after, above and below them, the sara am, tone
/// marks and signs, digits, signs that stand alone, the unassigned character the nikhahit moves over, joiners, spaces, punctuation and a little Latin.</summary>
let private thaiPools =
    [ 24, [ 0x0E01, 0x0E2E ]
      8, [ 0x0E1B, 0x0E1B; 0x0E1D, 0x0E1D; 0x0E1F, 0x0E1F; 0x0E0D, 0x0E10; 0x0E2C, 0x0E2C ]
      8, [ 0x0E40, 0x0E44 ]
      6, [ 0x0E30, 0x0E30; 0x0E32, 0x0E32; 0x0E45, 0x0E45 ]
      8, [ 0x0E33, 0x0E33 ]
      9, [ 0x0E31, 0x0E31; 0x0E34, 0x0E37 ]
      5, [ 0x0E38, 0x0E3A ]
      10, [ 0x0E47, 0x0E4E ]
      2, [ 0x0E50, 0x0E59; 0x30, 0x39 ]
      2, [ 0x0E2F, 0x0E2F; 0x0E46, 0x0E46; 0x0E3F, 0x0E3F; 0x0E4F, 0x0E4F; 0x0E5A, 0x0E5B ]
      3, [ 0x200B, 0x200D ]
      5, [ 0x20, 0x20 ]
      2, [ 0x28, 0x2F; 0x5B, 0x5D; 0xAB, 0xAB; 0xBB, 0xBB; 0x2010, 0x201F ]
      1, [ 0x41, 0x5A; 0x61, 0x7A; 0xE0, 0xFF; 0x0300, 0x0301 ]
      1, [ 0x0E3B, 0x0E3E; 0x2000, 0x206F; 0x00AD, 0x00AD ] ]

/// <summary>A writing the proof covers, with what its differentials need: how its lines are asked for and what random ones are drawn from.</summary>
type Writing =
    { Title: string
      Tag: string  // of its script in the layout tables
      FurtherTags: string list  // the older and newer tags of the same script
      IsoScript: string
      Script: Script
      Direction: Direction
      DirectionName: string
      Pools: (int * (int * int) list) list
      Benchmarked: string list  // the fonts of the shaping benchmark whose boundaries the proof must find
      Texts: (string * int) list  // the texts these are checked on and how many of their lines
      FurtherFonts: string list }  // folders of HarfBuzz's tests with fonts of this writing alone

/// <summary>Arabic, right to left.</summary>
let arabic =
    { Title = "Arabic"
      Tag = "arab"
      FurtherTags = []
      IsoScript = "Arab"
      Script = Scripts.Arabic
      Direction = Rtl
      DirectionName = "rtl"
      Pools = arabicPools
      Benchmarked = [ "Amiri-Regular.ttf"; "NotoNastaliqUrdu-Regular.ttf"; "NotoNaskhArabic-Regular.ttf" ]
      Texts = [ "fa-thelittleprince.txt", 200; "fa-words.txt", 1500 ]
      FurtherFonts = [] }

/// <summary>Thai, left to right.</summary>
let thai =
    { Title = "Thai"
      Tag = "thai"
      FurtherTags = []
      IsoScript = "Thai"
      Script = Scripts.Thai
      Direction = Ltr
      DirectionName = "ltr"
      Pools = thaiPools
      Benchmarked = [ "NotoSansThai-Regular.ttf" ]
      Texts = [ "th-udhr.txt", 200 ]
      FurtherFonts = [ Path.Combine("test", "fuzzing", "fonts") ] }

/// <summary>One font of the differential: its name, its path, and the writing it is checked with.</summary>
type LayoutFont = { Name: string; Path: string; Writing: Writing }

/// <summary>The scripts of the layout tables of each file that was asked for, kept because every writing asks for those of the same files.</summary>
let private scriptsOfFiles = ConcurrentDictionary<string, Tag array>()

/// <summary>The scripts of the layout tables of a font.</summary>
/// <param name="path">The font's file.</param>
/// <returns>The tags of GSUB and GPOS.</returns>
let private scriptsOf (path: string) =
    let read (path: string) =
        let font = Font.create (Face.create (ReadOnlyMemory (File.ReadAllBytes path)) 0u)
        let tagsOf (scripts: ScriptRecord seq) = scripts |> Seq.map _.ScriptTag
        Seq.append (tagsOf font.Ot.Gsub.Value.Scripts) (tagsOf font.Ot.Gpos.Value.Scripts) |> Seq.distinct |> Seq.toArray
    scriptsOfFiles.GetOrAdd(path, read)

/// <summary>The files of a folder tree that hold an OpenType font with a script in GSUB or GPOS.</summary>
/// <param name="tags">The script's tags.</param>
/// <param name="folder">The folder.</param>
/// <returns>The fonts, sorted by path.</returns>
let private fontsUnder (tags: string list) (folder: string) =
    let wanted = List.map Tag.ofString tags
    let hasScript (path: string) = scriptsOf path |> Array.exists (fun tag -> List.contains tag wanted)
    match Directory.Exists folder with
    | false -> []
    | true ->
        [ "*.ttf"; "*.otf" ]
        |> List.collect (fun pattern -> Directory.EnumerateFiles(folder, pattern, SearchOption.AllDirectories) |> Seq.toList)
        |> List.filter hasScript
        |> List.sort

/// <summary>Every font with the layout of a writing in HarfBuzz's test and benchmark folders, the fonts of the benchmark data where those were fetched, and the
/// fonts of the folder <c>UNIT_PROOF_FONTS</c> names. The subsetter's expected outputs, thousands of cuts of the same few fonts, are left out but for
/// those of the layout tests.</summary>
/// <param name="writing">The writing.</param>
/// <returns>The fonts.</returns>
let fonts (writing: Writing) =
    let upstream = RepositoryPaths.upstream ()
    let fontsUnder = fontsUnder (writing.Tag :: writing.FurtherTags)
    let under (parts: string list) = fontsUnder (Path.Combine(Array.ofList (upstream :: parts)))
    let expected = Path.Combine(upstream, "test", "subset", "data", "expected")
    let layouts = Directory.EnumerateDirectories(expected, "layout.*") |> Seq.toList |> List.collect fontsUnder
    [ under [ "perf"; "fonts" ]; under [ "test"; "api"; "fonts" ]; under [ "test"; "shape"; "data" ]; under [ "test"; "subset"; "data"; "fonts" ]; under [ "test"; "vector"; "data"; "fonts" ]
      layouts; List.collect (fun folder -> under [ folder ]) writing.FurtherFonts; fontsUnder (Path.Combine(RepositoryPaths.root (), "artifacts", "bench-data", "fonts"))
      (match Environment.GetEnvironmentVariable "UNIT_PROOF_FONTS" with | null | "" -> [] | folder -> fontsUnder folder) ]
    |> List.concat
    |> List.map (fun path -> { Name = Path.GetRelativePath(RepositoryPaths.root (), path); Path = path; Writing = writing })

/// <summary>Generates a line of characters of a writing.</summary>
let private genLine (writing: Writing) =
    let codepoint = writing.Pools |> List.map (fun (weight, ranges) -> weight, Gen.oneof (List.map Gen.choose ranges)) |> Gen.frequency |> Gen.map uint32
    gen {
        let! length = Gen.frequency [ 6, Gen.choose (2, 8); 5, Gen.choose (9, 30); 1, Gen.choose (31, 90) ]
        return! Gen.arrayOfLength length codepoint
    }

/// <summary>The random lines of a seed.</summary>
/// <param name="writing">The writing.</param>
/// <param name="seed">The seed.</param>
/// <param name="count">Their count.</param>
/// <returns>The lines.</returns>
let randomLines (writing: Writing) (seed: uint64) count = Gen.sampleWithSeed (Rnd seed) 30 count (genLine writing)

/// <summary>The path of a text of the shaping benchmark: one of HarfBuzz's own, or one of the benchmark data.</summary>
/// <param name="name">The file's name.</param>
/// <returns>The path.</returns>
let private textPath (name: string) =
    let own = Path.Combine(RepositoryPaths.upstream (), "perf", "texts", name)
    match File.Exists own with
    | true -> own
    | false -> Path.Combine(RepositoryPaths.root (), "artifacts", "bench-data", "texts", name)

/// <summary>The first lines of a text of the shaping benchmark that hold no more than a number of characters.</summary>
/// <param name="name">The file's name.</param>
/// <param name="count">The count of lines.</param>
/// <returns>The lines.</returns>
let corpusLines (name: string) count =
    File.ReadLines(textPath name, Encoding.UTF8)
    |> Seq.map (fun line -> line.EnumerateRunes() |> Seq.map (fun rune -> uint32 rune.Value) |> Seq.toArray)
    |> Seq.filter (fun line -> line.Length > 0 && line.Length < 400)
    |> Seq.truncate count
    |> Seq.toArray

/// <summary>What HarfBuzz makes of characters: glyphs, clusters, flags and positions, the clusters counted from a first one.</summary>
/// <param name="face">HarfBuzz's face.</param>
/// <param name="request">The request without its text.</param>
/// <param name="text">The characters.</param>
/// <param name="first">The cluster of the first.</param>
/// <returns>The glyphs.</returns>
let private shapedByHarfBuzz (face: HbFace) (request: ShapeRequest) (text: uint32 array) (first: uint32) =
    match shapeOnce face { request with Text = text } with
    | Ok (ValueSome (struct (infos, positions, font))) ->
        font.Dispose()
        Array.map2 (fun (info: GlyphInfo) (position: GlyphPosition) -> struct (info.Codepoint, info.Mask, info.Cluster + first, struct (position.XAdvance, position.YAdvance, position.XOffset, position.YOffset))) infos positions
    | Ok ValueNone | Error _ -> failwith "HarfBuzz did not shape the line"

/// <summary>The characters as a line of a buffer holds them, each its own cluster.</summary>
/// <param name="text">The characters.</param>
/// <returns>The infos.</returns>
let private infosOf (text: uint32 array) =
    GlyphRun.addCodepoints (ReadOnlySpan text) 0 text.Length GlyphRun.empty |> fun run -> run.Infos.AsSpan().ToArray()

/// <summary>Spells characters for a message.</summary>
/// <param name="text">The characters.</param>
/// <returns>The spelling.</returns>
let spelled (text: uint32 array) = text |> Array.map (fun c -> $"%04X{c}") |> String.concat " "

/// <summary>Puts the glyphs of pieces of a line together in the order the line has them.</summary>
/// <param name="writing">The writing.</param>
/// <param name="pieces">The glyphs of the pieces, in the order of the characters.</param>
/// <returns>The glyphs, those of the last piece first when the line runs right to left.</returns>
let inLineOrder (writing: Writing) (pieces: 'T array array) =
    match writing.Direction = Rtl with
    | true -> pieces |> Array.rev |> Array.concat
    | false -> Array.concat pieces

/// <summary>Cuts a line at the boundaries the proof calls safe and expects HarfBuzz to make of the pieces, each shaped by itself and put side by side, what it
/// makes of the line.</summary>
/// <param name="writing">The writing.</param>
/// <param name="face">HarfBuzz's face.</param>
/// <param name="request">The request without its text.</param>
/// <param name="proof">The proof.</param>
/// <param name="prover">The prover of its letters.</param>
/// <param name="name">The font's name for the message.</param>
/// <param name="text">The line.</param>
/// <returns>The boundaries checked.</returns>
let private checkLine (writing: Writing) (face: HbFace) (request: ShapeRequest) (proof: UnitProof) (prover: LetterProver) name (text: uint32 array) =
    let starts: int array = Array.zeroCreate (text.Length + 1)
    let units = UnitKernel.cut prover proof (ReadOnlySpan (infosOf text)) (Span starts) |> TailCalls.settle
    match units with
    | 0 | 1 -> 0
    | _ ->
        let whole = shapedByHarfBuzz face request text 0u
        let pieces = Array.init units (fun unit -> shapedByHarfBuzz face request text[starts[unit] .. starts[unit + 1] - 1] (uint32 starts[unit]))
        let joined = inLineOrder writing pieces
        match joined = whole with
        | true -> units - 1
        | false ->
            let cuts = Array.init units (fun unit -> spelled text[starts[unit] .. starts[unit + 1] - 1]) |> String.concat " | "
            failtest $"{name}: HarfBuzz shapes the pieces differently from the line\n  {cuts}\n  line:   %A{whole}\n  pieces: %A{joined}"

/// <summary>The request of a line of a font in its writing, with the font functions of HarfBuzz's own.</summary>
/// <param name="font">The font.</param>
/// <returns>The request without a text.</returns>
let requestOf (font: LayoutFont) =
    { defaults font.Path [||] with Direction = ValueSome font.Writing.DirectionName; Script = ValueSome font.Writing.IsoScript; Shaper = ValueSome "ot"; FontFuncs = ValueSome "ot" }

/// <summary>The proof of the plan of a font for its writing, with default features.</summary>
/// <param name="font">The font.</param>
/// <returns>The proof and the prover, or none when the font is refused.</returns>
let private proofOf (font: LayoutFont) =
    let created = Font.create (Face.create (ReadOnlyMemory (File.ReadAllBytes font.Path)) 0u)
    let props = GlyphRun.empty |> GlyphRun.withDirection font.Writing.Direction |> GlyphRun.withScript font.Writing.Script |> GlyphRun.withLanguage (Language.ofString "c") |> GlyphRun.segmentProperties
    let plan = OtPlan.create created props ImmutableArray.Empty
    UnitProver.create plan created |> ValueOption.map (fun proof -> struct (proof, UnitProver.proverOf plan created proof))

/// <summary>Checks every line for a font.</summary>
/// <param name="font">The font.</param>
/// <param name="lines">The lines.</param>
/// <returns>The boundaries checked, or none when the font is refused.</returns>
let checkFont (font: LayoutFont) (lines: uint32 array seq) =
    match proofOf font with
    | ValueNone -> ValueNone
    | ValueSome (struct (proof, prover)) ->
        use blob = HbBlob.FromFile font.Path
        use face = new HbFace(blob, 0)
        ValueSome (Seq.sumBy (checkLine font.Writing face (requestOf font) proof { Plan = prover } font.Name) lines)

/// <summary>The offsets HarfBuzz gives the glyphs of a line.</summary>
/// <param name="font">The font.</param>
/// <param name="text">The line.</param>
/// <returns>The offsets.</returns>
let offsetsOf (font: LayoutFont) (text: uint32 array) =
    use blob = HbBlob.FromFile font.Path
    use face = new HbFace(blob, 0)
    shapedByHarfBuzz face (requestOf font) text 0u |> Array.map (fun (struct (_, _, _, struct (_, _, x, y))) -> struct (x, y))

/// <summary>The fonts of the shaping benchmark among those of a writing.</summary>
/// <param name="writing">The writing.</param>
/// <param name="all">The fonts.</param>
/// <returns>The fonts.</returns>
let benchmarkedOf (writing: Writing) (all: LayoutFont list) =
    all |> List.filter (fun font -> List.contains (Path.GetFileName font.Path) writing.Benchmarked && not (font.Name.Contains "subset"))

/// <summary>The differential for one writing.</summary>
/// <param name="writing">The writing.</param>
/// <param name="all">Its fonts.</param>
/// <returns>The tests.</returns>
let private testsOf (writing: Writing) (all: LayoutFont list) =
    [
        testCase $"HarfBuzz shapes random lines cut at proved boundaries as it shapes them whole, for every {writing.Title} font" (fun () ->
            let lines = seeds |> List.map (fun seed -> randomLines writing seed caseCount) |> Seq.concat |> Seq.toArray
            let checkedFonts = all |> List.toArray |> Array.Parallel.map (fun font -> struct (font.Name, checkFont font lines))
            let served = checkedFonts |> Array.filter (fun (struct (_, count)) -> ValueOption.isSome count)
            let boundaries = served |> Array.sumBy (fun (struct (_, count)) -> ValueOption.defaultValue 0 count)
            Console.WriteLine $"{writing.Title} unit proof: {boundaries} boundaries over {served.Length} of {all.Length} fonts agree with HarfBuzz."
            match Environment.GetEnvironmentVariable "UNIT_PROOF_VERBOSE" with
            | null | "" -> ()
            | _ -> checkedFonts |> Array.iter (fun (struct (name, count)) -> Console.WriteLine $"  {name}: %A{count}")
            Expect.isGreaterThan boundaries 10_000 "the proof finds boundaries to check")
        for font in benchmarkedOf writing all do
            testCase $"HarfBuzz shapes lines of texts cut at proved boundaries as it shapes them whole, {font.Name}" (fun () ->
                let lines = writing.Texts |> List.map (fun (name, count) -> corpusLines name count) |> Array.concat
                match checkFont font lines with
                | ValueSome boundaries -> Expect.isGreaterThan boundaries 1_000 "the proof finds boundaries in real text"
                | ValueNone -> failtest "the proof refuses the font")
    ]

/// <summary>The differential: HarfBuzz shapes a line cut at every boundary the proof calls safe as it shapes the line whole, in glyphs, clusters, flags and
/// positions, on random lines for every font with the layout of a writing and on texts for the fonts of the benchmark.</summary>
/// <returns>The tests.</returns>
let tests () =
    let arabicFonts = fonts arabic
    testList "unit proof" [
        testList "Arabic unit proof" [
            yield! testsOf arabic arabicFonts
            testCase "Gulzar, whose lookups skip base glyphs, is refused" (fun () ->
                let gulzar = arabicFonts |> List.find (fun font -> Path.GetFileName font.Path = "Gulzar-Regular.ttf")
                Expect.isTrue (ValueOption.isNone (proofOf gulzar)) "no proof")
        ]
        testList "Thai unit proof" (testsOf thai (fonts thai))
    ]
