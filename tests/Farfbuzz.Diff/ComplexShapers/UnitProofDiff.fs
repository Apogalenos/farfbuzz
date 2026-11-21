module Farfbuzz.Diff.ComplexShapers.UnitProofDiff

open System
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

/// <summary>One font of the differential: its name, its bytes for Farfbuzz and its path for HarfBuzz.</summary>
type ArabicFont = { Name: string; Path: string }

/// <summary>The files of a folder tree that hold an OpenType font with an Arabic script in GSUB or GPOS.</summary>
/// <param name="folder">The folder.</param>
/// <returns>The fonts, sorted by path.</returns>
let private arabicFontsUnder (folder: string) =
    let hasArabic (path: string) =
        let font = Font.create (Face.create (ReadOnlyMemory (File.ReadAllBytes path)) 0u)
        let arab = Tag.ofString "arab"
        Seq.exists (fun (record: ScriptRecord) -> record.ScriptTag = arab) font.Ot.Gsub.Value.Scripts || Seq.exists (fun (record: ScriptRecord) -> record.ScriptTag = arab) font.Ot.Gpos.Value.Scripts
    match Directory.Exists folder with
    | false -> []
    | true ->
        [ "*.ttf"; "*.otf" ]
        |> List.collect (fun pattern -> Directory.EnumerateFiles(folder, pattern, SearchOption.AllDirectories) |> Seq.toList)
        |> List.filter hasArabic
        |> List.sort

/// <summary>Every font with Arabic layout in HarfBuzz's test and benchmark folders, and Noto Naskh Arabic where the benchmark data were fetched. The
/// subsetter's expected outputs, thousands of cuts of the same few fonts, are left out but for those of the layout tests.</summary>
/// <returns>The fonts.</returns>
let fonts () =
    let upstream = RepositoryPaths.upstream ()
    let under (parts: string list) = arabicFontsUnder (Path.Combine(Array.ofList (upstream :: parts)))
    let expected = Path.Combine(upstream, "test", "subset", "data", "expected")
    let layouts = Directory.EnumerateDirectories(expected, "layout.*") |> Seq.toList |> List.collect arabicFontsUnder
    [ under [ "perf"; "fonts" ]; under [ "test"; "api"; "fonts" ]; under [ "test"; "shape"; "data" ]; under [ "test"; "subset"; "data"; "fonts" ]; under [ "test"; "vector"; "data"; "fonts" ]
      layouts; arabicFontsUnder (Path.Combine(RepositoryPaths.root (), "artifacts", "bench-data", "fonts")) ]
    |> List.concat
    |> List.map (fun path -> { Name = Path.GetRelativePath(RepositoryPaths.root (), path); Path = path })

/// <summary>What the lines are drawn from: letters that join, letters that end a joining, marks, joiners, tatweel, digits of both kinds, punctuation,
/// spaces, a little Latin and the presentation forms.</summary>
let private pools =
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

/// <summary>Generates a line of characters.</summary>
let private genLine =
    let codepoint = pools |> List.map (fun (weight, ranges) -> weight, Gen.oneof (List.map Gen.choose ranges)) |> Gen.frequency |> Gen.map uint32
    gen {
        let! length = Gen.frequency [ 6, Gen.choose (2, 8); 5, Gen.choose (9, 30); 1, Gen.choose (31, 90) ]
        return! Gen.arrayOfLength length codepoint
    }

/// <summary>The random lines of a seed.</summary>
/// <param name="seed">The seed.</param>
/// <param name="count">Their count.</param>
/// <returns>The lines.</returns>
let randomLines (seed: uint64) count = Gen.sampleWithSeed (Rnd seed) 30 count genLine

/// <summary>The first lines of a text of the shaping benchmark that hold no more than a number of characters.</summary>
/// <param name="name">The file's name.</param>
/// <param name="count">The count of lines.</param>
/// <returns>The lines.</returns>
let corpusLines (name: string) count =
    File.ReadLines(Path.Combine(RepositoryPaths.upstream (), "perf", "texts", name), Encoding.UTF8)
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

/// <summary>Cuts a line at the boundaries the proof calls safe and expects HarfBuzz to make of the pieces, each shaped by itself and joined with the last first,
/// what it makes of the line.</summary>
/// <param name="face">HarfBuzz's face.</param>
/// <param name="request">The request without its text.</param>
/// <param name="proof">The proof.</param>
/// <param name="prover">The prover of its letters.</param>
/// <param name="name">The font's name for the message.</param>
/// <param name="text">The line.</param>
/// <returns>The boundaries checked.</returns>
let private checkLine (face: HbFace) (request: ShapeRequest) (proof: UnitProof) (prover: LetterProver) name (text: uint32 array) =
    let starts: int array = Array.zeroCreate (text.Length + 1)
    let units = UnitKernel.cut prover proof (ReadOnlySpan (infosOf text)) (Span starts) |> TailCalls.settle
    match units with
    | 0 | 1 -> 0
    | _ ->
        let whole = shapedByHarfBuzz face request text 0u
        let pieces = Array.init units (fun unit -> shapedByHarfBuzz face request text[starts[unit] .. starts[unit + 1] - 1] (uint32 starts[unit]))
        let joined = pieces |> Array.rev |> Array.concat
        match joined = whole with
        | true -> units - 1
        | false ->
            let cuts = Array.init units (fun unit -> spelled text[starts[unit] .. starts[unit + 1] - 1]) |> String.concat " | "
            failtest $"{name}: HarfBuzz shapes the pieces differently from the line\n  {cuts}\n  line:   %A{whole}\n  pieces: %A{joined}"

/// <summary>The request of a line of a font: Arabic, right to left, with the font functions of HarfBuzz's own.</summary>
/// <param name="font">The font.</param>
/// <returns>The request without a text.</returns>
let requestOf (font: ArabicFont) =
    { defaults font.Path [||] with Direction = ValueSome "rtl"; Script = ValueSome "Arab"; Shaper = ValueSome "ot"; FontFuncs = ValueSome "ot" }

/// <summary>The proof of a font's Arabic plan with default features.</summary>
/// <param name="font">The font.</param>
/// <returns>The proof and the prover, or none when the font is refused.</returns>
let private proofOf (font: ArabicFont) =
    let created = Font.create (Face.create (ReadOnlyMemory (File.ReadAllBytes font.Path)) 0u)
    let props = GlyphRun.empty |> GlyphRun.withDirection Rtl |> GlyphRun.withScript Scripts.Arabic |> GlyphRun.withLanguage (Language.ofString "c") |> GlyphRun.segmentProperties
    let plan = OtPlan.create created props ImmutableArray.Empty
    UnitProver.create plan created |> ValueOption.map (fun proof -> struct (proof, UnitProver.proverOf plan created proof))

/// <summary>Checks every line for a font.</summary>
/// <param name="font">The font.</param>
/// <param name="lines">The lines.</param>
/// <returns>The boundaries checked, or none when the font is refused.</returns>
let checkFont (font: ArabicFont) (lines: uint32 array seq) =
    match proofOf font with
    | ValueNone -> ValueNone
    | ValueSome (struct (proof, prover)) ->
        use blob = HbBlob.FromFile font.Path
        use face = new HbFace(blob, 0)
        ValueSome (Seq.sumBy (checkLine face (requestOf font) proof { Plan = prover } font.Name) lines)

/// <summary>The offsets HarfBuzz gives the glyphs of a line.</summary>
/// <param name="font">The font.</param>
/// <param name="text">The line.</param>
/// <returns>The offsets.</returns>
let offsetsOf (font: ArabicFont) (text: uint32 array) =
    use blob = HbBlob.FromFile font.Path
    use face = new HbFace(blob, 0)
    shapedByHarfBuzz face (requestOf font) text 0u |> Array.map (fun (struct (_, _, _, struct (_, _, x, y))) -> struct (x, y))

/// <summary>The three fonts of the shaping benchmark whose boundaries the proof must find.</summary>
let private benchmarked = [ "Amiri-Regular.ttf"; "NotoNastaliqUrdu-Regular.ttf"; "NotoNaskhArabic-Regular.ttf" ]

/// <summary>The differential: HarfBuzz shapes a line cut at every boundary the proof calls safe as it shapes the line whole, in glyphs, clusters, flags and
/// positions, on random lines for every font with Arabic layout and on the Persian texts for the fonts of the benchmark.</summary>
/// <returns>The tests.</returns>
let tests () =
    let all = fonts ()
    testList "Arabic unit proof" [
        testCase "HarfBuzz shapes random lines cut at proved boundaries as it shapes them whole, for every Arabic font" (fun () ->
            let lines = seeds |> List.map (fun seed -> randomLines seed caseCount) |> Seq.concat |> Seq.toArray
            let checkedFonts = all |> List.toArray |> Array.Parallel.map (fun font -> struct (font.Name, checkFont font lines))
            let served = checkedFonts |> Array.filter (fun (struct (_, count)) -> ValueOption.isSome count)
            let boundaries = served |> Array.sumBy (fun (struct (_, count)) -> ValueOption.defaultValue 0 count)
            Console.WriteLine $"Arabic unit proof: {boundaries} boundaries over {served.Length} of {all.Length} fonts agree with HarfBuzz."
            match Environment.GetEnvironmentVariable "UNIT_PROOF_VERBOSE" with
            | null | "" -> ()
            | _ -> checkedFonts |> Array.iter (fun (struct (name, count)) -> Console.WriteLine $"  {name}: %A{count}")
            Expect.isGreaterThan boundaries 10_000 "the proof finds boundaries to check")
        for font in all |> List.filter (fun font -> List.contains (Path.GetFileName font.Path) benchmarked && not (font.Name.Contains "subset")) do
            testCase $"HarfBuzz shapes Persian lines cut at proved boundaries as it shapes them whole, {font.Name}" (fun () ->
                let lines = Array.append (corpusLines "fa-thelittleprince.txt" 200) (corpusLines "fa-words.txt" 1500)
                match checkFont font lines with
                | ValueSome boundaries -> Expect.isGreaterThan boundaries 1_000 "the proof finds boundaries in real text"
                | ValueNone -> failtest "the proof refuses the font")
        testCase "Gulzar, whose lookups skip base glyphs, is refused" (fun () ->
            let gulzar = all |> List.find (fun font -> Path.GetFileName font.Path = "Gulzar-Regular.ttf")
            Expect.isTrue (ValueOption.isNone (proofOf gulzar)) "no proof")
    ]
