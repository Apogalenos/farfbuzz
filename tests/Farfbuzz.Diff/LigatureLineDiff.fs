module Farfbuzz.Diff.LigatureLineDiff

open System
open System.Collections.Immutable
open System.IO
open Expecto
open Farfbuzz.Harness
open Farfbuzz
open Farfbuzz.Diff.GposAttachSynthDiff
open Farfbuzz.Diff.ComplexShapers.UnitSynthDiff
open Farfbuzz.Diff.PlainLineDiff

/// <summary>The random fonts, unless <c>LIGATURE_LINE_FONTS</c> asks for more.</summary>
let private fontCount =
    match Environment.GetEnvironmentVariable "LIGATURE_LINE_FONTS" with
    | null | "" -> 3000
    | text -> int text

/// <summary>The random lines of each font.</summary>
[<Literal>]
let private LinesPerFont = 40

/// <summary>The letters of the fonts, the first ones of the alphabet, with their glyphs: most of the glyphs a ligature is made of are among the first four.</summary>
let private letters = [ 0x61, 1; 0x62, 2; 0x63, 3; 0x64, 4; 0x65, 5; 0x66, 6 ]

/// <summary>The first of the glyphs no letter has.</summary>
[<Literal>]
let private FirstFormed = 14

/// <summary>A glyph a ligature is made of: a common letter mostly, a rare one or a glyph that a lookup makes.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>The glyph.</returns>
let private piece (rnd: Random) =
    match rnd.Next 8 with
    | 0 -> rnd.Next(1, 7)
    | 1 -> rnd.Next(FirstFormed, GlyphCount)
    | _ -> rnd.Next(1, 4)

/// <summary>A ligature substitution of two to five glyphs each, whose sets hold ligatures that begin alike in any order. One ligature in many has a single glyph.</summary>
/// <param name="rnd">The random source.</param>
/// <param name="written">Draws a ligature glyph.</param>
/// <returns>The bytes.</returns>
let private ligatures (rnd: Random) (written: unit -> int) =
    let covered = List.init (rnd.Next(1, 5)) (fun _ -> piece rnd) |> List.distinct |> List.sort
    let one () =
        let others = List.init (match rnd.Next 150 with | 0 -> 0 | _ -> rnd.Next(1, 5)) (fun _ -> piece rnd)
        Array.concat (List.map u16 (written () :: others.Length + 1 :: others))
    let sets = covered |> List.map (fun _ -> let set = List.init (rnd.Next(1, 7)) (fun _ -> one ()) in withParts [ set.Length ] set)
    let parts = coverage covered :: sets
    let offsets = placed (2 * (2 + parts.Length)) parts
    Array.concat [ u16 1; u16 offsets.Head; u16 covered.Length; Array.concat (List.map u16 offsets.Tail); Array.concat parts ]

/// <summary>The substitutions of a font: lookups of ligatures, of one subtable or more, with single substitutions and chained contexts between them now and then. Most write
/// glyphs that no later lookup reads, the others any glyph.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>The table.</returns>
let private substitutions (rnd: Random) =
    let count = rnd.Next(1, 5)
    let unread = rnd.Next 3 > 0
    let lookup index =
        let written () = match unread with | true -> GlyphCount - 1 - rnd.Next 3 | false -> rnd.Next(1, GlyphCount)
        let flag = [| 0; 0; 0; 1; 8; 8; 4; 2; 0x10 |][rnd.Next 9]
        match index, rnd.Next 6 with
        | 0, _ | _, (0 | 1 | 2 | 3) -> "liga", lookupBytes 4 flag (List.init (rnd.Next(1, 4)) (fun _ -> ligatures rnd written)) (rnd.Next 4 = 0) 0
        | _, 4 -> "liga", lookupBytes 1 flag [ single rnd ] false 0
        | _ -> "liga", lookupBytes 6 flag [ context rnd true [ count ] ] false 0
    let nested = "zzzz", lookupBytes 1 0 [ single rnd ] false 0
    let all = List.init count lookup
    let rotated = match rnd.Next 2 with | 0 -> all | _ -> List.rev all
    layoutTable (rotated @ [ nested ])

/// <summary>The glyph classes of a font, in which now and then a glyph a lookup makes is a mark or a ligature.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>The table.</returns>
let private classes (rnd: Random) =
    let classOf glyph =
        match glyph < FirstFormed with
        | true -> match rnd.Next 30 with | 0 -> 2 | 1 -> 0 | _ -> 1
        | false -> [| 1; 1; 1; 2; 2; 2; 2; 2; 0; 3 |][rnd.Next 10]
    let table = classDef (List.init (GlyphCount - 1) (fun index -> index + 1, classOf (index + 1)) |> List.filter (fun (_, klass) -> klass > 0))
    Array.concat [ u32 0x00010000; u16 12; u16 0; u16 0; u16 0; table ]

/// <summary>A whole font from its random numbers: with glyph classes mostly, and with pair kerning mostly.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>The file's bytes.</returns>
let private fontOf (rnd: Random) =
    let gdef = match rnd.Next 4 with | 0 -> [] | _ -> [ "GDEF", classes rnd ]
    let gpos = match rnd.Next 3 with | 0 -> [] | _ -> [ "GPOS", layoutTable (List.init (rnd.Next(1, 3)) (fun _ -> "kern", lookupBytes 2 0 [ pair rnd ] false 0)) ]
    sfnt (basics letters @ gdef @ gpos @ [ "GSUB", substitutions rnd ] |> List.sortBy fst)

/// <summary>The run of a line as <see cref="runOf"/> makes it, one in four with clusters a caller chose: some shared by neighbours, falling, or in no order.</summary>
/// <param name="rnd">The random source.</param>
/// <param name="text">The line.</param>
/// <returns>The run.</returns>
let private clustered (rnd: Random) (text: uint32 array) =
    let run = runOf rnd text
    let withClusters (cluster: int -> int) = { run with Infos = ImmutableArray.CreateRange(run.Infos |> Seq.mapi (fun index info -> { info with Cluster = uint32 (cluster index) })) }
    match rnd.Next 12 with
    | 0 -> withClusters (fun index -> index / 2)
    | 1 -> withClusters (fun index -> text.Length - index / 2)
    | 2 -> withClusters (fun _ -> rnd.Next 5)
    | _ -> run

/// <summary>Checks one random font.</summary>
/// <param name="folder">Where the font is written, for HarfBuzz to read. It stays there when something differs.</param>
/// <param name="seed">The font's seed.</param>
/// <returns>What it showed, and the lines of a new buffer some ligature shortened.</returns>
let private checkSeed folder seed =
    let rnd = Random (seed: int)
    let path = Path.Combine(folder, $"ligature-{seed}.ttf")
    let bytes = fontOf rnd
    File.WriteAllBytes(path, bytes)
    let font = Font.create (Face.create (ReadOnlyMemory bytes) 0u)
    let letter () = match rnd.Next 6 with | 0 -> 0x61u + uint32 (rnd.Next 6) | _ -> 0x61u + uint32 (rnd.Next 3)
    let lines = Array.init LinesPerFont (fun _ -> Array.init (match rnd.Next 6 with | 0 -> rnd.Next(30, 200) | _ -> rnd.Next(1, 14)) (fun _ -> letter ()))
    let shown = checkLines path 0 font ImmutableArray.Empty rnd lines clustered
    let shortens (text: uint32 array) =
        let run = GlyphRun.addCodepoints (ReadOnlySpan text) 0 text.Length GlyphRun.empty |> GlyphRun.guessSegmentProperties Language.cLocale
        let struct (shaped, _) = Shape.shapeCached PlanCache.empty font ImmutableArray.Empty ValueNone run
        match shaped with
        | Ok shaped -> shaped.Infos.Length < text.Length
        | Error _ -> false
    match shown.Failures with
    | [] -> File.Delete path
    | _ -> ()
    struct (shown, lines |> Array.filter shortens |> Array.length)

/// <summary>A font in which the second of two lookups joins its first glyph to so many others that its digest rules none out, and in which the first lookup makes one of them of a
/// letter that is not: nothing but the list of the ligatures tells that the second lookup applies.</summary>
/// <param name="ends">The glyphs a ligature ends with.</param>
/// <param name="made">The glyph the first lookup makes of the letter.</param>
/// <returns>The file's bytes.</returns>
let private crowded (ends: int list) made =
    let letter, first, joined = 1, 2, 3
    let replace = Array.concat [ u16 2; u16 8; u16 1; u16 made; coverage [ letter ] ]
    let set = ends |> List.map (fun ending -> Array.concat [ u16 joined; u16 2; u16 ending ])
    let joins = withParts [ set.Length ] set
    let join = Array.concat [ u16 1; u16 (8 + joins.Length); u16 1; u16 8; joins; coverage [ first ] ]
    sfnt (basics letters @ [ "GSUB", layoutTable [ "liga", lookupBytes 1 0 [ replace ] false 0; "liga", lookupBytes 4 0 [ join ] false 0 ] ] |> List.sortBy fst)

/// <summary>The differential of the ligatures formed without the general engine, on random fonts of little else.</summary>
/// <returns>The tests.</returns>
let tests () =
    let folder = Path.Combine(RepositoryPaths.root (), "artifacts", "ligature-synthetic")
    Directory.CreateDirectory folder |> ignore
    testList "ligature lines" [
        testCase "random lines of random fonts are those of the general engine, of HarfBuzz and of a document" (fun () ->
            let results = Array.init fontCount id |> Array.Parallel.map (checkSeed folder)
            let shown = results |> Array.map (fun (struct (shown, _)) -> shown)
            let shortened = results |> Array.sumBy (fun (struct (_, shortened)) -> shortened)
            let direct, held = Array.sumBy _.Direct shown, Array.sumBy _.Compared shown
            Console.WriteLine $"Ligature lines: {fontCount * LinesPerFont} lines of {fontCount} random fonts, {direct} without the general shaper, {shortened} with a ligature, {held} held against HarfBuzz."
            let failures = shown |> Seq.collect _.Failures |> Seq.toArray
            let listed = failures |> Array.truncate 8 |> String.concat "\n"
            Expect.isTrue (Array.isEmpty failures) $"{failures.Length} lines differ, the first of them:\n{listed}"
            Expect.isGreaterThan shortened (fontCount * 10) "ligatures form"
            Expect.isGreaterThan held (fontCount * 4) "lines are held against HarfBuzz")
        testCase "a ligature of a glyph an earlier lookup makes forms however many the lookup has" (fun () ->
            let path = Path.Combine(folder, "crowded.ttf")
            let ends = [ 3 .. 1100 ] @ [ for step in 18 .. 63 -> step * 64 ]
            let bytes = crowded ends 900
            File.WriteAllBytes(path, bytes)
            let font = Font.create (Face.create (ReadOnlyMemory bytes) 0u)
            let shown = checkLines path 0 font ImmutableArray.Empty (Random 1) [| [| 0x62u; 0x61u |]; [| 0x61u; 0x62u; 0x61u; 0x64u |]; [| 0x61u; 0x64u; 0x61u |] |] (fun _ text ->
                GlyphRun.addCodepoints (ReadOnlySpan text) 0 text.Length GlyphRun.empty |> GlyphRun.guessSegmentProperties Language.cLocale)
            Expect.equal shown.Failures [] "HarfBuzz and the general engine agree"
            Expect.equal shown.Compared 3 "every line is held against HarfBuzz"
            let plain = GlyphRun.addCodepoints (ReadOnlySpan [| 0x61u; 0x62u; 0x62u |]) 0 3 GlyphRun.empty |> GlyphRun.guessSegmentProperties Language.cLocale
            match Execute.createPlan font plain.SegmentProperties ImmutableArray.Empty ValueNone with
            | Error error -> failtest $"the plan is made: {error}"
            | Ok plan ->
                Execute.run plan font ImmutableArray.Empty plain |> ignore
                match plan.GsubDirect.TryGet 0 with
                | ValueSome (DirectRules _) -> ()
                | ValueSome (DirectLigatures _ | DirectRefused) | ValueNone -> failtest "the loop applies the first lookup, whatever the second makes of its glyphs"
                match plan.GsubDirect.TryGet 1 with
                | ValueSome (DirectLigatures (_, table)) -> Expect.isFalse table.IsValueCreated "a line without a pair of the ligatures makes no table of them"
                | ValueSome (DirectRules _ | DirectRefused) | ValueNone -> failtest "the loop looks for the ligatures of the second lookup")
    ]
