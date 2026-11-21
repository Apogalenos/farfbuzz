module Farfbuzz.Diff.ComplexShapers.UnitSynthDiff

open System
open System.IO
open System.Text
open Expecto
open Farfbuzz.Harness
open Farfbuzz.Diff.GposAttachSynthDiff
open Farfbuzz.Diff.ComplexShapers.UnitProofDiff

/// <summary>The random fonts, unless <c>UNIT_SYNTH_FONTS</c> asks for more.</summary>
let private fontCount =
    match Environment.GetEnvironmentVariable "UNIT_SYNTH_FONTS" with
    | null | "" -> 1500
    | text -> int text

/// <summary>The random lines of each font.</summary>
[<Literal>]
let private LinesPerFont = 60

/// <summary>The glyphs of a font: the characters' own, then as many again for their forms, their ligatures and what they become.</summary>
[<Literal>]
let private GlyphCount = 30

/// <summary>The characters of a font with their glyphs: letters that join on both sides, letters that join on their right, hamza, which joins on neither, vowel
/// marks, a madda and the alef it composes with, tatweel and space.</summary>
let private mapped =
    [ 0x20, 10; 0x621, 11; 0x622, 13; 0x627, 1; 0x628, 2; 0x62F, 3; 0x633, 5; 0x640, 9; 0x644, 6; 0x648, 4; 0x64E, 7; 0x651, 8; 0x653, 12 ]

/// <summary>What the lines are drawn from, a character as often as it is listed.</summary>
let private alphabet =
    [| 0x627; 0x627; 0x627; 0x628; 0x628; 0x62F; 0x62F; 0x62F; 0x633; 0x644; 0x648; 0x648; 0x621; 0x622; 0x64E; 0x651; 0x653; 0x640; 0x20; 0x200C; 0x200D |]

/// <summary>Some of the glyphs of a font, sorted.</summary>
/// <param name="rnd">The random source.</param>
/// <param name="most">The most glyphs.</param>
/// <returns>The glyphs, at least one.</returns>
let private someGlyphs (rnd: Random) most =
    List.init (rnd.Next(1, most + 1)) (fun _ -> rnd.Next(1, GlyphCount)) |> List.distinct |> List.sort

/// <summary>A head of 16-bit fields, the last of them offsets to the parts that follow it.</summary>
/// <param name="fields">The fields before the offsets.</param>
/// <param name="parts">The parts.</param>
/// <returns>The bytes.</returns>
let private withParts (fields: int list) (parts: byte array list) =
    let offsets = placed (2 * (fields.Length + parts.Length)) parts
    Array.concat [ Array.concat (List.map u16 (fields @ offsets)); Array.concat parts ]

/// <summary>A subtable that maps each covered glyph to a part of its own.</summary>
/// <param name="rnd">The random source.</param>
/// <param name="part">Makes the part of a glyph.</param>
/// <returns>The bytes.</returns>
let private perGlyph (rnd: Random) (part: int -> byte array) =
    let covered = someGlyphs rnd 4
    let parts = coverage covered :: List.map part covered
    let offsets = placed (2 * (2 + parts.Length)) parts
    Array.concat [ u16 1; u16 offsets.Head; u16 covered.Length; Array.concat (List.map u16 offsets.Tail); Array.concat parts ]

/// <summary>A single substitution of a list of glyphs.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>The bytes.</returns>
let private single (rnd: Random) =
    let covered = someGlyphs rnd 6
    let targets = covered |> List.map (fun _ -> u16 (rnd.Next(1, GlyphCount)))
    Array.concat [ u16 2; u16 (6 + 2 * covered.Length); u16 covered.Length; Array.concat targets; coverage covered ]

/// <summary>A multiple substitution, an empty sequence among its targets now and then, which deletes the glyph.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>The bytes.</returns>
let private multiple (rnd: Random) =
    perGlyph rnd (fun _ ->
        let sequence = List.init (match rnd.Next 8 with | 0 -> 0 | _ -> rnd.Next(1, 4)) (fun _ -> rnd.Next(1, GlyphCount))
        Array.concat (List.map u16 (sequence.Length :: sequence)))

/// <summary>A ligature substitution.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>The bytes.</returns>
let private ligature (rnd: Random) =
    let one () =
        let others = List.init (rnd.Next(1, 3)) (fun _ -> rnd.Next(1, GlyphCount))
        Array.concat (List.map u16 (rnd.Next(1, GlyphCount) :: others.Length + 1 :: others))
    perGlyph rnd (fun _ -> let ligatures = List.init (rnd.Next(1, 3)) (fun _ -> one ()) in withParts [ ligatures.Length ] ligatures)

/// <summary>A reverse chaining substitution with a glyph set before or after it.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>The bytes.</returns>
let private reverse (rnd: Random) =
    let covered = someGlyphs rnd 3
    let before, after = List.init (rnd.Next 2) (fun _ -> coverage (someGlyphs rnd 4)), List.init (rnd.Next 3) (fun _ -> coverage (someGlyphs rnd 4))
    let head = 2 * (5 + before.Length + after.Length + covered.Length)
    let offsets = placed head (coverage covered :: before @ after)
    let backtrack, lookahead = List.splitAt before.Length offsets.Tail
    let fields = [ 1; offsets.Head; before.Length ] @ backtrack @ [ after.Length ] @ lookahead @ (covered.Length :: List.map (fun _ -> rnd.Next(1, GlyphCount)) covered)
    Array.concat [ Array.concat (List.map u16 fields); coverage covered; Array.concat before; Array.concat after ]

/// <summary>The lookups a rule applies, each at a place of its input.</summary>
/// <param name="rnd">The random source.</param>
/// <param name="inputs">The glyphs of the input.</param>
/// <param name="nested">The lookups to choose from.</param>
/// <returns>The fields: the count, then a place and a lookup for each.</returns>
let private records (rnd: Random) inputs (nested: int list) =
    let count = rnd.Next(0, 3)
    count, List.init count (fun _ -> [ rnd.Next inputs; nested[rnd.Next nested.Length] ]) |> List.concat

/// <summary>The rules of a context by glyphs or by classes: one set for a covered glyph or a class, each of one or two rules.</summary>
/// <param name="rnd">The random source.</param>
/// <param name="chained">Whether the rules have a backtrack and a lookahead.</param>
/// <param name="limit">The values of the sequences are below it.</param>
/// <param name="nested">The lookups to choose from.</param>
/// <returns>The set's bytes.</returns>
let private ruleSet (rnd: Random) chained limit (nested: int list) =
    let values count = List.init count (fun _ -> rnd.Next(1, limit))
    let rule () =
        let inputs = rnd.Next(1, 4)
        let count, applied = records rnd inputs nested
        let counted (list: int list) = list.Length :: list
        let fields =
            match chained with
            | false -> [ inputs; count ] @ values (inputs - 1) @ applied
            | true -> counted (values (rnd.Next 3)) @ (inputs :: values (inputs - 1)) @ counted (values (rnd.Next 3)) @ (count :: applied)
        Array.concat (List.map u16 fields)
    let rules = List.init (rnd.Next(1, 3)) (fun _ -> rule ())
    withParts [ rules.Length ] rules

/// <summary>The classes of some glyphs.</summary>
/// <param name="rnd">The random source.</param>
/// <param name="classes">The classes, zero with them.</param>
/// <returns>The class definition.</returns>
let private someClasses (rnd: Random) classes = classDef (someGlyphs rnd 8 |> List.map (fun glyph -> glyph, rnd.Next(1, classes)))

/// <summary>A context or chaining context subtable of any of the three formats.</summary>
/// <param name="rnd">The random source.</param>
/// <param name="chained">Whether it has a backtrack and a lookahead.</param>
/// <param name="nested">The lookups its rules may apply.</param>
/// <returns>The bytes.</returns>
let private context (rnd: Random) chained (nested: int list) =
    let classes = 4
    match rnd.Next 3 with
    | 0 ->
        let covered = someGlyphs rnd 3
        let parts = coverage covered :: List.map (fun _ -> ruleSet rnd chained GlyphCount nested) covered
        let offsets = placed (2 * (2 + parts.Length)) parts
        Array.concat [ u16 1; u16 offsets.Head; u16 covered.Length; Array.concat (List.map u16 offsets.Tail); Array.concat parts ]
    | 1 ->
        let definitions = List.init (match chained with | true -> 3 | false -> 1) (fun _ -> someClasses rnd classes)
        let sets = List.init classes (fun _ -> ruleSet rnd chained classes nested)
        let parts = coverage (someGlyphs rnd 8) :: definitions @ sets
        let offsets = placed (2 * (2 + parts.Length)) parts
        let heads, tails = List.splitAt (1 + definitions.Length) offsets
        Array.concat [ u16 2; Array.concat (List.map u16 heads); u16 classes; Array.concat (List.map u16 tails); Array.concat parts ]
    | _ ->
        let covers count = List.init count (fun _ -> coverage (someGlyphs rnd 4))
        let inputs = rnd.Next(1, 4)
        let input = covers inputs
        let count, applied = records rnd inputs nested
        match chained with
        | false ->
            let offsets = placed (2 * (3 + inputs + applied.Length)) input
            Array.concat [ Array.concat (List.map u16 ([ 3; inputs; count ] @ offsets @ applied)); Array.concat input ]
        | true ->
            let before, after = covers (rnd.Next 3), covers (rnd.Next 3)
            let offsets = placed (2 * (5 + before.Length + inputs + after.Length + applied.Length)) (before @ input @ after)
            let backtrack, rest = List.splitAt before.Length offsets
            let entered, lookahead = List.splitAt inputs rest
            let fields = (3 :: before.Length :: backtrack) @ (inputs :: entered) @ (after.Length :: lookahead) @ (count :: applied)
            Array.concat [ Array.concat (List.map u16 fields); Array.concat (before @ input @ after) ]

/// <summary>A pair adjustment by glyphs or by classes, some values of which are zero, with a value for the second glyph now and then.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>The bytes.</returns>
let private pair (rnd: Random) =
    let second = match rnd.Next 4 with | 0 -> 4 | _ -> 0
    let value () = match rnd.Next 3 with | 0 -> 0 | _ -> rnd.Next(-80, 80) &&& 0xFFFF
    let both () = value () :: (match second with | 0 -> [] | _ -> [ value () ])
    match rnd.Next 2 with
    | 0 ->
        let covered = someGlyphs rnd 4
        let set () = let seconds = someGlyphs rnd 3 in Array.concat (List.map u16 (seconds.Length :: List.collect (fun glyph -> glyph :: both ()) seconds))
        let parts = coverage covered :: List.map (fun _ -> set ()) covered
        let offsets = placed (2 * (4 + parts.Length)) parts
        Array.concat [ u16 1; u16 offsets.Head; u16 4; u16 second; u16 covered.Length; Array.concat (List.map u16 offsets.Tail); Array.concat parts ]
    | _ ->
        let rows, columns = 3, 3
        let values = List.init (rows * columns) (fun _ -> both ()) |> List.concat
        let parts = [ coverage (someGlyphs rnd 8); someClasses rnd rows; someClasses rnd columns ]
        let offsets = placed (2 * (8 + values.Length)) parts
        Array.concat [ Array.concat (List.map u16 ([ 2; offsets[0]; 4; second; offsets[1]; offsets[2]; rows; columns ] @ values)); Array.concat parts ]

/// <summary>The flags of a lookup: most see every glyph, some skip marks, ligatures or a set of marks.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>The flags.</returns>
let private flags (rnd: Random) = [| 0; 0; 0; 0; 1; 8; 8; 4; 9; 0x10; 0x100 |][rnd.Next 11]

/// <summary>A random table: lookups of the features a line has, contexts among them, which apply lookups of the table that no feature names.</summary>
/// <param name="rnd">The random source.</param>
/// <param name="simple">Makes the type and the subtable of a lookup that is not a context.</param>
/// <param name="contexts">The types of the context and the chaining context lookups.</param>
/// <param name="tags">The features.</param>
/// <param name="first">The feature of the first lookup.</param>
/// <returns>The table.</returns>
let private randomTable (rnd: Random) (simple: Random -> struct (int * byte array)) (contexts: struct (int * int)) (tags: string array) first =
    let nested = 3
    let top = rnd.Next(1, 4)
    let plain tag = let struct (kind, bytes) = simple rnd in tag, lookupBytes kind (flags rnd) [ bytes ] false (rnd.Next 2)
    let struct (contextKind, chainKind) = contexts
    let contextual tag index =
        let others = List.init (nested + top) id |> List.filter (fun other -> other <> nested + index)
        let chained = rnd.Next 3 > 0
        tag, lookupBytes (match chained with | true -> chainKind | false -> contextKind) (flags rnd) [ context rnd chained others ] false (rnd.Next 2)
    let own index =
        let tag = match index with | 0 -> first | _ -> tags[rnd.Next tags.Length]
        match index > 0 && rnd.Next 5 < 2 with
        | true -> contextual tag index
        | false -> plain tag
    layoutTable (List.init nested (fun _ -> plain "zzzz") @ List.init top own)

/// <summary>A substitution that is not a context.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>Its lookup type and its subtable.</returns>
let private substitution (rnd: Random) =
    match rnd.Next 8 with
    | 0 | 1 | 2 | 3 -> struct (1, single rnd)
    | 4 -> struct (2, multiple rnd)
    | 5 | 6 -> struct (4, ligature rnd)
    | _ -> struct (8, reverse rnd)

/// <summary>A positioning that is not a context.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>Its lookup type and its subtable.</returns>
let private positioning (rnd: Random) =
    let glyphs = someGlyphs rnd 6
    match rnd.Next 7 with
    | 0 | 1 | 2 -> struct (2, pair rnd)
    | 3 | 4 -> struct (3, cursiveSubtable rnd false glyphs)
    | 5 -> struct (4, markSubtable rnd 4 false glyphs)
    | _ -> struct (6, markSubtable rnd 6 false glyphs)

/// <summary>The glyph classes of a font: the marks are marks and the letters bases most of the time, the other glyphs anything.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>The table.</returns>
let private classesTable (rnd: Random) =
    let classOf glyph =
        match glyph with
        | 7 | 8 | 12 -> match rnd.Next 12 with | 0 -> 1 | _ -> 3
        | _ when glyph < 14 -> match rnd.Next 40 with | 0 -> 3 | 1 -> 0 | _ -> 1
        | _ -> [| 1; 1; 1; 1; 1; 1; 2; 3; 3; 0 |][rnd.Next 10]
    let classes = classDef (List.init (GlyphCount - 1) (fun index -> index + 1, classOf (index + 1)) |> List.filter (fun (_, klass) -> klass > 0))
    let attached = classDef [ 7, 1; 8, 2 ]
    let sets = [ coverage [ 7 ]; coverage [ 8; 12 ] ]
    let setOffsets = placed 12 sets
    let markSets = Array.concat [ u16 1; u16 2; Array.concat (List.map u32 setOffsets); Array.concat sets ]
    let offsets = placed 14 [ classes; attached; markSets ]
    Array.concat [ u32 0x00010002; u16 offsets[0]; u16 0; u16 0; u16 offsets[1]; u16 offsets[2]; classes; attached; markSets ]

/// <summary>The tables of a font besides its layout: an advance of its own for each glyph, no outlines.</summary>
/// <returns>The tags and bytes.</returns>
let private basics () =
    let head = Array.concat [ u32 0x00010000; u32 0; u32 0; u32 0x5F0F3CF5; u16 0; u16 1000; Array.zeroCreate 24; u16 0; u16 8; u16 2; u16 0; u16 0 ]
    let maxp = Array.concat [ u32 0x00005000; u16 GlyphCount ]
    let hhea = Array.concat [ u32 0x00010000; u16 800; u16 0xFF38; u16 0; u16 900; Array.zeroCreate 20; u16 0; u16 GlyphCount ]
    let hmtx = Array.concat (List.init GlyphCount (fun glyph -> Array.concat [ u16 (400 + 13 * glyph); u16 0 ]))
    let groups = mapped |> List.map (fun (codepoint, glyph) -> Array.concat [ u32 codepoint; u32 codepoint; u32 glyph ])
    let subtable = Array.concat [ u16 12; u16 0; u32 (16 + 12 * groups.Length); u32 0; u32 groups.Length; Array.concat groups ]
    let cmap = Array.concat [ u16 0; u16 1; u16 3; u16 10; u32 12; subtable ]
    [ "cmap", cmap; "head", head; "hhea", hhea; "hmtx", hmtx; "maxp", maxp ]

/// <summary>A whole font from a seed. Its first substitution is of a joining form, without which HarfBuzz would make the forms from the presentation
/// characters.</summary>
/// <param name="rnd">The random source.</param>
/// <returns>The file's bytes.</returns>
let private syntheticFont (rnd: Random) =
    let form = match rnd.Next 2 with | 0 -> "isol" | _ -> "fina"
    let gsub = randomTable rnd substitution (struct (5, 6)) [| "ccmp"; "isol"; "fina"; "medi"; "init"; "rlig"; "calt"; "liga"; "mset" |] form
    let gpos = randomTable rnd positioning (struct (7, 8)) [| "kern"; "curs"; "mark"; "mkmk"; "dist" |] "kern"
    sfnt (basics () @ [ "GDEF", classesTable rnd; "GPOS", gpos; "GSUB", gsub ] |> List.sortBy fst)

/// <summary>A multiple substitution of one glyph.</summary>
/// <param name="glyph">The glyph.</param>
/// <param name="sequence">What replaces it.</param>
/// <returns>The lookup.</returns>
let private replaced glyph (sequence: int list) =
    let parts = [ coverage [ glyph ]; Array.concat (List.map u16 (sequence.Length :: sequence)) ]
    lookupBytes 2 0 [ withParts [] parts |> fun bytes -> Array.concat [ u16 1; u16 8; u16 1; u16 (8 + parts.Head.Length); Array.skip 4 bytes ] ] false 0

/// <summary>A mark-to-base lookup that attaches one glyph to another, both with one anchor.</summary>
/// <param name="attached">The glyph that is attached.</param>
/// <param name="target">The glyph it is attached to.</param>
/// <returns>The lookup.</returns>
let private attaches attached target =
    let anchor = Array.concat (List.map u16 [ 1; 120; 340 ])
    let marks, bases = Array.concat [ Array.concat (List.map u16 [ 1; 0; 6 ]); anchor ], Array.concat [ Array.concat (List.map u16 [ 1; 4 ]); anchor ]
    let parts = [ coverage [ attached ]; coverage [ target ]; marks; bases ]
    let offsets = placed 12 parts
    lookupBytes 4 0 [ Array.concat [ Array.concat (List.map u16 [ 1; offsets[0]; offsets[1]; 1; offsets[2]; offsets[3] ]); Array.concat parts ] ] false 0

/// <summary>A font in which dal becomes other glyphs and one of those is attached to an alef before it, though the font calls it a base. Its first lookup skips
/// ligatures, which glyph 16 is.</summary>
/// <param name="steps">The substitutions of dal, in order: a glyph and what replaces it.</param>
/// <returns>The file's bytes.</returns>
let private attachingFont (steps: (int * int list) list) =
    let classes = classDef [ for glyph in 1 .. GlyphCount - 1 -> glyph, (match glyph with | 7 | 8 | 12 -> 3 | 16 -> 2 | _ -> 1) ]
    let gdef = Array.concat [ u32 0x00010000; u16 12; u16 0; u16 0; u16 0; classes ]
    let gsub = layoutTable (("isol", lookupBytes 1 4 [ Array.concat (List.map u16 [ 2; 8; 1; 5 ] @ [ coverage [ 5 ] ]) ] false 0) :: List.map (fun (glyph, sequence) -> "calt", replaced glyph sequence) steps)
    sfnt (basics () @ [ "GDEF", gdef; "GPOS", layoutTable [ "mark", attaches 14 1 ]; "GSUB", gsub ] |> List.sortBy fst)

/// <summary>What one font showed: the failure is empty when HarfBuzz agreed, and the counts are zero when the proof refuses the font.</summary>
[<Struct>]
type private Shown = { Served: bool; Boundaries: int; Reused: int; Failure: string }

/// <summary>Checks one random font: its proved boundaries, then the lines the reuse puts together, against HarfBuzz.</summary>
/// <param name="folder">Where the font is written, for HarfBuzz to read. It stays there when HarfBuzz disagrees.</param>
/// <param name="seed">The font's seed.</param>
/// <returns>What it showed.</returns>
let private checkSeed folder seed =
    let rnd = Random (seed: int)
    let path = Path.Combine(folder, $"unit-{seed}.ttf")
    File.WriteAllBytes(path, syntheticFont rnd)
    let font = { Name = $"random font {seed}"; Path = path }
    let lines = Array.init LinesPerFont (fun _ -> Array.init (rnd.Next(2, 12)) (fun _ -> uint32 alphabet[rnd.Next alphabet.Length]))
    try
        match checkFont font lines with
        | ValueNone ->
            File.Delete path
            { Served = false; Boundaries = 0; Reused = 0; Failure = "" }
        | ValueSome boundaries ->
            let reused = UnitReuseDiff.checkTexts font lines
            File.Delete path
            { Served = true; Boundaries = boundaries; Reused = reused; Failure = "" }
    with :? AssertException as failure -> { Served = true; Boundaries = 0; Reused = 0; Failure = failure.Message }

/// <summary>Fonts in which a letter's glyph is attached across the letter's own start, each once missed by the proof or too rare for the random fonts.</summary>
let private attachingFonts =
    [ "a letter the font calls a base and attaches as a mark", [ 3, [ 14 ] ]
      "a letter that starts with an attached glyph before its base", [ 3, [ 14; 15 ] ]
      "a letter whose first glyph, one that some lookup skips, is deleted and leaves an attached one the first", [ 3, [ 16; 14; 15 ]; 16, [] ] ]

/// <summary>The differential on random fonts: lookups of every type the proof reads, nested ones among them, over a few Arabic letters, so that a rule of the
/// proof no real font needs is needed here.</summary>
/// <returns>The tests.</returns>
let tests () =
    let folder = Path.Combine(RepositoryPaths.root (), "artifacts", "unit-synthetic")
    Directory.CreateDirectory folder |> ignore
    testList "Arabic unit synthetic" [
        for index, (what, steps) in List.indexed attachingFonts do
            testCase $"no boundary before {what}" (fun () ->
                let path = Path.Combine(folder, $"attaching-{index}.ttf")
                File.WriteAllBytes(path, attachingFont steps)
                let font = { Name = what; Path = path }
                let alef, dal = 0x627u, 0x62Fu
                Expect.notEqual (offsetsOf font [| alef; dal |]) (Array.append (offsetsOf font [| dal |]) (offsetsOf font [| alef |])) "HarfBuzz attaches across the letters"
                Expect.equal (checkFont font [ [| alef; dal |] ]) (ValueSome 0) "and the proof does not part them"
                Expect.equal (checkFont font [ [| alef; alef |] ]) (ValueSome 1) "but does part two alefs")
        testCase "HarfBuzz agrees with every proved boundary and every line put together from units on random fonts" (fun () ->
            let shown = Array.init fontCount id |> Array.Parallel.map (checkSeed folder)
            let served = shown |> Array.filter _.Served |> Array.length
            let boundaries = Array.sumBy _.Boundaries shown
            Console.WriteLine $"Arabic unit synthetic: {boundaries} boundaries and {Array.sumBy _.Reused shown} lines of {served} of {fontCount} random fonts agree with HarfBuzz."
            let failures = shown |> Array.map _.Failure |> Array.filter (fun failure -> failure <> "")
            let listed = failures |> Array.truncate 5 |> String.concat "\n"
            Expect.isTrue (Array.isEmpty failures) $"{failures.Length} fonts differ, the first of them:\n{listed}"
            Expect.isGreaterThan boundaries (fontCount * 5) "the proof finds boundaries to check")
    ]
