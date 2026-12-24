module Farfbuzz.Diff.ComplexShapers.UnitSynthDiff

open System
open System.IO
open System.Text
open Expecto
open Farfbuzz
open Farfbuzz.Harness
open Farfbuzz.Diff.GposAttachSynthDiff
open Farfbuzz.Diff.ComplexShapers.UnitProofDiff
open Farfbuzz.Diff.ComplexShapers.EasternWritings

/// <summary>The random fonts, unless <c>UNIT_SYNTH_FONTS</c> asks for more.</summary>
let private fontCount =
    match Environment.GetEnvironmentVariable "UNIT_SYNTH_FONTS" with
    | null | "" -> 1500
    | text -> int text

/// <summary>The number of the first random font, for a hunt that goes on where another ended: <c>UNIT_SYNTH_FROM</c>.</summary>
let private firstFont =
    match Environment.GetEnvironmentVariable "UNIT_SYNTH_FROM" with
    | null | "" -> 0
    | text -> int text

/// <summary>Random fonts beyond the usual ones that the proof was once wrong about: a pair with a second value before a glyph its lookup skips, which HarfBuzz flags all
/// the same, and a lookup applied by another one at a glyph it skips itself.</summary>
let private foundFonts = [| 4443; 11439 |]

/// <summary>The random lines of each font.</summary>
[<Literal>]
let private LinesPerFont = 60

/// <summary>One line in so many is long, for what depends on how many glyphs a lookup has added or taken away before.</summary>
[<Literal>]
let private LinesPerLong = 12

/// <summary>The characters no short line has. Only the short lines are held against their pieces as HarfBuzz shapes them: in a long line the rules of one lookup can add so many glyphs
/// before a range of flags that HarfBuzz sets none of it, which it does for the piece by itself, and which the reuse must see.</summary>
[<Literal>]
let private ShortLine = 12

/// <summary>The glyphs of a font: the characters' own, then as many again for their forms, their ligatures and what they become.</summary>
[<Literal>]
let private GlyphCount = 30

/// <summary>What the random fonts of a writing are made of.</summary>
type private Alphabet =
    { Mapped: (int * int) list  // the characters with their glyphs, of which 7, 8 and 12 are those of marks
      Drawn: int array  // what the lines are drawn from, a character as often as it is listed
      Substitutions: string array  // the features of the substitutions
      FirstSubstitutions: string list  // those of which the first substitution has one
      ScriptTag: string }

/// <summary>The characters of an Arabic font with their glyphs: letters that join on both sides, letters that join on their right, hamza, which joins on neither, vowel
/// marks, a madda and the alef it composes with, tatweel and space. The first substitution is of a joining form, without which HarfBuzz would make the forms
/// from the presentation characters.</summary>
let private arabicAlphabet =
    { Mapped = [ 0x20, 10; 0x621, 11; 0x622, 13; 0x627, 1; 0x628, 2; 0x62F, 3; 0x633, 5; 0x640, 9; 0x644, 6; 0x648, 4; 0x64E, 7; 0x651, 8; 0x653, 12 ]
      Drawn = [| 0x627; 0x627; 0x627; 0x628; 0x628; 0x62F; 0x62F; 0x62F; 0x633; 0x644; 0x648; 0x648; 0x621; 0x622; 0x64E; 0x651; 0x653; 0x640; 0x20; 0x200C; 0x200D |]
      Substitutions = [| "ccmp"; "isol"; "fina"; "medi"; "init"; "rlig"; "calt"; "liga"; "mset" |]
      FirstSubstitutions = [ "isol"; "fina" ]
      ScriptTag = "DFLT" }

/// <summary>The characters of a Thai font with their glyphs: consonants, a vowel written before them and two after, the sara am with the nikhahit and the sara aa it
/// is split into, a vowel above, a tone mark and space. The script is Thai's own, without which HarfBuzz would pick private-use characters.</summary>
let private thaiAlphabet =
    { Mapped = [ 0x20, 10; 0x0E01, 1; 0x0E02, 2; 0x0E04, 3; 0x0E19, 6; 0x0E1B, 5; 0x0E30, 11; 0x0E32, 9; 0x0E33, 13; 0x0E34, 12; 0x0E40, 4; 0x0E48, 8; 0x0E4D, 7 ]
      Drawn = [| 0x0E01; 0x0E01; 0x0E02; 0x0E04; 0x0E04; 0x0E19; 0x0E1B; 0x0E1B; 0x0E30; 0x0E32; 0x0E33; 0x0E33; 0x0E33; 0x0E40; 0x0E34; 0x0E38; 0x0E48; 0x0E48; 0x0E4D; 0x20; 0x200B; 0x200D |]
      Substitutions = [| "ccmp"; "locl"; "rlig"; "calt"; "clig"; "liga" |]
      FirstSubstitutions = [ "ccmp" ]
      ScriptTag = "thai" }

/// <summary>The features every shaper applies to a whole line.</summary>
let private commonFeatures = [| "ccmp"; "locl"; "rlig"; "calt"; "clig"; "liga" |]

/// <summary>The characters of a font of a syllabic writing. Of the glyphs, 1, 2, 3, 5 and 6 are letters, 3 the one with a form of its own in a cluster where the
/// writing has one, 4 a vowel written before its letter or another letter, 7, 8 and 12 marks, 7 the one that stacks where there is one, 9 a vowel after its
/// letter, 11 a sign and 13 the dotted circle.</summary>
/// <param name="tag">The script's tag in the layout tables.</param>
/// <param name="letters">The characters of the glyphs 1, 2, 3, 5 and 6.</param>
/// <param name="others">Those of the glyphs 4, 7, 8, 9, 11 and 12.</param>
/// <param name="features">The features of the shaper beside the common ones.</param>
/// <returns>The alphabet.</returns>
let private syllabicAlphabet tag (letters: int list) (others: int list) (features: string array) =
    let mapped = List.zip letters [ 1; 2; 3; 5; 6 ] @ List.zip others [ 4; 7; 8; 9; 11; 12 ] @ [ 0x20, 10; 0x25CC, 13 ]
    let marks = [ others[1]; others[1]; others[2]; others[5] ]
    { Mapped = List.sortBy fst mapped
      Drawn = Array.ofList (letters @ letters @ others @ marks @ marks @ [ letters[2]; 0x20; 0x25CC; 0x200C; 0x200D ])
      Substitutions = Array.append commonFeatures features
      FirstSubstitutions = [ "ccmp"; "calt" ]
      ScriptTag = tag }

/// <summary>The features of the Indic shaper.</summary>
let private indicFeatures = [| "nukt"; "akhn"; "rphf"; "rkrf"; "blwf"; "half"; "pstf"; "vatu"; "cjct"; "init"; "pres"; "abvs"; "blws"; "psts"; "haln" |]

/// <summary>The features of the Universal Shaping Engine but those of the places in a word.</summary>
let private universalFeatures = [| "nukt"; "akhn"; "rphf"; "pref"; "rkrf"; "abvf"; "blwf"; "half"; "pstf"; "vatu"; "cjct"; "abvs"; "blws"; "haln"; "pres"; "psts" |]

/// <summary>What the random fonts of the syllabic writings are made of: one writing for each shaper, and for the Universal Shaping Engine one that stacks, one that does
/// not and one whose letters join.</summary>
let private syllabicAlphabets =
    dict
        [ Scripts.Devanagari, syllabicAlphabet "dev2" [ 0x0915; 0x0924; 0x0930; 0x092F; 0x0938 ] [ 0x093F; 0x094D; 0x0902; 0x093E; 0x0964; 0x0941 ] indicFeatures
          Scripts.Bengali, syllabicAlphabet "bng2" [ 0x0995; 0x09A4; 0x09B0; 0x09AF; 0x09B8 ] [ 0x09BF; 0x09CD; 0x0981; 0x09BE; 0x0964; 0x09C1 ] indicFeatures
          Scripts.Khmer, syllabicAlphabet "khmr" [ 0x1780; 0x1781; 0x179A; 0x179F; 0x179B ] [ 0x17C1; 0x17D2; 0x17C6; 0x17B6; 0x17D4; 0x17BB ] [| "pref"; "blwf"; "abvf"; "pstf"; "cfar"; "pres"; "abvs"; "blws"; "psts" |]
          Scripts.Myanmar, syllabicAlphabet "mym2" [ 0x1000; 0x1001; 0x1004; 0x103C; 0x101E ] [ 0x1031; 0x1039; 0x103A; 0x102C; 0x104B; 0x102F ] [| "rphf"; "pref"; "blwf"; "pstf"; "pres"; "abvs"; "blws"; "psts" |]
          Scripts.Javanese, syllabicAlphabet "java" [ 0xA98F; 0xA992; 0xA9AB; 0xA9A0; 0xA9B1 ] [ 0xA9BA; 0xA9C0; 0xA981; 0xA9B4; 0xA9C8; 0xA9B8 ] universalFeatures
          Scripts.Tibetan, syllabicAlphabet "tibt" [ 0x0F40; 0x0F42; 0x0F51; 0x0F62; 0x0F66 ] [ 0x0F51 + 1; 0x0F90; 0x0F72; 0x0F40 + 4; 0x0F0B; 0x0F74 ] universalFeatures
          Scripts.Mongolian, syllabicAlphabet "mong" [ 0x1820; 0x1822; 0x1828; 0x182A; 0x182C ] [ 0x1821; 0x18A9; 0x1885; 0x180A; 0x1802; 0x1886 ] (Array.append universalFeatures [| "isol"; "init"; "medi"; "fina" |])
          Scripts.Lao, syllabicAlphabet "lao " [ 0x0E81; 0x0E82; 0x0E84; 0x0E9B; 0x0E99 ] [ 0x0EC0; 0x0ECD; 0x0EC8; 0x0EB2; 0x0EB0; 0x0EB4 ] [||]
          Scripts.Thaana, syllabicAlphabet "thaa" [ 0x0780; 0x0781; 0x0783; 0x0787; 0x078A ] [ 0x0782; 0x07A6; 0x07AA; 0x0784; 0x060C; 0x07B0 ] [||] ]

/// <summary>What the random fonts of a writing are made of.</summary>
/// <param name="writing">The writing.</param>
/// <returns>The alphabet.</returns>
let private alphabetOf (writing: Writing) =
    match writing.Script with
    | Scripts.Thai -> thaiAlphabet
    | Scripts.Arabic -> arabicAlphabet
    | script -> syllabicAlphabets[script]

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
/// <param name="scriptTag">The table's script.</param>
/// <param name="tags">The features.</param>
/// <param name="first">The feature of the first lookup.</param>
/// <returns>The table.</returns>
let private randomTable (rnd: Random) (simple: Random -> struct (int * byte array)) (contexts: struct (int * int)) scriptTag (tags: string array) first =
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
    scriptTable scriptTag (List.init nested (fun _ -> plain "zzzz") @ List.init top own)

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
/// <param name="mapped">The characters with their glyphs, in order.</param>
/// <returns>The tags and bytes.</returns>
let private basics (mapped: (int * int) list) =
    let head = Array.concat [ u32 0x00010000; u32 0; u32 0; u32 0x5F0F3CF5; u16 0; u16 1000; Array.zeroCreate 24; u16 0; u16 8; u16 2; u16 0; u16 0 ]
    let maxp = Array.concat [ u32 0x00005000; u16 GlyphCount ]
    let hhea = Array.concat [ u32 0x00010000; u16 800; u16 0xFF38; u16 0; u16 900; Array.zeroCreate 20; u16 0; u16 GlyphCount ]
    let hmtx = Array.concat (List.init GlyphCount (fun glyph -> Array.concat [ u16 (400 + 13 * glyph); u16 0 ]))
    let groups = mapped |> List.map (fun (codepoint, glyph) -> Array.concat [ u32 codepoint; u32 codepoint; u32 glyph ])
    let subtable = Array.concat [ u16 12; u16 0; u32 (16 + 12 * groups.Length); u32 0; u32 groups.Length; Array.concat groups ]
    let cmap = Array.concat [ u16 0; u16 1; u16 3; u16 10; u32 12; subtable ]
    [ "cmap", cmap; "head", head; "hhea", hhea; "hmtx", hmtx; "maxp", maxp ]

/// <summary>A whole font from a seed.</summary>
/// <param name="alphabet">What it is made of.</param>
/// <param name="rnd">The random source.</param>
/// <returns>The file's bytes.</returns>
let private syntheticFont (alphabet: Alphabet) (rnd: Random) =
    let first = alphabet.FirstSubstitutions[rnd.Next alphabet.FirstSubstitutions.Length]
    let gsub = randomTable rnd substitution (struct (5, 6)) alphabet.ScriptTag alphabet.Substitutions first
    let gpos = randomTable rnd positioning (struct (7, 8)) alphabet.ScriptTag [| "kern"; "curs"; "mark"; "mkmk"; "dist" |] "kern"
    sfnt (basics alphabet.Mapped @ [ "GDEF", classesTable rnd; "GPOS", gpos; "GSUB", gsub ] |> List.sortBy fst)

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

/// <summary>A font in which the letter of glyph 3 becomes other glyphs and one of those is attached to the letter of glyph 1 before it, though the font calls it a
/// base. Its first lookup skips ligatures, which glyph 16 is.</summary>
/// <param name="alphabet">What it is made of.</param>
/// <param name="steps">The substitutions of the letter, in order: a glyph and what replaces it.</param>
/// <returns>The file's bytes.</returns>
let private attachingFont (alphabet: Alphabet) (steps: (int * int list) list) =
    let classes = classDef [ for glyph in 1 .. GlyphCount - 1 -> glyph, (match glyph with | 7 | 8 | 12 -> 3 | 16 -> 2 | _ -> 1) ]
    let gdef = Array.concat [ u32 0x00010000; u16 12; u16 0; u16 0; u16 0; classes ]
    let gsub = scriptTable alphabet.ScriptTag ((alphabet.FirstSubstitutions.Head, lookupBytes 1 4 [ Array.concat (List.map u16 [ 2; 8; 1; 5 ] @ [ coverage [ 5 ] ]) ] false 0) :: List.map (fun (glyph, sequence) -> "calt", replaced glyph sequence) steps)
    sfnt (basics alphabet.Mapped @ [ "GDEF", gdef; "GPOS", scriptTable alphabet.ScriptTag [ "mark", attaches 14 1 ]; "GSUB", gsub ] |> List.sortBy fst)

/// <summary>What one font showed: the failure is empty when HarfBuzz agreed, and the counts are zero when the proof refuses the font.</summary>
[<Struct>]
type private Shown = { Served: bool; Boundaries: int; Reused: int; Failure: string }

/// <summary>Checks one random font: its proved boundaries, then the lines the reuse puts together, against HarfBuzz.</summary>
/// <param name="writing">The writing.</param>
/// <param name="folder">Where the font is written, for HarfBuzz to read. It stays there when HarfBuzz disagrees.</param>
/// <param name="seed">The font's seed.</param>
/// <returns>What it showed.</returns>
let private checkSeed (writing: Writing) folder seed =
    let alphabet = alphabetOf writing
    let rnd = Random (seed: int)
    let path = Path.Combine(folder, $"unit-{writing.Tag}-{seed}.ttf")
    File.WriteAllBytes(path, syntheticFont alphabet rnd)
    let font = { Name = $"random font {seed}"; Path = path; Writing = writing }
    let lengthOf line = match line % LinesPerLong with | 0 -> rnd.Next(30, 700) | _ -> rnd.Next(2, ShortLine)
    let lines = Array.init LinesPerFont (fun line -> Array.init (lengthOf line) (fun _ -> uint32 alphabet.Drawn[rnd.Next alphabet.Drawn.Length]))
    try
        let short = lines |> Array.filter (fun line -> line.Length < ShortLine)
        let boundaries = match syllabicAlphabets.ContainsKey writing.Script with | true -> ValueSome 0 | false -> checkFont font short
        match boundaries |> ValueOption.bind (fun _ -> UnitReuseDiff.tryTexts font lines) with
        | ValueNone ->
            File.Delete path
            { Served = false; Boundaries = 0; Reused = 0; Failure = "" }
        | ValueSome reused ->
            File.Delete path
            { Served = true; Boundaries = ValueOption.get boundaries; Reused = reused; Failure = "" }
    with :? AssertException as failure -> { Served = true; Boundaries = 0; Reused = 0; Failure = failure.Message }

/// <summary>Fonts in which a letter's glyph is attached across the letter's own start, each once missed by the proof or too rare for the random fonts.</summary>
let private attachingFonts =
    [ "a letter the font calls a base and attaches as a mark", [ 3, [ 14 ] ]
      "a letter that starts with an attached glyph before its base", [ 3, [ 14; 15 ] ]
      "a letter whose first glyph, one that some lookup skips, is deleted and leaves an attached one the first", [ 3, [ 16; 14; 15 ]; 16, [] ] ]

/// <summary>Checks the random fonts of a writing side by side, prints what was covered and expects HarfBuzz to agree with every one.</summary>
/// <param name="writing">The writing.</param>
/// <param name="folder">Where the fonts are written.</param>
/// <returns>What each font showed.</returns>
let private checkSeeds (writing: Writing) folder =
    let numbers = Array.append (Array.init fontCount ((+) firstFont)) foundFonts |> Array.distinct
    let shown = numbers |> Array.Parallel.map (checkSeed writing folder)
    let served = shown |> Array.filter _.Served |> Array.length
    let proved = match Array.sumBy _.Boundaries shown with | 0 -> "" | boundaries -> $"{boundaries} boundaries and "
    Console.WriteLine $"{writing.Title} unit synthetic: {proved}{Array.sumBy _.Reused shown} lines of {served} of {numbers.Length} random fonts agree with HarfBuzz."
    let failures = shown |> Array.map _.Failure |> Array.filter (fun failure -> failure <> "")
    let listed = failures |> Array.truncate 5 |> String.concat "\n"
    Expect.isTrue (Array.isEmpty failures) $"{failures.Length} fonts differ, the first of them:\n{listed}"
    shown

/// <summary>The differential for the random fonts of one writing.</summary>
/// <param name="writing">The writing.</param>
/// <returns>The tests.</returns>
let private testsOf (writing: Writing) =
    let folder = Path.Combine(RepositoryPaths.root (), "artifacts", "unit-synthetic")
    Directory.CreateDirectory folder |> ignore
    let alphabet = alphabetOf writing
    let letterOf glyph = alphabet.Mapped |> List.find (fun (_, own) -> own = glyph) |> fst |> uint32
    testList $"{writing.Title} unit synthetic" [
        for index, (what, steps) in List.indexed attachingFonts do
            testCase $"no boundary before {what}" (fun () ->
                let path = Path.Combine(folder, $"attaching-{writing.Tag}-{index}.ttf")
                File.WriteAllBytes(path, attachingFont alphabet steps)
                let font = { Name = what; Path = path; Writing = writing }
                let target, attached = letterOf 1, letterOf 3
                Expect.notEqual (offsetsOf font [| target; attached |]) (inLineOrder writing [| offsetsOf font [| target |]; offsetsOf font [| attached |] |]) "HarfBuzz attaches across the letters"
                Expect.equal (checkFont font [ [| target; attached |] ]) (ValueSome 0) "and the proof does not part them"
                Expect.equal (checkFont font [ [| target; target |] ]) (ValueSome 1) "but does part two that attach nothing")
        testCase "HarfBuzz agrees with every proved boundary and every line put together from units on random fonts" (fun () ->
            Expect.isGreaterThan (checkSeeds writing folder |> Array.sumBy _.Boundaries) (fontCount * 5) "the proof finds boundaries to check")
    ]

/// <summary>The differential for the random fonts of one syllabic writing.</summary>
/// <param name="eastern">The writing.</param>
/// <returns>The tests.</returns>
let private easternTestsOf (eastern: EasternWriting) =
    let writing = eastern.Writing
    let folder = Path.Combine(RepositoryPaths.root (), "artifacts", "unit-synthetic")
    Directory.CreateDirectory folder |> ignore
    testCase $"{writing.Title} unit synthetic: HarfBuzz agrees with every line put together from units on random fonts" (fun () ->
        Expect.isGreaterThan (checkSeeds writing folder |> Array.sumBy _.Reused) (fontCount * 5) "the reuse shapes lines")

/// <summary>The differential on random fonts: lookups of every type the proof reads, nested ones among them, over a few letters, so that a rule of the proof no
/// real font needs is needed here.</summary>
/// <returns>The tests.</returns>
let tests () =
    let syllabic = eastern |> List.filter (fun eastern -> syllabicAlphabets.ContainsKey eastern.Writing.Script) |> List.map easternTestsOf
    testList "unit synthetic" (testsOf arabic :: testsOf thai :: syllabic)
