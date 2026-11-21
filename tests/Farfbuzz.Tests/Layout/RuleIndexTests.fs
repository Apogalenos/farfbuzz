module Farfbuzz.Tests.Layout.RuleIndexTests

open System
open System.Collections.Generic
open System.Collections.Immutable
open Expecto
open Farfbuzz
open Farfbuzz.Harness
open Farfbuzz.Tests

/// <summary>The seed of the random cases.</summary>
[<Literal>]
let private Seed = 20261222

/// <summary>What a rule asks of the glyphs around the current one, as the glyphs that satisfy each place.</summary>
type private Wanted =
    { Before: uint32 array array // nearest first
      Current: uint32 array
      After: uint32 array array }

/// <summary>The properties of a random glyph: mostly a base, else a mark of an attachment class, a ligature or no class, sometimes default
/// ignorable, a joiner or hidden, in one of a few syllables.</summary>
/// <param name="rnd">The random generator.</param>
let private randomProps (rnd: Random) =
    let klass =
        match rnd.Next 12 with
        | 0 | 1 -> GlyphPropsBits.Mark ||| (uint16 (rnd.Next 4) <<< 8)
        | 2 -> GlyphPropsBits.Ligature
        | 3 -> 0us
        | _ -> GlyphPropsBits.Base
    let format = (UnicodeProps.setGeneralCategory GeneralCategory.Format Unchecked.defaultof<GlyphProps>).UnicodeProps
    let unicode =
        match rnd.Next 40 with
        | 0 -> UnicodeProps.Ignorable
        | 1 -> UnicodeProps.Ignorable ||| UnicodeProps.Hidden
        | 2 -> UnicodeProps.Ignorable ||| UnicodeProps.CfZwj ||| format
        | 3 -> UnicodeProps.Ignorable ||| UnicodeProps.CfZwnj ||| format
        | _ -> 0us
    { Unchecked.defaultof<GlyphProps> with GlyphClass = klass; UnicodeProps = unicode; Syllable = byte (match rnd.Next 8 with | 0 -> 1 | 1 -> 2 | _ -> 0) }

/// <summary>A run around a glyph that mostly satisfies a rule: some glyphs are replaced, some are added, and the end is sometimes cut off.</summary>
/// <param name="rnd">The random generator.</param>
/// <param name="glyphCount">The number of glyphs to draw a stray glyph from.</param>
/// <param name="wanted">What the rule asks.</param>
/// <returns>The infos and properties before the current glyph, and those from it on.</returns>
let private runFor (rnd: Random) glyphCount (wanted: Wanted) =
    let stray () = uint32 (rnd.Next glyphCount)
    let pick (glyphs: uint32 array) = match glyphs.Length = 0 || rnd.Next 20 = 0 with | true -> stray () | false -> glyphs[rnd.Next glyphs.Length]
    let around (places: uint32 array array) =
        [| for glyphs in places do
             match rnd.Next 12 with
             | 0 -> yield stray ()
             | _ -> ()
             yield pick glyphs
           for _ in 1 .. rnd.Next 3 do yield stray () |]
    let info index codepoint = { Codepoint = codepoint; Mask = (match rnd.Next 30 with | 0 -> 2u | 1 -> 0u | _ -> 3u); Cluster = uint32 index; Var1 = 0u; Var2 = 0u }
    let before = around wanted.Before |> Array.rev
    let after = around wanted.After
    let kept = match rnd.Next 5 with | 0 -> rnd.Next (after.Length + 1) | _ -> after.Length
    let from = Array.append [| pick wanted.Current |] (Array.truncate kept after)
    let propsOf (glyphs: uint32 array) = glyphs |> Array.map (fun _ -> randomProps rnd)
    struct (Array.mapi info before, propsOf before, Array.mapi info from, propsOf from)

/// <summary>Checks that a context outcome is that of the plain match in every field but the ranges the failed rules owe, which the match
/// through the index leaves out.</summary>
/// <param name="what">What was matched.</param>
/// <param name="expected">The outcome of the plain match.</param>
/// <param name="actual">The outcome through the index.</param>
let private expectSame (what: string) (expected: ContextOutcome) (actual: ContextOutcome) =
    Expect.equal actual.Matched expected.Matched $"{what}: matched"
    Expect.equal actual.InputCount expected.InputCount $"{what}: input count"
    Expect.equal actual.MatchEnd expected.MatchEnd $"{what}: match end"
    Expect.isTrue (actual.Records.Equals expected.Records || (actual.Records.IsEmpty && expected.Records.IsEmpty)) $"{what}: the records are those of the same rule"
    Expect.equal actual.StartIndex expected.StartIndex $"{what}: start index"
    Expect.equal actual.EndIndex expected.EndIndex $"{what}: end index"

/// <summary>The matchers of a random lookup.</summary>
/// <param name="rnd">The random generator.</param>
/// <param name="table">Zero for GSUB, one for GPOS.</param>
/// <param name="gdef">The GDEF.</param>
/// <param name="props">The properties of the font's own lookup.</param>
/// <param name="syllable">The syllable of the current glyph.</param>
/// <returns>The input and the context matcher.</returns>
let private matchers (rnd: Random) table (gdef: Gdef) props syllable =
    let lookupProps =
        match rnd.Next 5 with
        | 0 -> uint32 (rnd.Next 16)
        | 1 -> LookupFlag.UseMarkFilteringSet ||| (uint32 (rnd.Next(0, gdef.MarkGlyphSets.Length + 2)) <<< 16) ||| uint32 (rnd.Next 16)
        | 2 -> uint32 (rnd.Next 4) <<< 8
        | _ -> Gdef.sanitizeLookupProps gdef props
    let autoZwnj = rnd.Next 2 = 0
    let autoZwj = rnd.Next 2 = 0
    let perSyllable = rnd.Next 3 = 0
    struct (Matching.matcherFor table false lookupProps 1u autoZwnj autoZwj perSyllable syllable, Matching.matcherFor table true lookupProps 1u autoZwnj autoZwj perSyllable syllable)

/// <summary>Matches a subtable at a run through its indexes and rule by rule, with and without the digests, and compares.</summary>
/// <param name="what">What is matched.</param>
/// <param name="matching">The match, of indexes, the digest switch, the input matcher, the context matcher and the positions.</param>
/// <param name="indexes">The indexes of the subtable.</param>
/// <param name="matcher">The input matcher.</param>
/// <param name="contextMatcher">The context matcher.</param>
/// <returns>Whether a rule matched.</returns>
let private agree what (matching: ImmutableArray<SetIndex> -> bool -> Matcher -> Matcher -> int array -> ContextOutcome) indexes matcher contextMatcher =
    let expectedPositions = Array.zeroCreate<int> 64
    let expected = matching ImmutableArray.Empty true matcher contextMatcher expectedPositions
    for digest in [ true; false ] do
        let positions = Array.zeroCreate<int> 64
        let actual = matching indexes digest matcher contextMatcher positions
        expectSame what expected actual
        match expected.Matched with
        | true -> Expect.sequenceEqual (Array.truncate expected.InputCount positions) (Array.truncate expected.InputCount expectedPositions) $"{what}: match positions"
        | false -> ()
    expected.Matched

/// <summary>The glyphs of each class.</summary>
/// <param name="glyphCount">The number of glyphs of the font.</param>
/// <param name="classes">The class definition.</param>
/// <returns>The glyphs of a class, empty for one without glyphs.</returns>
let private glyphsOfClass glyphCount classes =
    let groups = [| 0u .. uint32 glyphCount - 1u |] |> Array.groupBy (ClassDef.classOf classes) |> dict
    fun value -> match groups.TryGetValue value with | true, glyphs -> glyphs | _ -> [||]

/// <summary>Matches a chained subtable at random runs drawn from its rules.</summary>
/// <param name="rnd">The random generator.</param>
/// <param name="what">What is matched.</param>
/// <param name="cases">The number of runs.</param>
/// <param name="table">Zero for GSUB, one for GPOS.</param>
/// <param name="glyphCount">The number of glyphs of the font.</param>
/// <param name="gdef">The GDEF.</param>
/// <param name="props">The lookup's properties.</param>
/// <param name="rules">The subtable.</param>
/// <returns>The number of runs and of those a rule matched.</returns>
let private compareChain (rnd: Random) what cases table glyphCount gdef props (rules: ChainRules) =
    let indexes = RuleIndex.ofChain rules
    let single glyph = [| glyph |]
    let sets, before, current, input, ahead =
        match rules with
        | ChainGlyphRules (coverage, sets) ->
            let covered = (Coverage.glyphs coverage).AsSpan().ToArray()
            sets, single, (fun set -> single covered[set]), single, single
        | ChainClassRules (coverage, backtrack, input, lookahead, sets, _) ->
            let inputs = glyphsOfClass glyphCount input
            sets, glyphsOfClass glyphCount backtrack, (fun (set: int) -> inputs (uint32 set) |> Array.filter (fun glyph -> match Coverage.index coverage glyph with | CoverageHit.Covered _ -> true | CoverageHit.NotCovered -> false)), inputs, glyphsOfClass glyphCount lookahead
        | ChainCoverageRule _ -> ImmutableArray.Empty, single, (fun _ -> [||]), single, single
    let large = [| for set in 0 .. indexes.Length - 1 do match sets[set].Length > 8 with | true -> set | false -> () |]
    match large.Length with
    | 0 -> struct (0, 0)
    | _ ->
        let mutable matched = 0
        for number in 1 .. cases do
            let set = large[rnd.Next large.Length]
            let rule = sets[set][rnd.Next sets[set].Length]
            let wanted =
                { Before = rule.Backtrack.AsSpan().ToArray() |> Array.map before
                  Current = current set
                  After = Array.append (rule.ChainInput.AsSpan().ToArray() |> Array.map input) (rule.Lookahead.AsSpan().ToArray() |> Array.map ahead) }
            let struct (outInfos, outProps, infos, runProps) = runFor rnd glyphCount wanted
            let struct (matcher, contextMatcher) = matchers rnd table gdef props runProps[0].Syllable
            let matching indexes digest inputMatcher contextMatcher (positions: int array) =
                ContextApply.matchChain rules indexes digest gdef inputMatcher contextMatcher (ReadOnlySpan infos) (ReadOnlySpan runProps) (ReadOnlySpan outInfos) (ReadOnlySpan outProps) outInfos.Length 0 (Span positions)
                |> TailCalls.settle
            match agree $"{what}, set {set}, run {number}" matching indexes matcher contextMatcher with
            | true -> matched <- matched + 1
            | false -> ()
        struct (cases, matched)

/// <summary>Matches a context subtable at random runs drawn from its rules.</summary>
/// <param name="rnd">The random generator.</param>
/// <param name="what">What is matched.</param>
/// <param name="cases">The number of runs.</param>
/// <param name="table">Zero for GSUB, one for GPOS.</param>
/// <param name="glyphCount">The number of glyphs of the font.</param>
/// <param name="gdef">The GDEF.</param>
/// <param name="props">The lookup's properties.</param>
/// <param name="rules">The subtable.</param>
/// <returns>The number of runs and of those a rule matched.</returns>
let private compareContext (rnd: Random) what cases table glyphCount gdef props (rules: ContextRules) =
    let indexes = RuleIndex.ofContext rules
    let single glyph = [| glyph |]
    let sets, current, input =
        match rules with
        | GlyphRules (coverage, sets) ->
            let covered = (Coverage.glyphs coverage).AsSpan().ToArray()
            sets, (fun set -> single covered[set]), single
        | ClassRules (coverage, classes, sets, _) ->
            let inputs = glyphsOfClass glyphCount classes
            sets, (fun (set: int) -> inputs (uint32 set) |> Array.filter (fun glyph -> match Coverage.index coverage glyph with | CoverageHit.Covered _ -> true | CoverageHit.NotCovered -> false)), inputs
        | CoverageRule _ -> ImmutableArray.Empty, (fun _ -> [||]), single
    let large = [| for set in 0 .. indexes.Length - 1 do match sets[set].Length > 8 with | true -> set | false -> () |]
    match large.Length with
    | 0 -> struct (0, 0)
    | _ ->
        let mutable matched = 0
        for number in 1 .. cases do
            let set = large[rnd.Next large.Length]
            let rule = sets[set][rnd.Next sets[set].Length]
            let struct (outInfos, outProps, infos, runProps) = runFor rnd glyphCount { Before = [||]; Current = current set; After = rule.Input.AsSpan().ToArray() |> Array.map input }
            let struct (matcher, contextMatcher) = matchers rnd table gdef props runProps[0].Syllable
            let matching indexes digest inputMatcher contextMatcher (positions: int array) =
                ContextApply.matchContext rules indexes digest gdef inputMatcher contextMatcher (ReadOnlySpan infos) (ReadOnlySpan runProps) (ReadOnlySpan outInfos) (ReadOnlySpan outProps) outInfos.Length 0 (Span positions)
                |> TailCalls.settle
            match agree $"{what}, set {set}, run {number}" matching indexes matcher contextMatcher with
            | true -> matched <- matched + 1
            | false -> ()
        struct (cases, matched)

/// <summary>A random sequence of values from a small alphabet.</summary>
/// <param name="rnd">The random generator.</param>
/// <param name="longest">The greatest length.</param>
/// <returns>The values.</returns>
let private randomValues (rnd: Random) longest =
    Sealed.init (rnd.Next (longest + 1)) (fun _ -> uint32 (rnd.Next 6))

/// <summary>Records that tell the rules of a set apart.</summary>
/// <param name="rule">The rule.</param>
/// <returns>The records.</returns>
let private recordsOf rule =
    Sealed.init 1 (fun _ -> { SequenceIndex = 0; LookupListIndex = rule })

/// <summary>A random chained rule set of glyph or class values, with rules that ask for nothing and rules whose stored input count is zero.</summary>
/// <param name="rnd">The random generator.</param>
/// <returns>The rules.</returns>
let private randomChainRules (rnd: Random) =
    Sealed.init (rnd.Next(9, 200)) (fun rule ->
        let input = randomValues rnd (rnd.Next 7)
        { Backtrack = randomValues rnd (rnd.Next 4)
          ChainInputCount = (match input.Length, rnd.Next 2 with | 0, 0 -> 0 | length, _ -> length + 1)
          ChainInput = input
          Lookahead = randomValues rnd (rnd.Next 7)
          ChainRecords = recordsOf rule })

/// <summary>A random rule set without backtrack or lookahead.</summary>
/// <param name="rnd">The random generator.</param>
/// <returns>The rules.</returns>
let private randomRules (rnd: Random) =
    Sealed.init (rnd.Next(9, 200)) (fun rule ->
        let input = randomValues rnd (rnd.Next 7)
        { InputCount = (match input.Length, rnd.Next 2 with | 0, 0 -> 0 | length, _ -> length + 1)
          Input = input
          Records = recordsOf rule })

/// <summary>A class definition that gives a glyph its remainder by a number.</summary>
/// <param name="modulus">The number.</param>
/// <returns>The class definition.</returns>
let private remainders modulus =
    ClassDefArray (0u, Sealed.init 24 (fun glyph -> uint32 (glyph % modulus)))

/// <summary>The fonts whose layout tables hold large rule sets, with the least number of large sets each must have.</summary>
let private largeFonts =
    [ "perf/fonts/Gulzar-Regular.ttf", 500; "perf/fonts/NotoNastaliqUrdu-Regular.ttf", 80 ]

/// <summary>Reads a font of the upstream corpus.</summary>
/// <param name="path">The path.</param>
/// <returns>The font.</returns>
let private fontOf path = Font.create (Face.create (UpstreamFiles.read path) 0u)

/// <summary>Whether a subtable of a reverse-chaining lookup matches at a glyph.</summary>
/// <param name="accel">The subtable.</param>
/// <param name="contextMatcher">The context matcher.</param>
/// <param name="gdef">The GDEF.</param>
/// <param name="infos">The glyph infos.</param>
/// <param name="props">The glyph properties.</param>
/// <param name="index">The glyph's index.</param>
/// <returns>True when it substitutes the glyph.</returns>
let private reverseMatches (accel: SubtableAccel<SubstSubtable>) contextMatcher gdef (infos: GlyphInfo array) (props: GlyphProps array) index =
    match accel.Subtable with
    | ReverseChainSingle (coverage, backtrack, lookahead, substitutes) ->
        match ContextApply.matchReverse coverage backtrack lookahead substitutes contextMatcher gdef (ReadOnlySpan infos) (ReadOnlySpan props) index with
        | ReverseSubstitute _ -> true
        | ReverseMiss _ -> false
    | _ -> false

/// <summary>The rule indexes: their columns, and the matches made through them against those made rule by rule.</summary>
[<Tests>]
let tests =
    testList "rule index" [
        test "the columns of an index hold the rules a plain search of its entries finds" {
            let rnd = Random Seed
            for _ in 1 .. 300 do
                let rules = rnd.Next(1, 200)
                let neighbours = rnd.Next(1, 7)
                let asks =
                    [ for rule in 0 .. rules - 1 do
                        for neighbour in 0 .. neighbours - 1 do
                            match rnd.Next 4 with
                            | 0 -> ()
                            | _ ->
                                let second = rnd.Next 2
                                for value in List.distinct [ for _ in 1 .. rnd.Next(1, 4) -> uint32 (rnd.Next 9) ] -> struct (2 * neighbour + second, value, rule) ]
                let entries =
                    [| for struct (place, value, rule) in asks -> (uint64 place <<< 56) ||| (uint64 value <<< 32) ||| uint64 rule
                       for _ in 1 .. rnd.Next 5 -> UInt64.MaxValue |]
                rnd.Shuffle entries
                match Sealed.ruleColumns rules neighbours (Sealed.ofSpan (ReadOnlySpan entries)) with
                | ValueNone -> ()
                | ValueSome (struct (words, keys, starts, bits)) ->
                    let holds column rule = (bits[column * words + rule / 64] >>> (rule % 64)) &&& 1UL = 1UL
                    let every predicate column = for rule in 0 .. rules - 1 do Expect.equal (holds column rule) (predicate rule) $"column {column}, rule {rule}"
                    let asked = HashSet (asks |> List.map (fun (struct (place, _, rule)) -> struct (place / 2, rule)))
                    let entered = HashSet asks
                    every (fun _ -> false) 0
                    every (fun _ -> true) 1
                    for neighbour in 0 .. neighbours - 1 do every (fun rule -> not (asked.Contains (struct (neighbour, rule)))) (2 + neighbour)
                    Expect.sequenceEqual (keys.AsSpan().ToArray()) (asks |> List.map (fun (struct (place, value, _)) -> (uint32 place <<< 24) ||| value) |> List.distinct |> List.sort) "the keys, in order"
                    Expect.equal starts.Length (2 * neighbours + 1) "a start for each place and the end"
                    for place in 0 .. 2 * neighbours - 1 do
                        for key in starts[place] .. starts[place + 1] - 1 do
                            Expect.equal (int (keys[key] >>> 24)) place "the keys of a place are between its starts"
                            every (fun rule -> entered.Contains (struct (place, keys[key] &&& 0xFFFFFFu, rule)) || (place % 2 = 1 && not (asked.Contains (struct (place / 2, rule))))) (2 + neighbours + key)
        }

        test "random rule sets match the same rule through an index as one after the other" {
            let rnd = Random (Seed + 1)
            let gdef = (fontOf "perf/fonts/NotoNastaliqUrdu-Regular.ttf").Ot.Gdef.Value
            let mutable compared = 0
            let mutable matched = 0
            let count (struct (cases, hits)) =
                compared <- compared + cases
                matched <- matched + hits
            for number in 1 .. 400 do
                let coverage = CoverageGlyphs (Sealed.init 24 uint32)
                let glyphChain = ChainGlyphRules (coverage, Sealed.init 6 (fun _ -> randomChainRules rnd))
                let classSets = Sealed.init 5 (fun _ -> randomChainRules rnd)
                let glyphContext = GlyphRules (coverage, Sealed.init 6 (fun _ -> randomRules rnd))
                let contextSets = Sealed.init 5 (fun _ -> randomRules rnd)
                let unknown = Sealed.init 5 (fun _ -> UInt64.MaxValue)
                for table in [ 0; 1 ] do
                    count (compareChain rnd $"glyph chain {number}" 25 table 8 gdef 0u glyphChain)
                    count (compareChain rnd $"class chain {number}" 25 table 24 gdef 0u (ChainClassRules (coverage, remainders 4, remainders 5, remainders 6, classSets, unknown)))
                    count (compareContext rnd $"glyph context {number}" 25 table 8 gdef 0u glyphContext)
                    count (compareContext rnd $"class context {number}" 25 table 24 gdef 0u (ClassRules (coverage, remainders 5, contextSets, unknown)))
            Expect.equal compared 80000 "every case was compared"
            Expect.isGreaterThan matched 20000 "a rule matched in many of them"
        }

        test "the large rule sets of Gulzar and Noto Nastaliq match the same rule through their index as one after the other" {
            for path, least in largeFonts do
                let rnd = Random (Seed + 2)
                let font = fontOf path
                let gdef = font.Ot.Gdef.Value
                let glyphCount = 1500
                let mutable compared = 0
                let mutable matched = 0
                let mutable large = 0
                let mutable built = 0
                let count (indexes: ImmutableArray<SetIndex>) (sizes: int array) (struct (cases, hits)) =
                    compared <- compared + cases
                    matched <- matched + hits
                    large <- large + (sizes |> Array.filter (fun size -> size > 8) |> Array.length)
                    for index in indexes do match index.Value with | ValueSome _ -> built <- built + 1 | ValueNone -> ()
                let chain what table props rules =
                    let sizes =
                        match rules with
                        | ChainGlyphRules (_, sets) -> [| for set in sets -> set.Length |]
                        | ChainClassRules (_, _, _, _, sets, _) -> [| for set in sets -> set.Length |]
                        | ChainCoverageRule _ -> [||]
                    count (RuleIndex.ofChain rules) sizes (compareChain rnd what 600 table glyphCount gdef props rules)
                let context what table props rules =
                    let sizes =
                        match rules with
                        | GlyphRules (_, sets) -> [| for set in sets -> set.Length |]
                        | ClassRules (_, _, sets, _) -> [| for set in sets -> set.Length |]
                        | CoverageRule _ -> [||]
                    count (RuleIndex.ofContext rules) sizes (compareContext rnd what 600 table glyphCount gdef props rules)
                for index in 0 .. font.Ot.Gsub.Value.Lookups.Length - 1 do
                    let lookup = font.Ot.Gsub.Value.Lookups[index].Value
                    for accel in lookup.Subtables do
                        match accel.Subtable with
                        | SubstChainContext rules -> chain $"{path} GSUB {index}" 0 lookup.Props rules
                        | SubstContext rules -> context $"{path} GSUB {index}" 0 lookup.Props rules
                        | _ -> ()
                for index in 0 .. font.Ot.Gpos.Value.Lookups.Length - 1 do
                    let lookup = font.Ot.Gpos.Value.Lookups[index].Value
                    for accel in lookup.Subtables do
                        match accel.Subtable with
                        | PosChainContext rules -> chain $"{path} GPOS {index}" 1 lookup.Props rules
                        | PosContext rules -> context $"{path} GPOS {index}" 1 lookup.Props rules
                        | _ -> ()
                printfn $"rule index: {path}: {large} large sets, {built} indexed, {compared} runs, {matched} matched"
                Expect.isGreaterThan large least "the font has large rule sets"
                Expect.equal built large "every large set of the font is worth an index"
                Expect.isGreaterThan (matched * 10) compared "a rule matched in many runs"
        }

        test "the index of a reverse-chaining lookup leaves every subtable that matches" {
            let rnd = Random (Seed + 3)
            let font = fontOf "perf/fonts/Gulzar-Regular.ttf"
            let gdef = font.Ot.Gdef.Value
            let mutable indexed = 0
            let mutable matched = 0
            let mutable left = 0
            let mutable cases = 0
            for index in 0 .. font.Ot.Gsub.Value.Lookups.Length - 1 do
                let lookup = font.Ot.Gsub.Value.Lookups[index].Value
                match (RuleIndex.ofSubstLookup lookup).Reverse.Value with
                | ValueNone -> ()
                | ValueSome rules ->
                    indexed <- indexed + 1
                    let glyphs coverages = [| for coverage in coverages -> (LookupGlyphs.coverageMembers coverage).AsSpan().ToArray() |]
                    for number in 1 .. 1500 do
                        match lookup.Subtables[rnd.Next lookup.Subtables.Length].Subtable with
                        | ReverseChainSingle (coverage, backtrack, lookahead, _) ->
                            let struct (outInfos, outProps, from, fromProps) = runFor rnd 1500 { Before = glyphs backtrack; Current = (LookupGlyphs.coverageMembers coverage).AsSpan().ToArray(); After = glyphs lookahead }
                            let infos = Array.append outInfos from
                            let props = Array.append outProps fromProps
                            let at = outInfos.Length
                            let struct (_, contextMatcher) = matchers rnd 0 gdef lookup.Props props[at].Syllable
                            let columns = ContextApply.reverseColumns rules contextMatcher gdef (ReadOnlySpan infos) (ReadOnlySpan props) at
                            cases <- cases + 1
                            for subtable in 0 .. lookup.Subtables.Length - 1 do
                                let holds = (RuleIndex.left rules columns (subtable / 64) >>> (subtable % 64)) &&& 1UL = 1UL
                                left <- left + (match holds with | true -> 1 | false -> 0)
                                match reverseMatches lookup.Subtables[subtable] contextMatcher gdef infos props at with
                                | false -> ()
                                | true ->
                                    matched <- matched + 1
                                    Expect.isTrue holds $"lookup {index}, run {number}: subtable {subtable} matches and the index leaves it out"
                        | _ -> failtest "a reverse-chaining lookup holds another subtable"
            printfn $"rule index: {indexed} reverse-chaining lookups of Gulzar, {cases} runs, {matched} subtables matched, {left} left by the index"
            Expect.isGreaterThan indexed 1 "both large lookups are indexed"
            Expect.isGreaterThan matched 1000 "many subtables matched"
        }

        test "a set of eight rules or fewer has no index" {
            let rules count = Sealed.init count (fun rule -> { InputCount = 2; Input = Sealed.init 1 (fun _ -> uint32 rule); Records = recordsOf rule })
            Expect.isTrue (RuleIndex.ofContext (GlyphRules (CoverageNull, Sealed.init 3 (fun _ -> rules 8)))).IsEmpty "no set is large"
            let mixed = RuleIndex.ofContext (GlyphRules (CoverageNull, Sealed.init 2 (fun set -> rules (8 + set))))
            let has (index: SetIndex) = match index.Value with | ValueSome _ -> true | ValueNone -> false
            Expect.isFalse (has mixed[0]) "the small set"
            Expect.isTrue (has mixed[1]) "the large set"
        }
    ]
