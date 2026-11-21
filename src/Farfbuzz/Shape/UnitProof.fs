namespace Farfbuzz

open System
open System.Collections.Immutable

/// <summary>What the building of a proof gathers beside the sets: the masks under which each lookup is reached and the properties its lookups skip.</summary>
[<Struct; NoEquality; NoComparison>]
type internal ReachedLookups<'S> =
    { Table: LayoutTable<'S>
      Masks: ImmutableArray<uint32>  // for each lookup the masks it is applied under, all of them for one a rule nests, zero for one never reached
      Order: ImmutableArray<int> }  // the lookups reached

/// <summary>Proves a letter of a plan from the font: the prover the scan of a line calls the first time it meets one.</summary>
[<Struct; NoEquality; NoComparison>]
type internal PlanProver =
    { Font: Font
      Rules: NeighbourRules
      GlobalMask: uint32
      Forms: ImmutableArray<uint32> }  // the masks of the joining features, by action

/// <summary>The proof of which letters of an Arabic-script line are independent of each other: whether any rule of any lookup of a plan can reach across the
/// boundary between two letters in given joining forms. A rule reaches across only by matching two glyphs side by side, one from each side, so the
/// proof holds every pair of glyph sets that stand side by side in some rule (backtrack, input, lookahead, ligature components, pairs, cursive exits
/// and entries) and every glyph a letter can become under any order of the substitutions, nested ones included to any depth. The iterators look
/// through marks and default ignorables, so what follows a letter is taken with it, and a letter that may be left without a glyph every iterator stops at
/// takes part in no safe boundary.</summary>
[<RequireQualifiedAccess>]
module internal UnitProver =
    /// <summary>The mask of a lookup a rule nests, which applies whatever the mask of the glyph.</summary>
    [<Literal>]
    let private EveryMask = 0xFFFFFFFFu

    /// <summary>The joining action of a letter that joins neither neighbour.</summary>
    [<Literal>]
    let private ActionIsol = 0

    /// <summary>The joining action of a letter that joins the one before it.</summary>
    [<Literal>]
    let private ActionFina = 1

    /// <summary>The joining action of a letter that joins both neighbours.</summary>
    [<Literal>]
    let private ActionMedi = 4

    /// <summary>The joining action of a letter that joins the one after it.</summary>
    [<Literal>]
    let private ActionInit = 6

    /// <summary>The joining type of a letter that joins the one after it, <c>JOINING_TYPE_L</c>.</summary>
    [<Literal>]
    let private JoiningLeft = 1uy

    /// <summary>The joining type of a letter that joins the one before it, <c>JOINING_TYPE_R</c>.</summary>
    [<Literal>]
    let private JoiningRight = 2uy

    /// <summary>The joining type of a letter that joins both neighbours, <c>JOINING_TYPE_D</c>.</summary>
    [<Literal>]
    let private JoiningDual = 3uy

    /// <summary>The joining type of a letter that joins neither, <c>JOINING_TYPE_U</c>.</summary>
    [<Literal>]
    let private JoiningNone = 0uy

    /// <summary>The joining type of a character the joining looks through, <c>JOINING_TYPE_T</c>.</summary>
    [<Literal>]
    let private JoiningTransparent = 6uy

    /// <summary>The joining type the table leaves to the general category, <c>JOINING_TYPE_X</c>.</summary>
    [<Literal>]
    let private JoiningUnknown = 7uy

    /// <summary>U+2044, the fraction slash, whose digits take features of their own.</summary>
    [<Literal>]
    let private FractionSlash = 0x2044u

    /// <summary>U+2010, the hyphen the normaliser puts for U+2011 in a font without it.</summary>
    [<Literal>]
    let private Hyphen = 0x2010u

    /// <summary>U+2011, the non-breaking hyphen.</summary>
    [<Literal>]
    let private NonBreakingHyphen = 0x2011u

    /// <summary>U+0020, the space.</summary>
    [<Literal>]
    let private Space = 0x20u

    /// <summary>The ranges of characters the proof serves, each of whole blocks of sixteen: Latin-1, Arabic and its supplements, general punctuation and
    /// the Arabic presentation forms.</summary>
    let private servedRanges : ImmutableArray<struct (uint32 * uint32)> =
        Sealed.ofSpan (ReadOnlySpan [| struct (0x0000u, 0x00FFu); struct (0x0600u, 0x06FFu); struct (0x0750u, 0x077Fu); struct (0x0870u, 0x08FFu); struct (0x2000u, 0x206Fu); struct (0xFB50u, 0xFDFFu); struct (0xFE70u, 0xFEFFu) |])

    /// <summary>Whether a block of characters lies in a served range.</summary>
    /// <param name="first">The first character of the block.</param>
    /// <returns>True when it is served.</returns>
    let private servesBlock (first: uint32) =
        Spans.exists (fun (struct (low, high)) -> first >= low && first <= high) (servedRanges.AsSpan()) |> Settled.value

    /// <summary>The blocks of the served characters, in order.</summary>
    let private servedBlocks : ImmutableArray<uint32> =
        Seq.init 4096 (fun block -> uint32 block * uint32 UnitProof.BlockSize) |> Seq.filter servesBlock |> ImmutableArray.CreateRange

    /// <summary>Does something with every value of an array from one on.</summary>
    /// <param name="act">What is done.</param>
    /// <param name="values">The values.</param>
    /// <param name="index">The next value.</param>
    [<TailCall>]
    let rec private each (act: 'T -> unit) (values: ImmutableArray<'T>) index =
        match index < values.Length with
        | false -> ()
        | true ->
            act values[index]
            each act values (index + 1)

    /// <summary>Does something with every value of an array and its place.</summary>
    /// <param name="act">What is done.</param>
    /// <param name="values">The values.</param>
    /// <param name="index">The next value.</param>
    [<TailCall>]
    let rec private eachAt (act: int -> 'T -> unit) (values: ImmutableArray<'T>) index =
        match index < values.Length with
        | false -> ()
        | true ->
            act index values[index]
            eachAt act values (index + 1)

    /// <summary>Names the set of the glyphs of a coverage.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="coverage">The coverage.</param>
    /// <returns>The set's name.</returns>
    let rec private coverageSet (builder: NeighbourBuilder) (coverage: Coverage) =
        match coverage with
        | CoverageNull -> builder.Close ()
        | CoverageGlyphs glyphs -> builder.List glyphs
        | CoverageRanges ranges ->
            each (fun (range: RangeRecord) -> builder.AddRange(range.First, range.Last)) ranges 0
            builder.Close ()
        | CoverageDirect (_, _, source) -> coverageSet builder source

    /// <summary>Names the set of the glyphs of each class of a class definition that has any, by class: the glyphs in no class are those of class
    /// zero.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="classDef">The class definition.</param>
    /// <returns>The names by class.</returns>
    let private classSets (builder: NeighbourBuilder) (classDef: ClassDef) =
        builder.Classes(ClassDef.classOf classDef)

    /// <summary>The name of the set of a class, empty for a class no glyph has.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="names">The names by class.</param>
    /// <param name="klass">The class.</param>
    /// <returns>The set's name.</returns>
    let private classSet (builder: NeighbourBuilder) (names: int array) (klass: uint32) =
        match klass < uint32 names.Length with
        | true -> names[int klass]
        | false -> builder.Close ()

    /// <summary>Notes the pair of a set and the one before it in a rule.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="before">The set before, negative at the start of the rule.</param>
    /// <param name="set">The set.</param>
    /// <returns>The set, to be the one before the next.</returns>
    let private link (builder: NeighbourBuilder) before set =
        match before < 0 with
        | true -> ()
        | false -> builder.Pair(before, set)
        set

    /// <summary>Notes the pairs along the sets of a rule from one place on.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="named">Names the set of a value.</param>
    /// <param name="values">The values, glyphs or classes or coverages.</param>
    /// <param name="step">One to go forwards, minus one to go backwards, as a backtrack is stored.</param>
    /// <param name="index">The next value.</param>
    /// <param name="before">The set before it, negative for none.</param>
    /// <returns>The last set.</returns>
    [<TailCall>]
    let rec private links (builder: NeighbourBuilder) (named: 'V -> int) (values: ImmutableArray<'V>) step index before =
        match index >= 0 && index < values.Length with
        | false -> before
        | true -> links builder named values step (index + step) (link builder before (named values[index]))

    /// <summary>Notes the pairs of one rule: its backtrack from the farthest glyph on, its input and its lookahead.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="backtrack">The backtrack and how its values name sets.</param>
    /// <param name="first">The set of the first input glyph.</param>
    /// <param name="input">The rest of the input and how its values name sets.</param>
    /// <param name="lookahead">The lookahead and how its values name sets.</param>
    let private ruleLinks (builder: NeighbourBuilder) (backtrack: struct (ImmutableArray<'V> * ('V -> int))) first (input: struct (ImmutableArray<'V> * ('V -> int))) (lookahead: struct (ImmutableArray<'V> * ('V -> int))) =
        let struct (behind, behindNamed) = backtrack
        let struct (inside, insideNamed) = input
        let struct (ahead, aheadNamed) = lookahead
        links builder behindNamed behind -1 (behind.Length - 1) -1
        |> fun before -> link builder before first
        |> links builder insideNamed inside 1 0
        |> links builder aheadNamed ahead 1 0
        |> ignore

    /// <summary>Notes the pairs of the rules of a context subtable.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="rules">The rules.</param>
    let private contextLinks (builder: NeighbourBuilder) (rules: ContextRules) =
        match rules with
        | GlyphRules (coverage, sets) ->
            let noted glyph =
                match Coverage.index coverage glyph with
                | Covered at when at < sets.Length ->
                    each (fun (rule: Rule) -> ruleLinks builder (struct (ImmutableArray.Empty, builder.Single)) (builder.Single glyph) (struct (rule.Input, builder.Single)) (struct (ImmutableArray.Empty, builder.Single))) sets[at] 0
                | Covered _ | NotCovered -> ()
            each noted (Coverage.glyphs coverage) 0
        | ClassRules (coverage, classDef, sets, _) ->
            let covered = coverageSet builder coverage
            let named = classSet builder (classSets builder classDef)
            let noted klass (ruleSet: ImmutableArray<Rule>) =
                let first = builder.Shared(covered, named (uint32 klass))
                each (fun (rule: Rule) -> ruleLinks builder (struct (ImmutableArray.Empty, named)) first (struct (rule.Input, named)) (struct (ImmutableArray.Empty, named))) ruleSet 0
            eachAt noted sets 0
        | CoverageRule (input, _) -> links builder (coverageSet builder) input 1 0 -1 |> ignore

    /// <summary>Notes the pairs of the rules of a chained context subtable.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="rules">The rules.</param>
    let private chainLinks (builder: NeighbourBuilder) (rules: ChainRules) =
        match rules with
        | ChainGlyphRules (coverage, sets) ->
            let noted glyph =
                match Coverage.index coverage glyph with
                | Covered at when at < sets.Length ->
                    each (fun (rule: ChainRule) -> ruleLinks builder (struct (rule.Backtrack, builder.Single)) (builder.Single glyph) (struct (rule.ChainInput, builder.Single)) (struct (rule.Lookahead, builder.Single))) sets[at] 0
                | Covered _ | NotCovered -> ()
            each noted (Coverage.glyphs coverage) 0
        | ChainClassRules (coverage, backtrackClasses, inputClasses, lookaheadClasses, sets, _) ->
            let covered = coverageSet builder coverage
            let behind = classSet builder (classSets builder backtrackClasses)
            let inside = classSet builder (classSets builder inputClasses)
            let ahead = classSet builder (classSets builder lookaheadClasses)
            let noted klass (ruleSet: ImmutableArray<ChainRule>) =
                let first = builder.Shared(covered, inside (uint32 klass))
                each (fun (rule: ChainRule) -> ruleLinks builder (struct (rule.Backtrack, behind)) first (struct (rule.ChainInput, inside)) (struct (rule.Lookahead, ahead))) ruleSet 0
            eachAt noted sets 0
        | ChainCoverageRule (backtrack, input, lookahead, _) ->
            let named = coverageSet builder
            links builder named backtrack -1 (backtrack.Length - 1) -1
            |> links builder named input 1 0
            |> links builder named lookahead 1 0
            |> ignore

    /// <summary>Notes the lookups the rules of a context subtable nest.</summary>
    /// <param name="walk">The walk.</param>
    /// <param name="rules">The rules.</param>
    let private contextNests (walk: LookupWalk) (rules: ContextRules) =
        let note (record: LookupRecord) = walk.Nest record.LookupListIndex
        match rules with
        | GlyphRules (_, sets) | ClassRules (_, _, sets, _) -> each (fun ruleSet -> each (fun (rule: Rule) -> each note rule.Records 0) ruleSet 0) sets 0
        | CoverageRule (_, records) -> each note records 0

    /// <summary>Notes the lookups the rules of a chained context subtable nest.</summary>
    /// <param name="walk">The walk.</param>
    /// <param name="rules">The rules.</param>
    let private chainNests (walk: LookupWalk) (rules: ChainRules) =
        let note (record: LookupRecord) = walk.Nest record.LookupListIndex
        match rules with
        | ChainGlyphRules (_, sets) | ChainClassRules (_, _, _, _, sets, _) -> each (fun ruleSet -> each (fun (rule: ChainRule) -> each note rule.ChainRecords 0) ruleSet 0) sets 0
        | ChainCoverageRule (_, _, _, records) -> each note records 0

    /// <summary>Notes the lookups a GSUB subtable nests.</summary>
    /// <param name="walk">The walk.</param>
    /// <param name="subtable">The subtable.</param>
    let private substNests (walk: LookupWalk) (subtable: SubstSubtable) =
        match subtable with
        | SubstContext rules -> contextNests walk rules
        | SubstChainContext rules -> chainNests walk rules
        | SingleDelta _ | SingleList _ | Multiple _ | Alternate _ | LigatureSubst _ | ReverseChainSingle _ | SubstPending _ -> ()

    /// <summary>Notes the lookups a GPOS subtable nests.</summary>
    /// <param name="walk">The walk.</param>
    /// <param name="subtable">The subtable.</param>
    let private posNests (walk: LookupWalk) (subtable: PosSubtable) =
        match subtable with
        | PosContext rules -> contextNests walk rules
        | PosChainContext rules -> chainNests walk rules
        | SinglePos _ | PairPosGlyphs _ | PairPosClasses _ | CursivePos _ | MarkBasePos _ | MarkLigPos _ | MarkMarkPos _ | PosPending _ -> ()

    /// <summary>Looks into every lookup a walk has reached, whatever the depth it is nested at: the matchers stop at a depth, which only makes the
    /// lookups fewer.</summary>
    /// <param name="nests">Notes the lookups a subtable nests.</param>
    /// <param name="table">The table.</param>
    /// <param name="walk">The walk.</param>
    [<TailCall>]
    let rec private walkAll (nests: LookupWalk -> 'S -> unit) (table: LayoutTable<'S>) (walk: LookupWalk) =
        match walk.Next () with
        | -1 -> ()
        | index ->
            each (fun (subtable: SubtableAccel<'S>) -> nests walk subtable.Subtable) table.Lookups[index].Value.Subtables 0
            walkAll nests table walk

    /// <summary>The lookups a map reaches, with the masks they are applied under.</summary>
    /// <param name="nests">Notes the lookups a subtable nests.</param>
    /// <param name="table">The table.</param>
    /// <param name="lookups">The lookups of the map.</param>
    /// <returns>The lookups.</returns>
    let private reachedBy (nests: LookupWalk -> 'S -> unit) (table: LayoutTable<'S>) (lookups: ImmutableArray<LookupMap>) =
        let walk = LookupWalk(table.Lookups.Length)
        each (fun (lookup: LookupMap) -> walk.Reach lookup.LookupIndex) lookups 0
        walkAll nests table walk
        let maskOf index =
            match walk.IsNested index with
            | true -> EveryMask
            | false -> Seq.fold (fun mask (lookup: LookupMap) -> match lookup.LookupIndex = index with | true -> mask ||| lookup.Mask | false -> mask) 0u lookups
        let order = Array.init table.Lookups.Length id |> Array.filter walk.IsReached
        { Table = table
          Masks = Sealed.init table.Lookups.Length (fun index -> match walk.IsReached index with | true -> maskOf index | false -> 0u)
          Order = ImmutableArray.CreateRange order }

    /// <summary>The glyph properties the flags of a lookup skip: any flag that skips some marks counts as skipping all.</summary>
    /// <param name="props">The lookup's flags.</param>
    /// <returns>The property bits.</returns>
    let private skippedBy (props: uint32) =
        let classes = uint16 (props &&& LookupFlag.IgnoreFlags)
        match props &&& (LookupFlag.UseMarkFilteringSet ||| LookupFlag.MarkAttachmentType) with
        | 0u -> classes
        | _ -> classes ||| GlyphPropsBits.Mark

    /// <summary>The glyph properties some lookup skips.</summary>
    /// <param name="table">The table.</param>
    /// <param name="indices">The lookups.</param>
    /// <returns>The property bits.</returns>
    let private skippedIn (table: LayoutTable<'S>) (indices: int seq) =
        Seq.fold (fun skipped index -> skipped ||| skippedBy table.Lookups[index].Value.Props) 0us indices

    /// <summary>Notes the steps of a glyph that a multiple substitution replaces: the first glyph every iterator stops at stands for the letter.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="stops">Whether every iterator stops at a glyph.</param>
    /// <param name="mask">The masks the lookup is applied under.</param>
    /// <param name="source">The glyph.</param>
    /// <param name="sequence">What replaces it.</param>
    let private sequenceSteps (builder: NeighbourBuilder) (stops: uint32 -> bool) mask source (sequence: ImmutableArray<uint32>) =
        let principal = match Seq.tryFindIndex stops sequence with | Some index -> index | None -> -1
        let bitsAt index =
            (match index = 0 with | true -> NeighbourBits.First | false -> 0uy) ||| (match index = principal with | true -> NeighbourBits.Principal | false -> 0uy)
        eachAt (fun index target -> builder.Step(source, target, mask, bitsAt index)) sequence 0
        match sequence.Length, principal < 0 with
        | 0, _ -> builder.Step(source, source, mask, NeighbourBits.Loses ||| NeighbourBits.Principal ||| NeighbourBits.First)
        | _, true -> builder.Step(source, source, mask, NeighbourBits.Loses ||| NeighbourBits.Principal)
        | _, false -> ()

    /// <summary>Notes the steps and the pairs of the ligatures of one first glyph: each component may become the ligature.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="first">The first component.</param>
    /// <param name="ligatures">The ligatures.</param>
    let private ligatureSteps (builder: NeighbourBuilder) first (ligatures: ImmutableArray<Ligature>) =
        let bits = NeighbourBits.Principal ||| NeighbourBits.First ||| NeighbourBits.Merged
        let noted (ligature: Ligature) =
            let components = match ligature.Components.IsDefault with | true -> ImmutableArray.Empty | false -> ligature.Components
            builder.Step(first, ligature.LigGlyph, EveryMask, bits)
            each (fun glyph -> builder.Step(glyph, ligature.LigGlyph, EveryMask, bits)) components 0
            links builder builder.Single components 1 0 (builder.Single first) |> ignore
        each noted ligatures 0

    /// <summary>Does something with every glyph a coverage holds and its place.</summary>
    /// <param name="coverage">The coverage.</param>
    /// <param name="act">What is done.</param>
    let private eachCovered (coverage: Coverage) (act: uint32 -> int -> unit) =
        let visit glyph =
            match Coverage.index coverage glyph with
            | Covered at -> act glyph at
            | NotCovered -> ()
        each visit (Coverage.glyphs coverage) 0

    /// <summary>The bits of a step that leaves one glyph one glyph.</summary>
    let private KeepsBits = NeighbourBits.Principal ||| NeighbourBits.First

    /// <summary>Notes the steps and the pairs of a GSUB subtable.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="stops">Whether every iterator stops at a glyph.</param>
    /// <param name="mask">The masks the lookup is applied under.</param>
    /// <param name="subtable">The subtable.</param>
    let private substNoted (builder: NeighbourBuilder) (stops: uint32 -> bool) mask (subtable: SubstSubtable) =
        match subtable with
        | SingleDelta (coverage, delta, glyphMask) -> eachCovered coverage (fun glyph _ -> builder.Step(glyph, (glyph + delta) &&& glyphMask, mask, KeepsBits))
        | SingleList (coverage, substitutes) -> eachCovered coverage (fun glyph at -> match at < substitutes.Length with | true -> builder.Step(glyph, substitutes[at], mask, KeepsBits) | false -> ())
        | Multiple (coverage, sequences) -> eachCovered coverage (fun glyph at -> match at < sequences.Length with | true -> sequenceSteps builder stops mask glyph sequences[at] | false -> ())
        | Alternate (coverage, sets) -> eachCovered coverage (fun glyph at -> match at < sets.Length with | true -> each (fun target -> builder.Step(glyph, target, mask, KeepsBits)) sets[at] 0 | false -> ())
        | LigatureSubst (coverage, sets, _) -> eachCovered coverage (fun glyph at -> match at < sets.Length with | true -> ligatureSteps builder glyph sets[at] | false -> ())
        | SubstContext rules -> contextLinks builder rules
        | SubstChainContext rules -> chainLinks builder rules
        | ReverseChainSingle (coverage, backtrack, lookahead, substitutes) ->
            eachCovered coverage (fun glyph at -> match at < substitutes.Length with | true -> builder.Step(glyph, substitutes[at], EveryMask, KeepsBits) | false -> ())
            ruleLinks builder (struct (backtrack, coverageSet builder)) (coverageSet builder coverage) (struct (ImmutableArray.Empty, coverageSet builder)) (struct (lookahead, coverageSet builder))
        | SubstPending _ -> builder.Refuse ()

    /// <summary>Whether an anchor is there.</summary>
    /// <param name="anchor">The anchor.</param>
    /// <returns>True unless it is the null anchor.</returns>
    let private isAnchor anchor =
        match anchor with
        | NoAnchor -> false
        | PlainAnchor _ | DeviceAnchor _ -> true

    /// <summary>The set of the glyphs of a cursive subtable that have an anchor.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="cursive">The subtable.</param>
    /// <param name="anchors">The anchors, entries or exits.</param>
    /// <returns>The set's name.</returns>
    let private anchored (builder: NeighbourBuilder) (cursive: CursiveAttachment) (anchors: ImmutableArray<Anchor>) =
        eachCovered cursive.CursiveCoverage (fun glyph at -> match at < anchors.Length && isAnchor anchors[at] with | true -> builder.AddRange(glyph, glyph) | false -> ())
        builder.Close ()

    /// <summary>Notes the pairs of a glyph pair subtable, and with second values each second beside every glyph: HarfBuzz then flags the glyph after the second
    /// as well.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="glyphCount">The glyphs of the font.</param>
    /// <param name="coverage">The first glyphs.</param>
    /// <param name="format2">The format of the second values.</param>
    /// <param name="starts">Where the seconds of each first start.</param>
    /// <param name="seconds">The seconds.</param>
    let private glyphPairLinks (builder: NeighbourBuilder) glyphCount coverage format2 (starts: ImmutableArray<int>) (seconds: ImmutableArray<uint32>) =
        let noted glyph at =
            match at + 1 < starts.Length with
            | false -> ()
            | true ->
                each (fun second -> builder.AddRange(second, second)) (seconds.Slice(starts[at], starts[at + 1] - starts[at])) 0
                let beside = builder.Close ()
                builder.Pair(builder.Single glyph, beside)
                match format2 with
                | 0us -> ()
                | _ ->
                    builder.AddRange(0u, uint32 glyphCount - 1u)
                    builder.Pair(beside, builder.Close ())
        eachCovered coverage noted

    /// <summary>The value-format bits that name a device, whose value a record's plain fields do not tell.</summary>
    [<Literal>]
    let private DeviceBits = 0x00F0us

    /// <summary>Notes the pairs of a class pair subtable: a first class beside every second class with a value that is not zero, and beside every glyph
    /// when a record has a device, whose value a plain field does not tell. A subtable with second values is refused: HarfBuzz then flags the glyph after
    /// the second as well, and any glyph can be a second.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="glyphCount">The glyphs of the font.</param>
    /// <param name="covered">The set of the first glyphs.</param>
    /// <param name="formats">The two value formats.</param>
    /// <param name="defs">The two class definitions.</param>
    /// <param name="counts">The counts of the classes.</param>
    /// <param name="values">The value records.</param>
    let private classPairLinks (builder: NeighbourBuilder) glyphCount covered (formats: struct (uint16 * uint16)) (defs: struct (ClassDef * ClassDef)) (counts: struct (int * int)) (values: ImmutableArray<int16>) =
        let struct (format1, format2) = formats
        let struct (def1, def2) = defs
        let struct (count1, count2) = counts
        let length = GposTables.valueLength format1 + GposTables.valueLength format2
        let firsts = classSet builder (classSets builder def1)
        let named = classSet builder (classSets builder def2)
        let seconds = Array.init count2 (fun column -> named (uint32 column))
        let everySecond = (format1 &&& DeviceBits) <> 0us
        let beside row =
            match everySecond with
            | true -> builder.AddRange(0u, uint32 glyphCount - 1u)
            | false -> builder.AddValued(values, row, length, seconds)
            builder.Close ()
        match format2 with
        | 0us -> Array.iter (fun row -> builder.Pair(builder.Shared(covered, firsts (uint32 row)), beside row)) (Array.init count1 id)
        | _ -> builder.Refuse ()

    /// <summary>Notes the glyphs a GPOS subtable attaches to one before them. HarfBuzz asks the coverage for them and not their class, so that a font can attach
    /// what it calls a base.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="subtable">The subtable.</param>
    let private attachesNoted (builder: NeighbourBuilder) (subtable: PosSubtable) =
        match subtable with
        | MarkBasePos attachment | MarkMarkPos attachment -> each builder.Attach (Coverage.glyphs attachment.MarkCoverage) 0
        | MarkLigPos attachment -> each builder.Attach (Coverage.glyphs attachment.LigMarkCoverage) 0
        | SinglePos _ | PairPosGlyphs _ | PairPosClasses _ | CursivePos _ | PosContext _ | PosChainContext _ | PosPending _ -> ()

    /// <summary>Notes the pairs of a GPOS subtable. The attachments of marks note none: a mark looks back for its base, and a letter whose first glyph
    /// may be attached has no safe boundary before it.</summary>
    /// <param name="builder">The builder.</param>
    /// <param name="glyphCount">The glyphs of the font.</param>
    /// <param name="subtable">The subtable.</param>
    let private posNoted (builder: NeighbourBuilder) glyphCount (subtable: PosSubtable) =
        match subtable with
        | SinglePos _ | MarkBasePos _ | MarkLigPos _ | MarkMarkPos _ -> ()
        | PairPosGlyphs (coverage, _, format2, starts, seconds, _, _, _, _) -> glyphPairLinks builder glyphCount coverage format2 starts seconds
        | PairPosClasses (coverage, format1, format2, def1, def2, count1, count2, values, _, _, _, _, _) ->
            classPairLinks builder glyphCount (coverageSet builder coverage) (struct (format1, format2)) (struct (def1, def2)) (struct (count1, count2)) values
        | CursivePos cursive ->
            let exits = anchored builder cursive cursive.Exits
            builder.Pair(exits, anchored builder cursive cursive.Entries)
        | PosContext rules -> contextLinks builder rules
        | PosChainContext rules -> chainLinks builder rules
        | PosPending _ -> builder.Refuse ()

    /// <summary>Whether a lookup of a plan's map skips base glyphs, which leaves no letter a glyph every iterator stops at: the flags are read before any rule, so
    /// that such a font costs next to nothing.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <returns>True when one does.</returns>
    let private skipsBases (plan: OtShapePlan) (font: Font) =
        let indices (lookups: ImmutableArray<LookupMap>) = Seq.map (fun (lookup: LookupMap) -> lookup.LookupIndex) lookups
        let skipped = skippedIn font.Ot.Gsub.Value (indices plan.Map.GsubLookups) ||| skippedIn font.Ot.Gpos.Value (indices plan.Map.GposLookups)
        skipped &&& GlyphPropsBits.Base <> 0us

    /// <summary>Builds the rules of a plan, or none when a nested lookup skips base glyphs or a table has a subtable or a glyph the proof does not
    /// cover.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <returns>The rules, or none.</returns>
    let rules (plan: OtShapePlan) (font: Font) =
        let gsub = font.Ot.Gsub.Value
        let gpos = font.Ot.Gpos.Value
        let gdef = font.Ot.Gdef.Value
        let glyphCount = gdef.GlyphProps.Length
        match glyphCount = 0 || glyphCount > int UInt16.MaxValue with
        | true -> ValueNone
        | false ->
            let substitutions = reachedBy substNests gsub plan.Map.GsubLookups
            let positionings = reachedBy posNests gpos plan.Map.GposLookups
            let builder = NeighbourBuilder(glyphCount)
            each (fun index -> each (fun (subtable: SubtableAccel<PosSubtable>) -> attachesNoted builder subtable.Subtable) gpos.Lookups[index].Value.Subtables 0) positionings.Order 0
            let props = builder.Attached gdef.GlyphProps
            let skipped = skippedIn gsub substitutions.Order ||| skippedIn gpos positionings.Order ||| builder.SkippedToAttach
            let stops (glyph: uint32) = glyph < uint32 glyphCount && props[int glyph] &&& skipped = 0us
            each (fun index -> each (fun (subtable: SubtableAccel<SubstSubtable>) -> substNoted builder stops substitutions.Masks[index] subtable.Subtable) gsub.Lookups[index].Value.Subtables 0) substitutions.Order 0
            each (fun index -> each (fun (subtable: SubtableAccel<PosSubtable>) -> posNoted builder glyphCount subtable.Subtable) gpos.Lookups[index].Value.Subtables 0) positionings.Order 0
            match builder.Refused || skipped &&& GlyphPropsBits.Base <> 0us with
            | true -> ValueNone
            | false -> ValueSome (builder.Finish(props, skipped))

    /// <summary>What the proof says of a character: how it joins, and whether a line with it is served at all. The Syriac joining types, whose forms
    /// depend on two letters before, the fraction slash, the pictographs and any mark the joining does not look through are not.</summary>
    /// <param name="codepoint">The character.</param>
    /// <returns>The kind.</returns>
    let internal kindOf (codepoint: uint32) =
        let category = Unicode.generalCategory codepoint
        let isMark = UnicodeProps.isMark category
        let tableType = ArabicTable.joiningType codepoint
        let transparent = tableType = JoiningTransparent || (tableType = JoiningUnknown && (isMark || category = Format) && category <> SpacingMark)
        let ignorable = match Unicode.isDefaultIgnorable codepoint with | true -> LetterKind.Ignorable | false -> 0uy
        match tableType with
        | _ when codepoint = FractionSlash || Unicode.isExtendedPictographic codepoint || (isMark && not transparent) -> 0uy
        | _ when transparent -> LetterKind.Served ||| LetterKind.Transparent ||| (match isMark && Unicode.mightBeSecond codepoint with | true -> LetterKind.Composing | false -> 0uy)
        | JoiningNone | JoiningUnknown -> LetterKind.Served ||| ignorable
        | JoiningLeft -> LetterKind.Served ||| LetterKind.JoinsAfter ||| ignorable
        | JoiningRight -> LetterKind.Served ||| LetterKind.JoinsBefore ||| ignorable
        | JoiningDual -> LetterKind.Served ||| LetterKind.JoinsAfter ||| LetterKind.JoinsBefore ||| ignorable
        | _ -> 0uy

    /// <summary>What the proof says of the served characters, by block, the first block being that of the characters it does not serve.</summary>
    /// <param name="served">Whether a character is served.</param>
    /// <returns>The kinds.</returns>
    let private kindsOf (served: uint32 -> bool) =
        let kindAt slot =
            match slot < UnitProof.BlockSize with
            | true -> 0uy
            | false ->
                let codepoint = servedBlocks[slot / UnitProof.BlockSize - 1] + uint32 (slot % UnitProof.BlockSize)
                match served codepoint with
                | true -> kindOf codepoint
                | false -> 0uy
        Array.init ((servedBlocks.Length + 1) * UnitProof.BlockSize) kindAt

    /// <summary>For each block of sixteen characters its number among the served ones, zero for the others.</summary>
    let private blockNumbers = lazy (Array.init 4096 (fun block -> byte (servedBlocks.IndexOf(uint32 block * uint32 UnitProof.BlockSize) + 1)))

    /// <summary>The kinds of the served characters in a font with a space.</summary>
    let private everyKind = lazy (kindsOf (fun _ -> true))

    /// <summary>The kinds of the served characters in a font without a space: a default ignorable is served only where the font has a space to put for it,
    /// since one that is deleted gives its cluster to a neighbour, across a boundary if need be.</summary>
    let private visibleKind = lazy (kindsOf (fun codepoint -> not (Unicode.isDefaultIgnorable codepoint)))

    /// <summary>What a character decomposes to, all the way down, the first part the one that stands for the letter.</summary>
    /// <param name="codepoint">The character.</param>
    /// <param name="bits">What the character stands for.</param>
    /// <param name="parts">The parts found.</param>
    /// <returns>The parts with what each stands for.</returns>
    [<TailCall>]
    let rec private partsOf codepoint (bits: byte) (parts: struct (uint32 * byte) list) =
        match Unicode.decompose codepoint with
        | ValueNone -> parts
        | ValueSome (struct (first, 0u)) -> partsOf first bits (struct (first, bits) :: parts)
        | ValueSome (struct (first, second)) -> partsOf first bits (struct (first, bits) :: struct (second, 0uy) :: parts)

    /// <summary>The characters whose glyphs may stand for a character before the lookups: itself, its mirror image, what it decomposes to, and what the
    /// normaliser puts for a hyphen or a space the font does not have.</summary>
    /// <param name="codepoint">The character.</param>
    /// <param name="bits">What the character stands for.</param>
    /// <returns>The characters.</returns>
    let private standIns codepoint (bits: byte) =
        let mirrored = Unicode.mirroring codepoint
        let plain =
            [ if mirrored <> codepoint then yield struct (mirrored, bits)
              if codepoint = NonBreakingHyphen then yield struct (Hyphen, bits)
              if Unicode.spaceFallbackType codepoint <> NotSpace then yield struct (Space, bits) ]
        struct (codepoint, bits) :: partsOf codepoint bits plain

    /// <summary>The glyphs a character can be before the lookups, the missing glyph among them when the font does not map the character.</summary>
    /// <param name="font">The font.</param>
    /// <param name="codepoint">The character.</param>
    /// <param name="bits">What the character stands for.</param>
    /// <returns>The glyphs.</returns>
    let private startsOf (font: Font) codepoint (bits: byte) =
        let mapped = standIns codepoint bits |> List.choose (fun (struct (standIn, own)) -> match Font.nominalGlyph font standIn with | ValueSome glyph -> Some (struct (glyph, own)) | ValueNone -> None)
        match Font.nominalGlyph font codepoint with
        | ValueSome _ -> mapped
        | ValueNone -> struct (0u, bits) :: mapped

    /// <summary>The masks a letter can have in a joining form: every mask but those of the other forms.</summary>
    /// <param name="prover">The prover.</param>
    /// <param name="kind">What the proof says of the letter.</param>
    /// <param name="form">The joining form.</param>
    /// <returns>The masks.</returns>
    let private maskOf (prover: PlanProver) (kind: byte) form =
        let own =
            match form with
            | 0 when kind &&& (LetterKind.JoinsBefore ||| LetterKind.JoinsAfter) = 0uy -> 0u
            | 0 -> prover.Forms[ActionIsol]
            | 1 -> prover.Forms[ActionFina]
            | 2 -> prover.Forms[ActionInit]
            | _ -> prover.Forms[ActionMedi]
        prover.GlobalMask ||| own ||| ~~~(Seq.fold (|||) 0u prover.Forms)

    /// <summary>Proves a letter of a plan.</summary>
    /// <param name="prover">The prover.</param>
    /// <param name="codepoint">The letter.</param>
    /// <param name="form">The joining form.</param>
    /// <returns>The proof.</returns>
    let letter (prover: PlanProver) codepoint form =
        let kind = kindOf codepoint
        let bits =
            match kind &&& (LetterKind.Transparent ||| LetterKind.Ignorable) with
            | 0uy -> KeepsBits
            | _ -> 0uy
        let starts = startsOf prover.Font codepoint bits |> List.toArray
        UnitKernel.prove prover.Rules (ReadOnlySpan starts) (maskOf prover kind form) |> Settled.value

    /// <summary>The masks of the joining features of a plan the Arabic shaper made without its fallback shaping and without <c>stch</c>, whose glyphs
    /// stretch over the word before them.</summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The masks by action, or none for any other plan.</returns>
    let private formsOf (plan: OtShapePlan) =
        match plan.Data with
        | ArabicData arabic when not arabic.DoFallback && not arabic.HasStch -> ValueSome arabic.MaskArray
        | ArabicData _ | NoShaperData | HangulData _ | KhmerData _ | IndicData _ | UseData _ -> ValueNone

    /// <summary>Whether a plan positions and substitutes only by the lookups the proof reads: GSUB and GPOS alone, with the glyph classes of the font,
    /// every feature over the whole line and no random choice.</summary>
    /// <param name="plan">The plan.</param>
    /// <returns>True when the lookups are all there is.</returns>
    let private onlyLookups (plan: OtShapePlan) =
        let global' (feature: Feature) = feature.Start = Feature.GlobalStart && feature.End = Feature.GlobalEnd
        let random = Seq.exists (fun (lookup: LookupMap) -> lookup.Random) plan.Map.GsubLookups
        not (plan.ApplyMorx || plan.ApplyKerx || plan.ApplyKern || plan.ApplyFallbackKern || plan.ApplyTrak || plan.FallbackGlyphClasses || plan.FallbackMarkPositioning || random)
        && ValueOption.isNone plan.Unicode && Seq.forall global' plan.UserFeatures

    /// <summary>Whether the proof may be made for a plan: an Arabic plan that runs right to left, whose lookups are all there is to its glyphs and
    /// positions and skip no base glyph.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <returns>True when it may.</returns>
    let serves (plan: OtShapePlan) (font: Font) =
        plan.Props.Script = Scripts.Arabic && plan.Props.Direction = Rtl && ValueOption.isSome (formsOf plan) && onlyLookups plan && not (skipsBases plan font)

    /// <summary>The prover of the letters of a plan whose proof was made.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <param name="proof">The proof.</param>
    /// <returns>The prover.</returns>
    let proverOf (plan: OtShapePlan) (font: Font) (proof: UnitProof) =
        { Font = font; Rules = proof.Rules; GlobalMask = plan.Map.GlobalMask; Forms = ValueOption.defaultValue ImmutableArray.Empty (formsOf plan) }

    /// <summary>The proof of a plan, with no letter proved yet.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <returns>The proof, or none when the plan is one the proof does not cover.</returns>
    let create (plan: OtShapePlan) (font: Font) =
        match (match serves plan font with | true -> rules plan font | false -> ValueNone) with
        | ValueNone -> ValueNone
        | ValueSome rules ->
            let kinds =
                match Font.nominalGlyph font Space with
                | ValueSome _ -> everyKind.Value
                | ValueNone -> visibleKind.Value
            ValueSome (UnitProof(rules, blockNumbers.Value, kinds))

    /// <summary>What the proof of a plan depends on beside the face: the lookups of both tables, each with its mask, and the masks of the plan's letters.</summary>
    /// <param name="plan">The plan, one the proof may be made for.</param>
    /// <returns>The key.</returns>
    let private keyOf (plan: OtShapePlan) =
        let forms = ValueOption.defaultValue ImmutableArray.Empty (formsOf plan)
        let gsub = plan.Map.GsubLookups
        let gpos = plan.Map.GposLookups
        let valueAt index =
            match index - 2 - forms.Length with
            | _ when index = 0 -> gsub.Length
            | _ when index = 1 -> int plan.Map.GlobalMask
            | at when at < 0 -> int forms[index - 2]
            | at ->
                let lookup = match at / 2 < gsub.Length with | true -> gsub[at / 2] | false -> gpos[at / 2 - gsub.Length]
                match at % 2 with
                | 0 -> lookup.LookupIndex
                | _ -> int lookup.Mask
        { Positioning = false; Lookups = Sealed.init (2 + forms.Length + 2 * (gsub.Length + gpos.Length)) valueAt }

    /// <summary>The proof of a plan, made once for the plans of a face that apply the same lookups under the same masks and kept with the face.</summary>
    /// <param name="plan">The plan, one the proof may be made for.</param>
    /// <param name="font">The font.</param>
    /// <returns>The proof, or none when the font is one it does not cover.</returns>
    let kept (plan: OtShapePlan) (font: Font) =
        let key = keyOf plan
        match font.Ot.UnitProofs.TryFind key with
        | ValueSome answer -> answer
        | ValueNone -> font.Ot.UnitProofs.Add(key, ProofAnswer(create plan font))

/// <summary>The prover a scan calls, a struct so that the scan is specialised for it.</summary>
[<Struct; NoEquality; NoComparison>]
type internal LetterProver =
    { Plan: PlanProver }

    interface ILetterProver with
        /// <summary>Proves a letter in a joining form.</summary>
        /// <param name="codepoint">The letter.</param>
        /// <param name="form">The joining form.</param>
        /// <returns>The proof.</returns>
        member this.Prove (codepoint, form) = UnitProver.letter this.Plan codepoint form
