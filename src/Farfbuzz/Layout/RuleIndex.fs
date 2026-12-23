namespace Farfbuzz

open System
open System.Collections.Immutable

/// <summary>Which rules of a set the glyphs around the current one can match, as columns of bits. A column belongs to a place next to the
/// current glyph and a value a glyph can have there, a glyph id or a class, and holds one bit for each rule: set when the rule asks for that
/// value there, or asks nothing of that place. The columns of the glyphs a run holds, taken together, leave the only rules worth
/// matching, in the order of the set.</summary>
[<NoEquality; NoComparison>]
type internal RuleIndex =
    { Words: int // the words of a column
      Ahead: int // how many glyphs after the current one some rule asks for, at most RuleIndex.Depth
      LooksBehind: bool
      Keys: ImmutableArray<uint32> // the place and the value of each column that has one, in order
      Starts: ImmutableArray<int> // the first key of each place, and the number of keys last
      Bits: ImmutableArray<uint64> } // the columns one after the other, those without a key first

/// <summary>The column each place reads from, as the offset of its first word: a glyph after the current one can be a rule's input or its
/// lookahead, so its place reads two.</summary>
[<Struct>]
[<NoEquality; NoComparison>]
type internal RuleColumns =
    { Here: int
      Behind: int
      Input1: int
      Ahead1: int
      Input2: int
      Ahead2: int
      Input3: int
      Ahead3: int
      Input4: int
      Ahead4: int }

/// <summary>The index of a rule set or of a reverse-chaining lookup, built on first use; none for one that is not worth an index.</summary>
type internal SetIndex = Lazy<RuleIndex voption>

/// <summary>What is prepared for a lookup's context subtables, built on first use and kept with the face: it depends on the font's
/// tables alone.</summary>
[<NoEquality; NoComparison>]
type internal LookupIndexes =
    { Chains: ImmutableArray<ChainSets voption> // the dense coverages of each chained subtable of the third format
      Sets: ImmutableArray<ImmutableArray<SetIndex>> // the index of each rule set of each subtable, empty for a subtable without one
      Reverse: SetIndex // the index of the subtables of a reverse-chaining lookup
      Seconds: ImmutableArray<uint64> } // the second components of a lookup of ligatures, empty for any other lookup

/// <summary>Building and reading the indexes of rule sets.</summary>
[<RequireQualifiedAccess>]
module internal RuleIndex =
    /// <summary>How many glyphs after the current one an index asks about; a rule that asks for more is matched on the rest.</summary>
    [<Literal>]
    let Depth = 4

    /// <summary>The most rules of a set that is matched one after the other.</summary>
    [<Literal>]
    let private ScannedRules = 8

    /// <summary>The most subtables of a reverse-chaining lookup that are matched one after the other.</summary>
    [<Literal>]
    let private ScannedSubtables = 16

    /// <summary>The most glyphs the coverages of a reverse-chaining lookup may hold together for the lookup to be indexed.</summary>
    [<Literal>]
    let private MemberLimit = 262144L

    /// <summary>The neighbour of the current glyph itself, for the coverage of a reverse-chaining subtable.</summary>
    [<Literal>]
    let private HereNeighbour = 0

    /// <summary>The neighbour just before the current glyph.</summary>
    [<Literal>]
    let private BehindNeighbour = 1

    /// <summary>The neighbour just after the current glyph; the next ones follow.</summary>
    [<Literal>]
    let private AheadNeighbour = 2

    /// <summary>The neighbours of an index: the glyph itself, the one before it and the ones after it.</summary>
    [<Literal>]
    let private Neighbours = 6

    /// <summary>The column that holds no rule.</summary>
    [<Literal>]
    let private NoRule = 0

    /// <summary>The column that holds every rule.</summary>
    [<Literal>]
    let private EveryRule = 1

    /// <summary>The first of the columns that hold the rules asking nothing of a neighbour, one for each neighbour.</summary>
    [<Literal>]
    let private FirstFree = Sealed.KeylessColumns

    /// <summary>The entry of a rule that asks nothing.</summary>
    [<Literal>]
    let private NoEntry = UInt64.MaxValue

    /// <summary>The place whose columns hold only the rules that ask for a value: that of an input glyph after the first.</summary>
    /// <param name="neighbour">The neighbour.</param>
    /// <returns>The place.</returns>
    let inline private inputPlace neighbour = 2 * neighbour

    /// <summary>The place whose columns also hold the rules that ask nothing of the neighbour: that of any other glyph.</summary>
    /// <param name="neighbour">The neighbour.</param>
    /// <returns>The place.</returns>
    let inline private otherPlace neighbour = 2 * neighbour + 1

    /// <summary>The key of a place and a value.</summary>
    /// <param name="place">The place.</param>
    /// <param name="value">The value.</param>
    /// <returns>The key.</returns>
    let inline private keyOf (place: int) (value: uint32) = (uint32 place <<< Sealed.KeyValueBits) ||| value

    /// <summary>The entry that says a rule asks for a value at a place.</summary>
    /// <param name="place">The place.</param>
    /// <param name="value">The value.</param>
    /// <param name="rule">The rule.</param>
    /// <returns>The entry.</returns>
    let private entry place value (rule: int) = (uint64 (keyOf place value) <<< Sealed.EntryKeyShift) ||| uint64 rule

    /// <summary>Whether a place has a key.</summary>
    /// <param name="starts">The first key of each place.</param>
    /// <param name="place">The place.</param>
    /// <returns>True when it has one.</returns>
    let private hasKey (starts: ImmutableArray<int>) place = starts[place] < starts[place + 1]

    /// <summary>How many glyphs after the current one some rule asks for.</summary>
    /// <param name="starts">The first key of each place.</param>
    /// <param name="depth">The number to try.</param>
    /// <returns>The number.</returns>
    [<TailCall>]
    let rec private aheadOf starts depth =
        let neighbour = AheadNeighbour + depth - 1
        match depth = 0 || hasKey starts (inputPlace neighbour) || hasKey starts (otherPlace neighbour) with
        | true -> depth
        | false -> aheadOf starts (depth - 1)

    /// <summary>Builds an index from the entries of its rules.</summary>
    /// <param name="rules">The number of rules.</param>
    /// <param name="entries">The entries.</param>
    /// <returns>The index, or none when its columns would take more room than the rules they stand for.</returns>
    let private ofEntries rules (entries: ImmutableArray<uint64>) =
        match Sealed.ruleColumns rules Neighbours entries with
        | ValueNone -> ValueNone
        | ValueSome (struct (words, keys, starts, bits)) ->
            ValueSome
                { Words = words
                  Ahead = aheadOf starts Depth
                  LooksBehind = hasKey starts (otherPlace BehindNeighbour)
                  Keys = keys
                  Starts = starts
                  Bits = bits }

    /// <summary>What a rule asks of one glyph after the current one.</summary>
    /// <param name="input">The rule's input after the first glyph.</param>
    /// <param name="lookahead">The rule's lookahead.</param>
    /// <param name="offset">The glyph's distance from the one after the current one.</param>
    /// <param name="rule">The rule.</param>
    /// <returns>The entry.</returns>
    let private aheadEntry (input: ImmutableArray<uint32>) (lookahead: ImmutableArray<uint32>) offset rule =
        match offset < input.Length, offset - input.Length < lookahead.Length with
        | true, _ -> entry (inputPlace (AheadNeighbour + offset)) input[offset] rule
        | false, true -> entry (otherPlace (AheadNeighbour + offset)) lookahead[offset - input.Length] rule
        | false, false -> NoEntry

    /// <summary>What a chained rule asks of one neighbour.</summary>
    /// <param name="rules">The rules.</param>
    /// <param name="slot">The rule and the neighbour, <see cref="Depth"/> after the current glyph and one before it for each rule.</param>
    /// <returns>The entry.</returns>
    let private chainEntry (rules: ImmutableArray<ChainRule>) slot =
        let index = slot / (Depth + 1)
        let rule = rules[index]
        match slot % (Depth + 1) with
        | Depth ->
            match rule.Backtrack.IsEmpty with
            | true -> NoEntry
            | false -> entry (otherPlace BehindNeighbour) rule.Backtrack[0] index
        | offset -> aheadEntry rule.ChainInput rule.Lookahead offset index

    /// <summary>The index of a chained rule set.</summary>
    /// <param name="rules">The rules.</param>
    /// <returns>The index, or none.</returns>
    let ofChainRules (rules: ImmutableArray<ChainRule>) =
        ofEntries rules.Length (Sealed.init (rules.Length * (Depth + 1)) (chainEntry rules))

    /// <summary>The index of a rule set without backtrack or lookahead.</summary>
    /// <param name="rules">The rules.</param>
    /// <returns>The index, or none.</returns>
    let ofRules (rules: ImmutableArray<Rule>) =
        ofEntries rules.Length (Sealed.init (rules.Length * Depth) (fun slot -> aheadEntry rules[slot / Depth].Input ImmutableArray.Empty (slot % Depth) (slot / Depth)))

    /// <summary>The number of glyphs a coverage lists.</summary>
    /// <param name="coverage">The coverage.</param>
    /// <returns>The number.</returns>
    let rec private memberCount coverage =
        match coverage with
        | CoverageNull -> 0L
        | CoverageDirect (_, _, source) -> memberCount source
        | CoverageGlyphs glyphs -> int64 glyphs.Length
        | CoverageRanges ranges -> Seq.sumBy (fun (range: RangeRecord) -> max 0L (int64 (min range.Last 0xFFFFu) - int64 range.First + 1L)) ranges

    /// <summary>The coverage a reverse-chaining subtable holds for a neighbour, none when it asks nothing of it.</summary>
    /// <param name="subtable">The subtable.</param>
    /// <param name="neighbour">The neighbour.</param>
    /// <returns>The coverage, or none.</returns>
    let private reverseCoverage (subtable: SubstSubtable) neighbour =
        match subtable with
        | ReverseChainSingle (coverage, backtrack, lookahead, _) ->
            match neighbour with
            | HereNeighbour -> ValueSome coverage
            | BehindNeighbour -> (match backtrack.IsEmpty with | true -> ValueNone | false -> ValueSome backtrack[0])
            | after -> (match after - AheadNeighbour < lookahead.Length with | true -> ValueSome lookahead[after - AheadNeighbour] | false -> ValueNone)
        | SingleDelta _ | SingleList _ | Multiple _ | Alternate _ | LigatureSubst _ | SubstContext _ | SubstChainContext _ | SubstPending _ -> ValueNone

    /// <summary>What a subtable of a reverse-chaining lookup asks of one neighbour, one entry for each glyph it takes there.</summary>
    /// <param name="subtables">The subtables.</param>
    /// <param name="slot">The subtable and the neighbour.</param>
    /// <returns>The entries.</returns>
    let private reverseEntries (subtables: ImmutableArray<SubtableAccel<SubstSubtable>>) slot =
        let index = slot / Neighbours
        let neighbour = slot % Neighbours
        match reverseCoverage subtables[index].Subtable neighbour with
        | ValueNone -> ImmutableArray.Empty
        | ValueSome coverage -> Sealed.map (fun glyph -> entry (otherPlace neighbour) glyph index) ((LookupGlyphs.coverageMembers coverage).AsSpan())

    /// <summary>The index of the subtables of a reverse-chaining lookup, each a rule.</summary>
    /// <param name="subtables">The subtables.</param>
    /// <returns>The index, or none.</returns>
    let ofReverse (subtables: ImmutableArray<SubtableAccel<SubstSubtable>>) =
        let members = Seq.sumBy (fun slot -> (match reverseCoverage subtables[slot / Neighbours].Subtable (slot % Neighbours) with | ValueSome coverage -> memberCount coverage | ValueNone -> 0L)) (seq { 0 .. subtables.Length * Neighbours - 1 })
        match members > MemberLimit with
        | true -> ValueNone
        | false -> ofEntries subtables.Length (Sealed.flatten (Sealed.init (subtables.Length * Neighbours) (reverseEntries subtables)))

    /// <summary>The index of a set that is matched one rule after the other.</summary>
    let private unindexed: SetIndex = lazy ValueNone

    /// <summary>The indexes of the rule sets of a subtable, each built when the set is first tried.</summary>
    /// <param name="indexOf">Builds the index of a set.</param>
    /// <param name="sets">The rule sets.</param>
    /// <returns>One index for each set, or nothing when no set has one.</returns>
    let private ofSets (indexOf: ImmutableArray<'R> -> RuleIndex voption) (sets: ImmutableArray<ImmutableArray<'R>>) =
        match Seq.exists (fun (rules: ImmutableArray<'R>) -> rules.Length > ScannedRules) sets with
        | false -> ImmutableArray<SetIndex>.Empty
        | true -> Sealed.map (fun (rules: ImmutableArray<'R>) -> match rules.Length > ScannedRules with | true -> lazy (indexOf rules) | false -> unindexed) (sets.AsSpan())

    /// <summary>The indexes of the rule sets of a context subtable.</summary>
    /// <param name="rules">The rules.</param>
    /// <returns>One index for each set, or nothing.</returns>
    let ofContext (rules: ContextRules) =
        match rules with
        | GlyphRules (_, sets) -> ofSets ofRules sets
        | ClassRules (_, _, sets, _) -> ofSets ofRules sets
        | CoverageRule _ -> ImmutableArray.Empty

    /// <summary>The indexes of the rule sets of a chained-context subtable.</summary>
    /// <param name="rules">The rules.</param>
    /// <returns>One index for each set, or nothing.</returns>
    let ofChain (rules: ChainRules) =
        match rules with
        | ChainGlyphRules (_, sets) -> ofSets ofChainRules sets
        | ChainClassRules (_, _, _, _, sets, _) -> ofSets ofChainRules sets
        | ChainCoverageRule _ -> ImmutableArray.Empty

    /// <summary>The indexes of the rule sets of a GSUB subtable.</summary>
    /// <param name="accel">The subtable.</param>
    /// <returns>One index for each set, or nothing.</returns>
    let private ofSubstSubtable (accel: SubtableAccel<SubstSubtable>) =
        match accel.Subtable with
        | SubstContext rules -> ofContext rules
        | SubstChainContext rules -> ofChain rules
        | SingleDelta _ | SingleList _ | Multiple _ | Alternate _ | LigatureSubst _ | ReverseChainSingle _ | SubstPending _ -> ImmutableArray.Empty

    /// <summary>The indexes of the rule sets of a GPOS subtable.</summary>
    /// <param name="accel">The subtable.</param>
    /// <returns>One index for each set, or nothing.</returns>
    let private ofPosSubtable (accel: SubtableAccel<PosSubtable>) =
        match accel.Subtable with
        | PosContext rules -> ofContext rules
        | PosChainContext rules -> ofChain rules
        | SinglePos _ | PairPosGlyphs _ | PairPosClasses _ | CursivePos _ | MarkBasePos _ | MarkLigPos _ | MarkMarkPos _ | PosPending _ -> ImmutableArray.Empty

    /// <summary>What is prepared for a lookup without subtables, and for a program that matches every rule in turn.</summary>
    let none =
        { Chains = ImmutableArray.Empty
          Sets = ImmutableArray.Empty
          Reverse = unindexed
          Seconds = ImmutableArray.Empty }

    /// <summary>What is prepared for a GSUB lookup.</summary>
    /// <param name="lookup">The lookup.</param>
    /// <returns>Its dense coverages and its indexes.</returns>
    let ofSubstLookup (lookup: LookupAccel<SubstSubtable>) =
        { Chains = ChainSets.ofLookup lookup.Subtables
          Sets = Sealed.map ofSubstSubtable (lookup.Subtables.AsSpan())
          Reverse = (match lookup.IsReverse && lookup.Subtables.Length > ScannedSubtables with | true -> lazy (ofReverse lookup.Subtables) | false -> unindexed)
          Seconds = LookupGlyphs.secondComponents lookup.Subtables }

    /// <summary>What is prepared for a GPOS lookup.</summary>
    /// <param name="lookup">The lookup.</param>
    /// <returns>Its dense coverages and its indexes.</returns>
    let ofPosLookup (lookup: LookupAccel<PosSubtable>) =
        { Chains = ChainSets.ofPosLookup lookup.Subtables
          Sets = Sealed.map ofPosSubtable (lookup.Subtables.AsSpan())
          Reverse = unindexed
          Seconds = ImmutableArray.Empty }

    /// <summary>The offset of a column that has no key.</summary>
    /// <param name="index">The index.</param>
    /// <param name="column">The column.</param>
    /// <returns>The offset of its first word.</returns>
    let inline private fixedColumn (index: RuleIndex) column = column * index.Words

    /// <summary>The offset of the column of a value at a place.</summary>
    /// <param name="index">The index.</param>
    /// <param name="place">The place.</param>
    /// <param name="value">The value.</param>
    /// <param name="otherwise">The column of a value no rule asks for there.</param>
    /// <returns>The offset of the column's first word.</returns>
    let private columnOf (index: RuleIndex) place (value: uint32) otherwise =
        let first = index.Starts[place]
        let found = MemoryExtensions.BinarySearch<uint32, uint32>(index.Keys.AsSpan().Slice(first, index.Starts[place + 1] - first), keyOf place value)
        match found >= 0 with
        | true -> fixedColumn index (FirstFree + Neighbours + first + found)
        | false -> fixedColumn index otherwise

    /// <summary>The columns before any glyph was looked at, which leave every rule.</summary>
    /// <param name="index">The index.</param>
    /// <returns>The columns.</returns>
    let every (index: RuleIndex) =
        let all = fixedColumn index EveryRule
        let no = fixedColumn index NoRule
        { Here = all; Behind = all; Input1 = no; Ahead1 = all; Input2 = no; Ahead2 = all; Input3 = no; Ahead3 = all; Input4 = no; Ahead4 = all }

    /// <summary>The columns after the current glyph was looked at.</summary>
    /// <param name="index">The index.</param>
    /// <param name="value">The glyph's value.</param>
    /// <param name="columns">The columns so far.</param>
    /// <returns>The columns.</returns>
    let here index value columns =
        { columns with Here = columnOf index (otherPlace HereNeighbour) value (FirstFree + HereNeighbour) }

    /// <summary>The columns after the glyph before the current one was looked at.</summary>
    /// <param name="index">The index.</param>
    /// <param name="value">The glyph's value.</param>
    /// <param name="columns">The columns so far.</param>
    /// <returns>The columns.</returns>
    let behind index value columns =
        { columns with Behind = columnOf index (otherPlace BehindNeighbour) value (FirstFree + BehindNeighbour) }

    /// <summary>The columns when no glyph before the current one can be matched.</summary>
    /// <param name="index">The index.</param>
    /// <param name="columns">The columns so far.</param>
    /// <returns>The columns.</returns>
    let nothingBehind index columns =
        { columns with Behind = fixedColumn index (FirstFree + BehindNeighbour) }

    /// <summary>Puts the two columns of a glyph after the current one in their place.</summary>
    /// <param name="offset">The glyph's distance from the one after the current one.</param>
    /// <param name="input">The column of the glyph as an input.</param>
    /// <param name="ahead">The column of the glyph as a lookahead.</param>
    /// <param name="columns">The columns so far.</param>
    /// <returns>The columns.</returns>
    let private place offset input ahead columns =
        match offset with
        | 0 -> { columns with Input1 = input; Ahead1 = ahead }
        | 1 -> { columns with Input2 = input; Ahead2 = ahead }
        | 2 -> { columns with Input3 = input; Ahead3 = ahead }
        | _ -> { columns with Input4 = input; Ahead4 = ahead }

    /// <summary>The columns after a glyph after the current one was looked at.</summary>
    /// <param name="index">The index.</param>
    /// <param name="offset">The glyph's distance from the one after the current one.</param>
    /// <param name="input">The glyph's value as an input.</param>
    /// <param name="ahead">The glyph's value as a lookahead.</param>
    /// <param name="columns">The columns so far.</param>
    /// <returns>The columns.</returns>
    let ahead index offset input ahead columns =
        let neighbour = AheadNeighbour + offset
        place offset (columnOf index (inputPlace neighbour) input NoRule) (columnOf index (otherPlace neighbour) ahead (FirstFree + neighbour)) columns

    /// <summary>The columns when no glyph from a distance on can be matched.</summary>
    /// <param name="index">The index.</param>
    /// <param name="offset">The first missing glyph's distance from the one after the current one.</param>
    /// <param name="columns">The columns so far.</param>
    /// <returns>The columns.</returns>
    [<TailCall>]
    let rec nothingAhead index offset columns =
        match offset < index.Ahead with
        | false -> columns
        | true -> nothingAhead index (offset + 1) (place offset (fixedColumn index NoRule) (fixedColumn index (FirstFree + AheadNeighbour + offset)) columns)

    /// <summary>The rules the columns leave, one word of them.</summary>
    /// <param name="index">The index.</param>
    /// <param name="columns">The columns.</param>
    /// <param name="word">The word.</param>
    /// <returns>One bit for each rule.</returns>
    let left (index: RuleIndex) (columns: RuleColumns) word =
        let bits = index.Bits.AsSpan().Slice word
        bits[columns.Here]
        &&& bits[columns.Behind]
        &&& (bits[columns.Input1] ||| bits[columns.Ahead1])
        &&& (bits[columns.Input2] ||| bits[columns.Ahead2])
        &&& (bits[columns.Input3] ||| bits[columns.Ahead3])
        &&& (bits[columns.Input4] ||| bits[columns.Ahead4])

    /// <summary>The first word from one on that has a rule the columns leave.</summary>
    /// <param name="index">The index.</param>
    /// <param name="columns">The columns.</param>
    /// <param name="word">The word to start at.</param>
    /// <returns>The word, or the number of words when no rule is left.</returns>
    [<TailCall>]
    let rec nextWord (index: RuleIndex) (columns: RuleColumns) word =
        match word < index.Words && left index columns word = 0UL with
        | true -> nextWord index columns (word + 1)
        | false -> word
