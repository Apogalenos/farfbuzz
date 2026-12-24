namespace Farfbuzz

open System
open System.Collections.Immutable
open System.Numerics

/// <summary>What the direct loop made of the substitutions of a line.</summary>
type internal DirectOutcome =
    | Refused = 0 // nothing was written, the general engine must run
    | Untouched = 1 // no substitution applies to the line
    | Changed = 2 // the substitutions were applied in place

/// <summary>The substitutions of a line of which no glyph is a mark or default ignorable, applied without the general engine: a lookup of rules that start at
/// one glyph, replace that glyph and look at the glyphs right before and after it is one loop over the line, and a ligature lookup is ruled out by one look at
/// every two neighbours. A line that needs any other lookup is left to the engine before anything is written.</summary>
[<RequireQualifiedAccess>]
module internal DirectLookups =
    /// <summary>The number of lookups of a map the loop knows, one for each bit of a glyph's word.</summary>
    [<Literal>]
    let Positions = 64

    /// <summary>The most rules a lookup of the loop may have.</summary>
    [<Literal>]
    let private MostRules = 8

    /// <summary>The most glyphs a rule of the loop may look at on one side.</summary>
    [<Literal>]
    let private LongestSide = 8

    /// <summary>The operations a glyph can cost in one lookup, above what one match charges for its flags and its nested lookup.</summary>
    [<Literal>]
    let private OpsPerGlyph = 32L

    /// <summary>The decision of a glyph a rule starts at and leaves alone.</summary>
    [<Literal>]
    let private LeftAlone = -1

    /// <summary>The decision of a glyph whose replacement is not one glyph.</summary>
    [<Literal>]
    let private NotSingle = Int32.MinValue

    /// <summary>Whether every subtable of a lookup is a single substitution.</summary>
    /// <param name="subtables">The subtables.</param>
    /// <param name="index">The next subtable.</param>
    /// <returns>True when all are.</returns>
    [<TailCall>]
    let rec private onlySingles (subtables: ImmutableArray<SubtableAccel<SubstSubtable>>) index =
        match index < subtables.Length with
        | false -> true
        | true ->
            match subtables[index].Subtable with
            | SingleDelta _ | SingleList _ -> onlySingles subtables (index + 1)
            | Multiple _ | Alternate _ | LigatureSubst _ | SubstContext _ | SubstChainContext _ | ReverseChainSingle _ | SubstPending _ -> false

    /// <summary>The decisions of a lookup of single substitutions for the glyphs of a set.</summary>
    /// <param name="font">The font.</param>
    /// <param name="subtables">The subtables.</param>
    /// <param name="missed">The decision of a glyph no subtable replaces.</param>
    /// <param name="covered">The glyphs.</param>
    /// <returns>The decisions, empty when there is no table for the glyphs.</returns>
    let private decisionsOf (font: Font) subtables missed covered =
        let gdef = font.Ot.Gdef.Value
        let hasGlyphClasses = Gdef.hasGlyphClasses gdef
        let decide glyph =
            let step = Engine.stepSubtables gdef hasGlyphClasses subtables 0 { Codepoint = glyph; Mask = 0u; Cluster = 0u; Var1 = 0u; Var2 = 0u } Unchecked.defaultof<GlyphProps>
            match step.Kind with
            | PerGlyphKind.Miss -> missed
            | PerGlyphKind.Replace -> int step.Glyph + 1
            | PerGlyphKind.Multiple | PerGlyphKind.Refused | _ -> NotSingle
        Sealed.directDecisions covered decide

    /// <summary>The decisions of a chained rule for the glyphs it starts at: what the lookup it applies to the glyph makes of it, or nothing when it has none.</summary>
    /// <param name="font">The font.</param>
    /// <param name="records">The records of the rule.</param>
    /// <param name="covered">The glyphs the rule starts at.</param>
    /// <returns>The decisions, empty for a rule the loop does not apply.</returns>
    let private chainedDecisions (font: Font) (records: ImmutableArray<LookupRecord>) covered =
        let lookups = font.Ot.Gsub.Value.Lookups
        match records.Length with
        | 0 -> Sealed.directDecisions covered (fun _ -> LeftAlone)
        | 1 when records[0].SequenceIndex = 0 && records[0].LookupListIndex < lookups.Length ->
            let nested = lookups[records[0].LookupListIndex].Value
            match onlySingles nested.Subtables 0 with
            | true -> decisionsOf font nested.Subtables LeftAlone covered
            | false -> Array.empty<int>
        | _ -> Array.empty<int>

    /// <summary>The rule of a chained-context subtable that starts at one glyph.</summary>
    /// <param name="font">The font.</param>
    /// <param name="subtable">The subtable.</param>
    /// <returns>The rule, or none for a subtable the loop does not apply.</returns>
    let private chainedRule (font: Font) (subtable: SubtableAccel<SubstSubtable>) =
        match subtable.Subtable, ChainSets.ofSubtable subtable with
        | SubstChainContext (ChainCoverageRule (_, _, _, records)), ValueSome sets when sets.InputSets.Length = 1 && sets.BacktrackSets.Length <= LongestSide && sets.LookaheadSets.Length <= LongestSide ->
            let decisions = chainedDecisions font records sets.FirstSet
            match decisions.Length > 0 && not (Array.contains NotSingle decisions) with
            | true -> ValueSome { RuleDecisions = decisions; RuleBefore = sets.BacktrackSets; RuleAfter = sets.LookaheadSets; RuleChained = true; RuleRecurses = not records.IsEmpty }
            | false -> ValueNone
        | _ -> ValueNone

    /// <summary>The rules of a lookup of chained contexts.</summary>
    /// <param name="font">The font.</param>
    /// <param name="subtables">The subtables.</param>
    /// <returns>The rules, empty for a lookup the loop does not apply.</returns>
    let private chainedRules font (subtables: ImmutableArray<SubtableAccel<SubstSubtable>>) =
        match subtables.Length <= MostRules with
        | false -> ImmutableArray<DirectRule>.Empty
        | true ->
            let rules = Sealed.map (chainedRule font) (subtables.AsSpan())
            match Seq.forall ValueOption.isSome rules with
            | true -> Sealed.map ValueOption.get (rules.AsSpan())
            | false -> ImmutableArray<DirectRule>.Empty

    /// <summary>The rule of a lookup of single substitutions.</summary>
    /// <param name="font">The font.</param>
    /// <param name="subtables">The subtables.</param>
    /// <param name="covered">The glyphs the lookup covers.</param>
    /// <returns>The rule alone, or nothing for a lookup without a table of decisions.</returns>
    let private singleRule font subtables covered =
        let decisions = decisionsOf font subtables 0 covered
        match decisions.Length > 0 && not (Array.contains NotSingle decisions) with
        | true -> Sealed.ofSpan (ReadOnlySpan [| { RuleDecisions = decisions; RuleBefore = ImmutableArray.Empty; RuleAfter = ImmutableArray.Empty; RuleChained = false; RuleRecurses = false } |])
        | false -> ImmutableArray<DirectRule>.Empty

    /// <summary>Whether a glyph that a lookup writes means nothing to the lookups after it: none starts at it, and none that a look at the line's glyphs
    /// ruled out could be ruled in by it.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <param name="glyphLookups">The lookups that cover each glyph.</param>
    /// <param name="position">The position of the lookup in the map.</param>
    /// <param name="glyph">The glyph.</param>
    /// <returns>True when the lookups after it need no second look.</returns>
    let private leavesLater (plan: OtShapePlan) (font: Font) (glyphLookups: ImmutableArray<uint64>) position (glyph: uint32) =
        let later = match glyph < uint32 glyphLookups.Length with | true -> glyphLookups[int glyph] >>> position >>> 1 | false -> 0UL
        let table = font.Ot.Gsub.Value
        let unread next =
            let second = table.Lookups[plan.Map.GsubLookups[next].LookupIndex].Value.SecondDigest
            Digest.isFull second || not (Digest.mayHaveCall glyph second)
        later = 0UL
        && Gdef.glyphProps font.Ot.Gdef.Value glyph &&& GlyphPropsBits.Mark = 0us
        && Seq.forall unread (seq { position + 1 .. plan.Map.GsubLookups.Length - 1 })

    /// <summary>The glyphs a decision table writes.</summary>
    /// <param name="rules">The rules.</param>
    /// <returns>The glyphs, each once.</returns>
    let private writtenBy (rules: ImmutableArray<DirectRule>) =
        rules
        |> Seq.collect (fun rule -> rule.RuleDecisions |> Seq.filter (fun decision -> decision > 0))
        |> Seq.distinct
        |> Seq.map (fun decision -> uint32 (decision - 1))

    /// <summary>Whether every subtable of a lookup is a ligature substitution.</summary>
    /// <param name="subtables">The subtables.</param>
    /// <param name="index">The next subtable.</param>
    /// <returns>True when all are.</returns>
    [<TailCall>]
    let rec private onlyLigatures (subtables: ImmutableArray<SubtableAccel<SubstSubtable>>) index =
        match index < subtables.Length with
        | false -> true
        | true ->
            match subtables[index].Subtable with
            | LigatureSubst _ -> onlyLigatures subtables (index + 1)
            | SingleDelta _ | SingleList _ | Multiple _ | Alternate _ | SubstContext _ | SubstChainContext _ | ReverseChainSingle _ | SubstPending _ -> false

    /// <summary>The ligatures of a subtable.</summary>
    /// <param name="accel">The subtable.</param>
    /// <returns>The ligatures, none for a subtable of another kind.</returns>
    let private ligaturesOf (accel: SubtableAccel<SubstSubtable>) =
        match accel.Subtable with
        | LigatureSubst (_, sets, _) -> Sealed.flatten sets
        | SingleDelta _ | SingleList _ | Multiple _ | Alternate _ | SubstContext _ | SubstChainContext _ | ReverseChainSingle _ | SubstPending _ -> ImmutableArray<Ligature>.Empty

    /// <summary>The second glyphs of the ligatures of a lookup.</summary>
    /// <param name="subtables">The subtables, all ligature substitutions.</param>
    /// <returns>The set, or none for a lookup with a ligature of one glyph.</returns>
    let private secondsOf (subtables: ImmutableArray<SubtableAccel<SubstSubtable>>) =
        let ligatures = Sealed.flatten (Sealed.map ligaturesOf (subtables.AsSpan()))
        match Seq.exists (fun ligature -> GsubTables.ligCount ligature <= 1) ligatures with
        | true -> ValueNone
        | false ->
            let seconds = Sealed.map (fun (ligature: Ligature) -> ligature.Components[0]) (ligatures.AsSpan())
            let words = Sealed.denseOfAny (seconds.AsSpan())
            ValueSome words

    /// <summary>Works out what the loop can do with a lookup.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <param name="lookupCovered">The glyphs each lookup of the table covers.</param>
    /// <param name="glyphLookups">The lookups that cover each glyph.</param>
    /// <param name="position">The position of the lookup in the map.</param>
    /// <returns>What it can do.</returns>
    let private compile (plan: OtShapePlan) (font: Font) (lookupCovered: ImmutableArray<ImmutableArray<uint64>>) glyphLookups position =
        let index = plan.Map.GsubLookups[position].LookupIndex
        let accel = font.Ot.Gsub.Value.Lookups[index].Value
        let skips = accel.Props &&& (LookupFlag.IgnoreBaseGlyphs ||| LookupFlag.IgnoreLigatures) <> 0u
        match skips || accel.IsReverse || accel.Subtables.IsEmpty with
        | true -> DirectRefused
        | false ->
            match accel.Subtables[0].Subtable with
            | LigatureSubst _ when onlyLigatures accel.Subtables 0 ->
                match secondsOf accel.Subtables with
                | ValueSome seconds -> DirectLigatures seconds
                | ValueNone -> DirectRefused
            | SingleDelta _ | SingleList _ | SubstChainContext _ ->
                let rules =
                    match onlySingles accel.Subtables 0 with
                    | true -> singleRule font accel.Subtables lookupCovered[index]
                    | false -> chainedRules font accel.Subtables
                match not rules.IsEmpty && Seq.forall (leavesLater plan font glyphLookups position) (writtenBy rules) with
                | true -> DirectRules rules
                | false -> DirectRefused
            | LigatureSubst _ | Multiple _ | Alternate _ | SubstContext _ | ReverseChainSingle _ | SubstPending _ -> DirectRefused

    /// <summary>What the loop can do with a lookup, worked out the first time a line needs it.</summary>
    /// <param name="shape">The plan.</param>
    /// <param name="plan">The OpenType plan.</param>
    /// <param name="font">The font.</param>
    /// <param name="position">The position of the lookup in the map.</param>
    /// <returns>What it can do.</returns>
    let private lookupAt (shape: ShapePlan) plan font position =
        match shape.GsubDirect.TryGet position with
        | ValueSome known -> known
        | ValueNone -> shape.GsubDirect.Set (position, compile plan font shape.GsubLookupCovered shape.GsubGlyphLookups position)

    /// <summary>The lookups among those that cover a glyph of a line that pass the gates of <c>hb_ot_map_t::apply</c> and may do something.</summary>
    /// <param name="shape">The plan.</param>
    /// <param name="plan">The OpenType plan.</param>
    /// <param name="font">The font.</param>
    /// <param name="digest">The digest of the line's glyphs.</param>
    /// <param name="infos">The glyphs of the line.</param>
    /// <param name="candidates">The positions left to look at.</param>
    /// <param name="applying">The positions found so far.</param>
    /// <returns>The positions of the lookups whose rules must be applied, or none when one is not a lookup of the loop.</returns>
    [<TailCall>]
    let rec private applyingFrom (shape: ShapePlan) (plan: OtShapePlan) (font: Font) digest (infos: ReadOnlySpan<GlyphInfo>) (candidates: uint64) (applying: uint64) =
        match candidates with
        | 0UL -> ValueSome applying
        | _ ->
            let position = BitOperations.TrailingZeroCount candidates
            let rest = candidates &&& (candidates - 1UL)
            let lookup = plan.Map.GsubLookups[position]
            let accel = font.Ot.Gsub.Value.Lookups[lookup.LookupIndex].Value
            match lookup.Mask &&& plan.Map.GlobalMask <> 0u && Digest.mayIntersectCall accel.LookupDigest digest && Digest.mayIntersectCall accel.SecondDigest digest with
            | false -> applyingFrom shape plan font digest infos rest applying
            | true ->
                match lookupAt shape plan font position with
                | DirectRules _ -> applyingFrom shape plan font digest infos rest (applying ||| (1UL <<< position))
                | DirectLigatures seconds when not (Sealed.anyPairOf shape.GsubGlyphLookups position seconds infos) -> applyingFrom shape plan font digest infos rest applying
                | DirectLigatures _ | DirectRefused -> ValueNone

    /// <summary>Applies the lookups at the given positions in the order of the map.</summary>
    /// <param name="shape">The plan.</param>
    /// <param name="glyphs">The font.</param>
    /// <param name="metrics">The bytes of the horizontal metrics.</param>
    /// <param name="level">The cluster level.</param>
    /// <param name="infos">The glyphs.</param>
    /// <param name="props">The glyph properties.</param>
    /// <param name="positions">The default positions.</param>
    /// <param name="count">The glyphs of the line.</param>
    /// <param name="applying">The positions left.</param>
    /// <param name="matched">Whether a rule matched so far.</param>
    /// <param name="maxOps">The operation budget left.</param>
    /// <returns>Whether a rule matched, and the operation budget left.</returns>
    [<TailCall>]
    let rec private applyFrom<'G when 'G : struct and 'G :> IDirectGlyphs> (shape: ShapePlan) (glyphs: 'G) (metrics: ReadOnlySpan<byte>) level infos props positions count (applying: uint64) matched maxOps =
        match applying with
        | 0UL -> struct (matched, maxOps)
        | _ ->
            let struct (hit, left) =
                match shape.GsubDirect.TryGet (BitOperations.TrailingZeroCount applying) with
                | ValueSome (DirectRules rules) -> Sealed.runDirectRules glyphs rules metrics infos props positions count level maxOps
                | ValueSome (DirectLigatures _) | ValueSome DirectRefused | ValueNone -> struct (false, maxOps)
            applyFrom shape glyphs metrics level infos props positions count (applying &&& (applying - 1UL)) (matched || hit) left

    /// <summary>Applies the substitutions of a line in place when every lookup that may apply is one the loop knows. The line is in the first elements of arrays the
    /// caller owns, with the default positions of its glyphs; every glyph carries the global mask and none is a mark or default ignorable. The glyphs, their
    /// properties and flags and the operation budget are those of the general engine, and the positions are the default positions of the new glyphs.</summary>
    /// <param name="shape">The plan.</param>
    /// <param name="plan">The OpenType plan.</param>
    /// <param name="font">The font.</param>
    /// <param name="admission">The look at the line's glyphs.</param>
    /// <param name="flags">The buffer flags.</param>
    /// <param name="level">The cluster level.</param>
    /// <param name="glyphs">What the loop needs of the font.</param>
    /// <param name="infos">The glyphs.</param>
    /// <param name="props">The glyph properties.</param>
    /// <param name="positions">The default positions.</param>
    /// <param name="count">The glyphs of the line.</param>
    /// <param name="maxOps">The operation budget of the line.</param>
    /// <returns>What became of the line, and the operation budget left.</returns>
    let tryApply<'G when 'G : struct and 'G :> IDirectGlyphs> (shape: ShapePlan) (plan: OtShapePlan) (font: Font) (admission: RunAdmission) (flags: BufferFlags) (level: ClusterLevel) (glyphs: 'G) (infos: GlyphInfo array) (props: GlyphProps array) (positions: GlyphPosition array) (count: int) (maxOps: int) =
        let budget = int64 maxOps >= OpsPerGlyph * int64 count * int64 Positions
        match admission.Known && budget && flags &&& BufferFlags.ProduceUnsafeToConcat = BufferFlags.Default with
        | false -> struct (DirectOutcome.Refused, maxOps)
        | true ->
            let applying = applyingFrom shape plan font admission.GlyphDigest (ReadOnlySpan<GlyphInfo>(infos, 0, count)) admission.Candidates 0UL
            match applying with
            | ValueNone -> struct (DirectOutcome.Refused, maxOps)
            | ValueSome 0UL -> struct (DirectOutcome.Untouched, maxOps)
            | ValueSome applying ->
                let struct (matched, left) = applyFrom shape glyphs (font.Ot.Hmtx.Value.Table.Span) level infos props positions count applying false maxOps
                struct ((match matched with | true -> DirectOutcome.Changed | false -> DirectOutcome.Untouched), left)
