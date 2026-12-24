namespace Farfbuzz

open System
open System.Collections.Immutable

/// <summary>What the machine of a shaper says of the characters of a line: the category it gives each, and the categories it can take into a syllable right after each
/// category, a bit for each.</summary>
[<NoEquality; NoComparison>]
type internal SyllableMachine =
    { Category: uint32 -> byte
      Followers: uint64 array }

/// <summary>What a character does at a boundary before it: the categories it can start with, and whether it joins a letter before it.</summary>
[<Struct>]
type internal BoundaryClass =
    { Starts: uint64
      Joining: bool }

/// <summary>The proof of a plan of a syllabic writing, one whose shaper works syllable by syllable or that has no shaping but its lookups: where its lines can be cut
/// before any glyph is known, which is between two characters the shaper never takes into one syllable, and the rules of the lookups that are not
/// confined to a syllable, by which the pieces are tested against each other once each was shaped by itself.</summary>
[<RequireQualifiedAccess>]
module internal SyllableProver =
    /// <summary>The categories of a machine a word of bits has room for.</summary>
    [<Literal>]
    let private Categories = 64

    /// <summary>The most classes of characters a boundary tells apart, one bit being that of the attached ones.</summary>
    [<Literal>]
    let private MostClasses = 63

    /// <summary>The most blocks of characters a table can number in a byte.</summary>
    [<Literal>]
    let private MostBlocks = 255

    /// <summary>U+2044, the fraction slash, whose digits take features of their own.</summary>
    [<Literal>]
    let private FractionSlash = 0x2044u

    /// <summary>U+0020, the space.</summary>
    [<Literal>]
    let private Space = 0x20u

    /// <summary>The ranges of characters every line is served beside those of its script: Latin-1, the punctuation of Arabic, the dandas and digits of Devanagari,
    /// general punctuation, currency signs and the dotted circle.</summary>
    let private sharedRanges : ImmutableArray<struct (uint32 * uint32)> =
        Sealed.ofSpan (ReadOnlySpan [| struct (0x0000u, 0x00FFu); struct (0x0600u, 0x061Fu); struct (0x0960u, 0x096Fu); struct (0x2000u, 0x206Fu); struct (0x20A0u, 0x20CFu); struct (0x25C0u, 0x25CFu) |])

    /// <summary>Whether a transition takes the character it reads into the syllable, and does not end the syllable before it.</summary>
    /// <param name="machine">The machine.</param>
    /// <param name="transition">The transition.</param>
    /// <returns>True when it takes it.</returns>
    let private consumes (machine: RagelMachine) transition =
        let stays (ops: ImmutableArray<RagelOp>) =
            Seq.forall (fun op -> match op with | PBack | PFromTe | TeFromP -> false | TsFromP | TsReset | TeFromNextP | ActSet _ | FoundSyllable _ -> true) ops
        match machine.Actions[int machine.TransActions[transition]] with
        | NoAction -> true
        | Ops ops -> stays ops
        | ActSwitch byAct -> Seq.exists (fun (ops: ImmutableArray<RagelOp>) -> not ops.IsDefaultOrEmpty && stays ops) byAct

    /// <summary>The state a machine goes to when it takes a character.</summary>
    /// <param name="machine">The machine.</param>
    /// <param name="state">The state.</param>
    /// <param name="category">The category of the character.</param>
    /// <returns>The state, or a negative number when the character is not taken.</returns>
    let private targetOf (machine: RagelMachine) state category =
        let low = int machine.TransKeys[2 * state]
        let span = int machine.KeySpans[state]
        let slot = match span > 0 && low <= category && category <= int machine.TransKeys[2 * state + 1] with | true -> category - low | false -> span
        let transition = int machine.Indicies[int machine.IndexOffsets[state] + slot]
        match consumes machine transition with
        | true -> int machine.TransTargs[transition]
        | false -> -1

    /// <summary>Reads a machine.</summary>
    /// <param name="machine">The machine.</param>
    /// <param name="category">The category of a character.</param>
    /// <returns>What it says of the characters.</returns>
    let private read (machine: RagelMachine) category =
        let targets = Array.init (machine.KeySpans.Length * Categories) (fun at -> targetOf machine (at / Categories) (at % Categories))
        { Category = category; Followers = CrossingKernel.followers targets machine.Start }

    /// <summary>The machine of the Indic shaper.</summary>
    let private indicMachine = lazy (read IndicMachine.machine IndicTable.category)

    /// <summary>The machine of the Khmer shaper.</summary>
    let private khmerMachine = lazy (read KhmerMachine.machine IndicTable.category)

    /// <summary>The machine of the Myanmar shaper.</summary>
    let private myanmarMachine = lazy (read MyanmarMachine.machine IndicTable.category)

    /// <summary>The machine of the Universal Shaping Engine.</summary>
    let private useMachine = lazy (read UseMachine.machine UseTable.category)

    /// <summary>What a shaper without syllables says: nothing comes after anything.</summary>
    let private noMachine = { Category = (fun _ -> 0uy); Followers = Array.zeroCreate Categories }

    /// <summary>The joining of a plan of the Universal Shaping Engine: that of a script whose letters join, without the fallback shaping and <c>stch</c>, or none for a
    /// script whose letters do not in a font without the features of the ends of words, whose forms a syllable gives the one before it.</summary>
    /// <param name="universal">The plan's data.</param>
    /// <returns>Whether letters join, or none when the plan is not one the proof covers.</returns>
    let private joiningOf (universal: UsePlan) =
        match universal.Arabic with
        | ValueSome arabic when arabic.DoFallback || arabic.HasStch -> ValueNone
        | ValueSome _ -> ValueSome true
        | ValueNone when Seq.forall (fun mask -> mask = 0u) universal.TopographicalMasks -> ValueSome false
        | ValueNone -> ValueNone

    /// <summary>Whether the default shaper has lines of a script to cut: those of Thaana, and of a script that has a shaper of its own in a font without a table for
    /// it.</summary>
    /// <param name="script">The script.</param>
    /// <returns>True when it has.</returns>
    let private hasMarks script =
        script = Scripts.Thaana || Categorize.shaper script (Script.horizontalDirection script) Tags.Max <> DefaultShaper

    /// <summary>Whether the letters of the lines of a plan join, for a plan of a syllabic writing.</summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The answer, or none when the plan is not one the proof covers.</returns>
    let private writingOf (plan: OtShapePlan) =
        match plan.Shaper.Kind, plan.Data with
        | UseShaper, UseData universal -> joiningOf universal
        | (IndicShaper | KhmerShaper | MyanmarShaper), _ -> ValueSome false
        | ThaiShaper, _ when plan.Props.Script = Scripts.Lao -> ValueSome false
        | DefaultShaper, _ when hasMarks plan.Props.Script -> ValueSome false
        | (UseShaper | ThaiShaper | DefaultShaper | DumberShaper | ArabicShaper | HangulShaper | HebrewShaper | MyanmarZawgyiShaper), _ -> ValueNone

    /// <summary>Whether the proof may be made for a plan: one of a syllabic writing in its own direction, whose lookups are all there is to its glyphs and
    /// positions.</summary>
    /// <param name="plan">The plan.</param>
    /// <returns>True when it may.</returns>
    let serves (plan: OtShapePlan) =
        ValueOption.isSome (writingOf plan) && plan.Props.Direction = Script.horizontalDirection plan.Props.Script && UnitProver.onlyLookups plan

    /// <summary>Whether what is around a line changes nothing in it: nothing that joins around one whose letters join.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="run">The line.</param>
    /// <returns>True when the line is shaped as without what is around it.</returns>
    let standsAlone (plan: OtShapePlan) (run: GlyphRun) =
        match writingOf plan with
        | ValueSome true -> Arabic.joinsNothing run.ContextBefore && Arabic.joinsNothing run.ContextAfter
        | ValueSome false | ValueNone -> true

    /// <summary>The machine of a plan's shaper.</summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The machine.</returns>
    let private machineOf (plan: OtShapePlan) =
        match plan.Shaper.Kind with
        | IndicShaper -> indicMachine.Value
        | KhmerShaper -> khmerMachine.Value
        | MyanmarShaper -> myanmarMachine.Value
        | UseShaper -> useMachine.Value
        | DefaultShaper | DumberShaper | ArabicShaper | ThaiShaper | HangulShaper | HebrewShaper | MyanmarZawgyiShaper -> noMachine

    /// <summary>Whether a pre-base matra asks what comes before its syllable: in a plan of the Indic shaper with the feature for initial forms.</summary>
    /// <param name="plan">The plan.</param>
    /// <returns>True when it does.</returns>
    let private asksBefore (plan: OtShapePlan) =
        match plan.Data with
        | IndicData indic -> indic.InitMask <> 0u
        | NoShaperData | HangulData _ | KhmerData _ | UseData _ | ArabicData _ -> false

    /// <summary>A character and the first parts of what it decomposes to, all the way down, one of which the shaper meets at its start.</summary>
    /// <param name="codepoint">The character.</param>
    /// <param name="found">The parts so far.</param>
    /// <returns>The parts.</returns>
    [<TailCall>]
    let rec private firstParts codepoint (found: uint32 list) =
        match Unicode.decompose codepoint with
        | ValueNone -> codepoint :: found
        | ValueSome (struct (first, _)) -> firstParts first (codepoint :: found)

    /// <summary>A character and the last parts of what it decomposes to, one of which the shaper meets at its end.</summary>
    /// <param name="codepoint">The character.</param>
    /// <param name="found">The parts so far.</param>
    /// <returns>The parts.</returns>
    [<TailCall>]
    let rec private lastParts codepoint (found: uint32 list) =
        match Unicode.decompose codepoint with
        | ValueNone -> codepoint :: found
        | ValueSome (struct (first, 0u)) -> lastParts first (codepoint :: found)
        | ValueSome (struct (_, second)) -> lastParts second (codepoint :: found)

    /// <summary>The categories of some characters, a bit for each.</summary>
    /// <param name="machine">The machine.</param>
    /// <param name="codepoints">The characters.</param>
    /// <returns>The bits.</returns>
    let private categoriesOf (machine: SyllableMachine) (codepoints: uint32 list) =
        List.fold (fun found codepoint -> found ||| (1UL <<< int (machine.Category codepoint))) 0UL codepoints

    /// <summary>The categories that can come into a syllable right after one of some characters.</summary>
    /// <param name="machine">The machine.</param>
    /// <param name="codepoints">The characters.</param>
    /// <returns>The bits.</returns>
    let private followersOf (machine: SyllableMachine) (codepoints: uint32 list) =
        List.fold (fun found codepoint -> found ||| machine.Followers[int (machine.Category codepoint)]) 0UL codepoints

    /// <summary>Whether a character stays with the one before it: a mark, a default ignorable or a sara am, which the shaper splits and moves over the marks before
    /// it.</summary>
    /// <param name="codepoint">The character.</param>
    /// <returns>True when no boundary comes before it.</returns>
    let private isAttached codepoint =
        UnicodeProps.isMark (Unicode.generalCategory codepoint) || Unicode.isDefaultIgnorable codepoint || Thai.isSaraAm codepoint

    /// <summary>Whether a character is one after which a pre-base matra takes no initial form: a letter, a mark, a format character or one with no category of its
    /// own.</summary>
    /// <param name="codepoint">The character.</param>
    /// <returns>True for such a character.</returns>
    let private isLetter codepoint =
        match Unicode.generalCategory codepoint with
        | Format | Unassigned | PrivateUse | Surrogate | LowercaseLetter | ModifierLetter | OtherLetter | TitlecaseLetter | UppercaseLetter | SpacingMark | EnclosingMark
        | NonSpacingMark -> true
        | Control | DecimalNumber | LetterNumber | OtherNumber | ConnectPunctuation | DashPunctuation | ClosePunctuation | FinalPunctuation | InitialPunctuation
        | OtherPunctuation | OpenPunctuation | CurrencySymbol | ModifierSymbol | MathSymbol | OtherSymbol | LineSeparator | ParagraphSeparator | SpaceSeparator -> false

    /// <summary>Whether a line with a character is served. A default ignorable is only where the font has a space to put for it, since one that is deleted gives its
    /// cluster to a neighbour, and a mark is not when the joining does not look through it.</summary>
    /// <param name="joining">Whether the letters of the line join.</param>
    /// <param name="spaced">Whether the font has a space.</param>
    /// <param name="codepoint">The character.</param>
    /// <returns>True when it is.</returns>
    let private isServed joining spaced codepoint =
        not (codepoint = FractionSlash || Unicode.isExtendedPictographic codepoint)
        && (spaced || not (Unicode.isDefaultIgnorable codepoint))
        && (isAttached codepoint || not (Thai.isAboveBaseMark codepoint))
        && (not joining || UnitProver.kindOf codepoint <> 0uy)

    /// <summary>Whether a character joins the letters beside it.</summary>
    /// <param name="joining">Whether the letters of the line join.</param>
    /// <param name="side">The side, <see cref="LetterKind.JoinsBefore"/> or <see cref="LetterKind.JoinsAfter"/>.</param>
    /// <param name="codepoint">The character.</param>
    /// <returns>True when it does at that side.</returns>
    let private joins joining side codepoint =
        joining && UnitProver.kindOf codepoint &&& side <> 0uy

    /// <summary>What a character does at a boundary before it.</summary>
    /// <param name="machine">The machine.</param>
    /// <param name="joining">Whether the letters of the line join.</param>
    /// <param name="codepoint">The character.</param>
    /// <returns>Its class.</returns>
    let private classOf machine joining codepoint =
        { Starts = categoriesOf machine (firstParts codepoint []); Joining = joins joining LetterKind.JoinsBefore codepoint }

    /// <summary>The classes no boundary lies between a character and.</summary>
    /// <param name="machine">The machine.</param>
    /// <param name="joining">Whether the letters of the line join.</param>
    /// <param name="classes">The classes.</param>
    /// <param name="codepoint">The character.</param>
    /// <returns>A bit for each, that of the attached characters among them; every one after a default ignorable.</returns>
    let private followsOf machine joining (classes: BoundaryClass array) codepoint =
        let taken = followersOf machine (lastParts codepoint [])
        let joined = joins joining LetterKind.JoinsAfter codepoint
        let bitOf at (following: BoundaryClass) = match taken &&& following.Starts <> 0UL || (joined && following.Joining) with | true -> 1UL <<< at | false -> 0UL
        match Unicode.isDefaultIgnorable codepoint with
        | true -> UInt64.MaxValue
        | false -> Array.fold (|||) (1UL <<< int CutColumn.Attached) (Array.mapi bitOf classes)

    /// <summary>The byte of a character, <see cref="CutColumn"/>.</summary>
    /// <param name="classes">The classes.</param>
    /// <param name="own">The class of the character, none for an attached one.</param>
    /// <param name="codepoint">The character.</param>
    /// <returns>The byte.</returns>
    let private columnOf (classes: BoundaryClass array) own codepoint =
        let isPreBase part = IndicTable.position part = IndicPosition.PosPreM
        let column = match own with | ValueSome held -> byte (Array.IndexOf(classes, held)) | ValueNone -> CutColumn.Attached
        let preBase = match List.exists isPreBase (firstParts codepoint []) with | true -> CutColumn.PreBase | false -> 0uy
        column ||| preBase ||| (match isLetter codepoint with | true -> CutColumn.Letter | false -> 0uy)

    /// <summary>Whether a block has a character of a script.</summary>
    /// <param name="script">The script.</param>
    /// <param name="codepoint">The next character.</param>
    /// <param name="last">The last character of the block.</param>
    /// <returns>True when it has.</returns>
    [<TailCall>]
    let rec private isOwn script codepoint last =
        match Unicode.script codepoint = script with
        | true -> true
        | false when codepoint = last -> false
        | false -> isOwn script (codepoint + 1u) last

    /// <summary>The served blocks from one on.</summary>
    /// <param name="script">The script.</param>
    /// <param name="isShared">Whether a block is served in the lines of every script.</param>
    /// <param name="first">The first character of the next block.</param>
    /// <param name="found">Those so far, the last first.</param>
    /// <returns>The first character of each block, the last first.</returns>
    [<TailCall>]
    let rec private blocksFrom script (isShared: uint32 -> bool) first (found: uint32 list) =
        match first < SyllableCuts.End with
        | false -> found
        | true ->
            let next = first + uint32 UnitProof.BlockSize
            match isOwn script first (next - 1u) || isShared first with
            | true -> blocksFrom script isShared next (first :: found)
            | false -> blocksFrom script isShared next found

    /// <summary>The blocks of characters served in the lines of a script: those that have a character of the script and the shared ones.</summary>
    /// <param name="script">The script.</param>
    /// <returns>The first character of each block.</returns>
    let private blocksOf script =
        let isShared first = Seq.exists (fun (struct (low, high)) -> first >= low && first <= high) sharedRanges
        blocksFrom script isShared 0u [] |> List.rev |> List.toArray

    /// <summary>Whether no two blocks have the same sixteen low bits, by which a table tells characters apart.</summary>
    /// <param name="blocks">The first character of each block.</param>
    /// <returns>True when none have.</returns>
    let private areApart (blocks: uint32 array) =
        Array.length (Array.distinctBy uint16 blocks) = blocks.Length

    /// <summary>Where the lines of a plan can be cut.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <param name="joining">Whether the letters of the line join.</param>
    /// <returns>The cuts, or none when the script has more characters or classes of them than a table tells apart.</returns>
    let private cutsOf (plan: OtShapePlan) (font: Font) joining =
        let blocks = blocksOf plan.Props.Script
        let machine = machineOf plan
        let spaced = ValueOption.isSome (Font.nominalGlyph font Space)
        let characterAt slot = blocks[slot / UnitProof.BlockSize - 1] + uint32 (slot % UnitProof.BlockSize)
        let ofSlot none (act: uint32 -> 'T) slot = match slot < UnitProof.BlockSize with | true -> none | false -> act (characterAt slot)
        let slots = (blocks.Length + 1) * UnitProof.BlockSize
        let served = Array.init slots (ofSlot false (isServed joining spaced))
        let ownOf codepoint = match isAttached codepoint with | true -> ValueNone | false -> ValueSome (classOf machine joining codepoint)
        let own = Array.init slots (fun slot -> match served[slot] with | true -> ofSlot ValueNone ownOf slot | false -> ValueNone)
        let classes = own |> Array.choose (fun held -> match held with | ValueSome held -> Some held | ValueNone -> None) |> Array.distinct
        match blocks.Length <= MostBlocks && classes.Length <= MostClasses && areApart blocks with
        | false -> ValueNone
        | true ->
            let numbers = Array.zeroCreate<byte> (int SyllableCuts.End / UnitProof.BlockSize)
            let numbered = Array.mapi (fun block _ -> byte (Array.BinarySearch(blocks, uint32 (block * UnitProof.BlockSize)) + 1 |> max 0)) numbers
            let columns = Array.init slots (fun slot -> ofSlot CutColumn.Attached (columnOf classes own[slot]) slot)
            let follows = Array.init slots (ofSlot 0UL (followsOf machine joining classes))
            ValueSome (SyllableCuts(numbered, served, columns, follows, asksBefore plan))

    /// <summary>The proof of a plan.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <returns>The proof, or none when the plan is one the proof does not cover.</returns>
    let create (plan: OtShapePlan) (font: Font) =
        let cuts =
            match serves plan, writingOf plan with
            | true, ValueSome joining -> cutsOf plan font joining
            | false, _ | true, ValueNone -> ValueNone
        match cuts with
        | ValueNone -> ValueNone
        | ValueSome cuts -> ValueOption.map (fun rules -> CrossingProof(cuts, rules)) (UnitProver.crossingRules plan font)

    /// <summary>The values of a proof's key before the lookups: the script, the count of the substitutions, whether a matra asks what is before it, and the script of
    /// the table the substitutions are from, which picks the shaper.</summary>
    [<Literal>]
    let private KeyHead = 4

    /// <summary>The bit of a lookup in a proof's key that says it is confined to a syllable, above every lookup's number.</summary>
    [<Literal>]
    let private ConfinedBit = 0x10000

    /// <summary>What the proof of a plan depends on beside the face.</summary>
    /// <param name="plan">The plan, one the proof may be made for.</param>
    /// <returns>The key.</returns>
    let private keyOf (plan: OtShapePlan) =
        let gsub = plan.Map.GsubLookups
        let gpos = plan.Map.GposLookups
        let named (lookup: LookupMap) = lookup.LookupIndex ||| (match lookup.PerSyllable with | true -> ConfinedBit | false -> 0)
        let valueAt index =
            match index - KeyHead with
            | _ when index = 0 -> int plan.Props.Script
            | _ when index = 1 -> gsub.Length
            | _ when index = 2 -> (match asksBefore plan with | true -> 1 | false -> 0)
            | _ when index = 3 -> int plan.Map.ChosenGsubScript
            | at when at < gsub.Length -> named gsub[at]
            | at -> named gpos[at - gsub.Length]
        { Positioning = false; Lookups = Sealed.init (KeyHead + gsub.Length + gpos.Length) valueAt }

    /// <summary>The proof another plan of the face that applies the same lookups was given.</summary>
    /// <param name="plan">The plan, one the proof may be made for.</param>
    /// <param name="font">The font.</param>
    /// <returns>The answer, or none when none was made yet.</returns>
    let known (plan: OtShapePlan) (font: Font) =
        font.Ot.UnitProofs.TryFind (keyOf plan)

    /// <summary>The proof of a plan, made once for the plans of a face that apply the same lookups and kept with the face.</summary>
    /// <param name="plan">The plan, one the proof may be made for.</param>
    /// <param name="font">The font.</param>
    /// <returns>The answer.</returns>
    let kept (plan: OtShapePlan) (font: Font) =
        let key = keyOf plan
        match font.Ot.UnitProofs.TryFind key with
        | ValueSome answer -> answer
        | ValueNone -> font.Ot.UnitProofs.Add(key, ProofAnswer(ValueNone, create plan font))
