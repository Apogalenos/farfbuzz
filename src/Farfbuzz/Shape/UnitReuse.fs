namespace Farfbuzz

open System
open System.Collections.Immutable

/// <summary>One line being put together from its units.</summary>
[<Struct; NoEquality; NoComparison>]
type internal UnitWork =
    { ShapePlan: ShapePlan
      OtPlan: OtShapePlan
      LineFont: Font
      Run: GlyphRun
      Table: UnitTable
      Whole: Memo<GsubWindow>  // all the substitutions as one window, for a plan without pauses
      Line: UnitLine }

/// <summary>Reuse of what the independent stretches of a line become. The proof of an Arabic or a Thai plan (<see cref="UnitProver"/>) says between which letters no
/// rule of any lookup can reach; that of a syllabic one (<see cref="SyllableProver"/>) where the shaper starts a new syllable, and which rules can still reach
/// across, whose pieces are glued. A line cut there is the glyphs of its pieces put side by side, so each piece, a unit, is shaped once and looked up after
/// that. What a piece can still tell those after it is the count of the glyphs, which moves the flags of HarfBuzz and is summed up for each lookup. A line, a
/// plan or a unit that any guard refuses is shaped the ordinary way.</summary>
[<RequireQualifiedAccess>]
module internal UnitReuse =
    /// <summary>The sizes of a font a plan keeps tables for.</summary>
    [<Literal>]
    let private Sizes = 4

    /// <summary>The characters of the longest stretch that is shaped as one when it has several units.</summary>
    [<Literal>]
    let private LongestStretch = 64

    /// <summary>The operations of one character, <c>HB_BUFFER_MAX_OPS_FACTOR</c>: a stretch of several units gets those of one, so that no unit takes more than
    /// its share of a line's.</summary>
    [<Literal>]
    let private OpsShare = 4096

    /// <summary>The glyphs of one character, <c>HB_BUFFER_MAX_LEN_FACTOR</c>, shared out as the operations are.</summary>
    [<Literal>]
    let private LenShare = 256

    /// <summary>The buffer flags a line may have: those that change nothing in a line that starts with a letter.</summary>
    let private servedFlags = BufferFlags.Bot ||| BufferFlags.Eot ||| BufferFlags.DoNotInsertDottedCircle

    /// <summary>The reuse of a plan, with no proof and no table yet: only a plan the proof may be made for has one.</summary>
    /// <param name="settings">How much the tables learn and when they are asked.</param>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <returns>The program, or none.</returns>
    let programWith settings (plan: OtShapePlan) (font: Font) =
        match UnitProver.serves plan font || SyllableProver.serves plan with
        | true -> ValueSome { Answer = Memo<ProofAnswer>(); Whole = Memo<GsubWindow>(); Tables = KeyedSlot<UnitMeasures, UnitTable>(Sizes); Settings = settings }
        | false -> ValueNone

    /// <summary>The reuse of a plan as every plan is made with it.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <returns>The program, or none.</returns>
    let program (plan: OtShapePlan) (font: Font) =
        let warmUp = match SyllableProver.serves plan with | true -> UnitGate.SyllableWarmUp | false -> UnitGate.ProofWarmUp
        programWith { Fill = UnitTableSize.Fill; WarmUp = warmUp; MostMissing = UnitGate.MostMissing } plan font

    /// <summary>Whether what is around a line changes nothing in it: nothing that joins around a line whose letters join, and anything around any other, whose shaper
    /// reads no context once the line starts with a letter.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="run">The line.</param>
    /// <returns>True when the line is shaped as without what is around it.</returns>
    let private standsAlone (plan: OtShapePlan) (run: GlyphRun) =
        match run.SegmentProperties.Script with
        | Scripts.Arabic -> Arabic.joinsNothing run.ContextBefore && Arabic.joinsNothing run.ContextAfter
        | _ -> SyllableProver.standsAlone plan run

    /// <summary>Whether a line may be put together from units: text as it was read, in the script and the direction of the plan, with nothing around it that changes it,
    /// with monotone clusters and the glyphs, limits and functions of a new buffer.</summary>
    /// <param name="plan">The plan, one the proof may be made for.</param>
    /// <param name="font">The font.</param>
    /// <param name="run">The line.</param>
    /// <returns>True when it may.</returns>
    let private takesLine (plan: OtShapePlan) (font: Font) (run: GlyphRun) =
        let monotone =
            match run.ClusterLevel with
            | MonotoneGraphemes | MonotoneCharacters -> true
            | Characters | Graphemes -> false
        run.Successful && monotone && not run.HavePositions && ValueOption.isNone font.Funcs
        && run.SegmentProperties.Direction = plan.Props.Direction && run.SegmentProperties.Script = plan.Props.Script && standsAlone plan run
        && run.Flags &&& ~~~servedFlags = BufferFlags.Default
        && run.Invisible = GlyphRun.empty.Invisible && run.NotFound = GlyphRun.empty.NotFound
        && run.MaxOps = GlyphRun.MaxOpsDefault && run.MaxLen = GlyphRun.MaxLenDefault

    /// <summary>The settings of a new table: once the proof is made, a further size of the font, or a further plan of the face, need not wait as long as the
    /// first.</summary>
    /// <param name="program">The plan's reuse.</param>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <returns>The settings.</returns>
    let private settingsOf (program: UnitProgram) (plan: OtShapePlan) (font: Font) =
        let known =
            match program.Answer.TryGet () with
            | ValueSome answer -> ValueSome answer
            | ValueNone when SyllableProver.serves plan -> SyllableProver.known plan font
            | ValueNone -> UnitProver.known plan font
        match known with
        | ValueSome _ -> { program.Settings with WarmUp = min program.Settings.WarmUp UnitGate.SizeWarmUp }
        | ValueNone -> program.Settings

    /// <summary>The table of the units a plan has learned for the measures of a font.</summary>
    /// <param name="program">The plan's reuse.</param>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <param name="level">The cluster level of the line.</param>
    /// <returns>The table.</returns>
    let internal tableOf (program: UnitProgram) (plan: OtShapePlan) (font: Font) level =
        let measures =
            { UnitMeasures.Tables = font.Ot
              AcrossScale = font.XScale
              UpScale = font.YScale
              AcrossPpem = font.XPpem
              UpPpem = font.YPpem
              Ptem = font.Ptem
              AcrossEmbolden = font.XEmbolden
              UpEmbolden = font.YEmbolden
              InPlace = font.EmboldenInPlace
              Slant = font.Slant
              Level = level
              Coords = font.Variations.Coords.Sealed }
        match program.Tables.TryFind measures with
        | ValueSome table -> table
        | ValueNone -> program.Tables.Add(measures, UnitTable(settingsOf program plan font))

    /// <summary>The proof of a plan, made the first time it is asked for.</summary>
    /// <param name="program">The plan's reuse.</param>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <returns>The answer, which has a proof unless the font is one none covers.</returns>
    let private proofOf (program: UnitProgram) (plan: OtShapePlan) (font: Font) =
        match program.Answer.TryGet () with
        | ValueSome answer -> answer
        | ValueNone when SyllableProver.serves plan -> program.Answer.Set (SyllableProver.kept plan font)
        | ValueNone -> program.Answer.Set (UnitProver.kept plan font)

    /// <summary>Whether the glyphs of a line come in the order of its characters.</summary>
    /// <param name="run">The line.</param>
    /// <returns>True for a line that runs left to right.</returns>
    let private runsForward (run: GlyphRun) =
        run.SegmentProperties.Direction = Ltr

    /// <summary>Shapes a stretch of a line by itself and learns its units.</summary>
    /// <param name="work">The line.</param>
    /// <param name="from">The first unit of the stretch.</param>
    /// <param name="upto">The unit after its last.</param>
    /// <returns>The shaped stretch, its characters numbered from zero, once every unit of it has its entry, or none.</returns>
    let private shapeStretch (work: UnitWork) from upto =
        let start = work.Line.Starts[from]
        let length = work.Line.Starts[upto] - start
        let share = match upto - from with | 1 -> length | _ -> 1
        let stretch = { work.Run with Infos = UnitKernel.lineOf (work.Run.Infos.AsSpan()) start length; Props = ImmutableArray.Empty; MaxOps = OpsShare * share; MaxLen = LenShare * share }
        let watch = StretchWatch(work.Line.Starts, from, upto)
        match GeneralLine.tryShapeStretch work.ShapePlan work.OtPlan work.LineFont work.Whole watch stretch with
        | ValueNone -> ValueNone
        | ValueSome (struct (shaped, taken)) ->
            match UnitKernel.learn work.Table work.Run.Infos work.Line (runsForward work.Run) from upto shaped.Infos shaped.Props shaped.Positions taken watch with
            | true -> ValueSome shaped
            | false -> ValueNone

    /// <summary>Shapes the units of a stretch one by one, up to the first that tells nothing even by itself, which is noted as such.</summary>
    /// <param name="work">The line.</param>
    /// <param name="from">The next unit.</param>
    /// <param name="upto">The unit after the last.</param>
    /// <returns>True when every unit has its entry.</returns>
    [<TailCall>]
    let rec private shapeEach (work: UnitWork) from upto =
        match from >= upto with
        | true -> true
        | false ->
            match shapeStretch work from (from + 1) with
            | ValueSome _ -> shapeEach work (from + 1) upto
            | ValueNone ->
                UnitKernel.refuse work.Table work.Run.Infos work.Line from
                false

    /// <summary>Shapes the units of a line the table does not hold, in stretches.</summary>
    /// <param name="work">The line.</param>
    /// <param name="unit">The next unit.</param>
    /// <returns>True when every unit of the line has its entry.</returns>
    [<TailCall>]
    let rec private fill (work: UnitWork) unit =
        match UnitKernel.missingFrom work.Line unit with
        | next when next >= work.Line.Units -> true
        | next ->
            let upto = UnitKernel.stretch work.Line next LongestStretch
            match (upto - next > 1 && ValueOption.isSome (shapeStretch work next upto)) || shapeEach work next upto with
            | true -> fill work upto
            | false -> false

    /// <summary>The shaped set of a line.</summary>
    /// <param name="run">The line.</param>
    /// <param name="infos">The glyphs.</param>
    /// <param name="props">Their properties.</param>
    /// <param name="positions">Their positions.</param>
    /// <returns>The set, whose other fields are those the ordinary route leaves.</returns>
    let private setOf (run: GlyphRun) infos props positions =
        { GlyphRun.setOf run with Infos = infos; Props = props; Positions = positions; HavePositions = true; ContentType = GlyphContent; ScratchFlags = ScratchFlags.Default; Serial = 0u }

    /// <summary>Puts a line together from its units, shaping first those the table does not hold.</summary>
    /// <param name="work">The line.</param>
    /// <returns>The shaped set, or none when a unit tells nothing by itself or the flags depend on what comes before them.</returns>
    let private joined (work: UnitWork) =
        match fill work 0 && not (UnitKernel.drifts work.Table work.Line) with
        | false -> ValueNone
        | true ->
            let struct (infos, props, positions) = UnitKernel.join (work.Run.Infos.AsSpan()) work.Line (runsForward work.Run)
            ValueSome (setOf work.Run infos props positions)

    /// <summary>Shapes a line some units of which the table does not hold: one that is a single stretch from its first unit to its last is the line already once
    /// it is shaped, and only taught to the table.</summary>
    /// <param name="work">The line.</param>
    /// <returns>The shaped set, or none when the line must be shaped the ordinary way.</returns>
    let private shapeMissing (work: UnitWork) =
        let units = work.Line.Units
        match UnitKernel.missingFrom work.Line 0 = 0 && UnitKernel.stretch work.Line 0 LongestStretch = units with
        | false -> joined work
        | true ->
            match shapeStretch work 0 units with
            | ValueSome shaped -> ValueSome (setOf work.Run (UnitKernel.renumbered (work.Run.Infos.AsSpan()) shaped.Infos) shaped.Props shaped.Positions)
            | ValueNone -> joined work

    /// <summary>Shapes a line whose units are known from the table, from the proof of the plan.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="otPlan">The ot plan.</param>
    /// <param name="font">The font.</param>
    /// <param name="run">The line.</param>
    /// <param name="table">The table.</param>
    /// <param name="program">The plan's reuse.</param>
    /// <param name="proof">The proof.</param>
    /// <returns>The shaped set, or none when the line must be shaped the ordinary way.</returns>
    let private shapeProved (plan: ShapePlan) (otPlan: OtShapePlan) (font: Font) (run: GlyphRun) (table: UnitTable) (program: UnitProgram) (proof: UnitProof) =
        let length = run.Infos.Length
        let line = table.Lend ()
        UnitKernel.cutInto { Plan = UnitProver.proverOf otPlan font proof } proof (run.Infos.AsSpan()) line
        let work = { ShapePlan = plan; OtPlan = otPlan; LineFont = font; Run = run; Table = table; Whole = program.Whole; Line = line }
        let missing =
            match line.Units with
            | 0 -> -1
            | _ -> UnitKernel.find table (run.Infos.AsSpan()) line
        let shaped =
            match missing with
            | 0 -> joined work
            | _ when missing > 0 && table.Repays(length, missing) -> shapeMissing work
            | _ -> ValueNone
        table.Return line
        table.Note(length, (match shaped with | ValueSome _ -> missing | ValueNone -> length))
        shaped

    /// <summary>Shapes a unit of a line of a syllabic writing by itself, with those glued to it, and learns what it becomes and what the rules see of it.</summary>
    /// <param name="work">The line.</param>
    /// <param name="proof">The proof.</param>
    /// <param name="unit">The unit.</param>
    /// <returns>True when a line may take the unit.</returns>
    let private learnAlone (work: UnitWork) (proof: CrossingProof) unit =
        let start = work.Line.Starts[unit]
        let length = work.Line.Starts[CrossingKernel.extent work.Line unit] - start
        let watch = proof.Lend ()
        let stretch = { work.Run with Infos = UnitKernel.lineOf (work.Run.Infos.AsSpan()) start length; Props = ImmutableArray.Empty; MaxOps = OpsShare * length; MaxLen = LenShare * length }
        let taken =
            match GeneralLine.tryShapeWatched work.ShapePlan work.OtPlan work.LineFont work.Whole watch stretch with
            | ValueSome shaped -> CrossingKernel.learn work.Table work.Run.Infos work.Line unit shaped.Infos shaped.Props shaped.Positions watch
            | ValueNone ->
                CrossingKernel.refuse work.Table work.Run.Infos work.Line unit
                false
        proof.Return watch
        taken

    /// <summary>Learns the units of a line the table does not hold, one after the other.</summary>
    /// <param name="work">The line.</param>
    /// <param name="proof">The proof.</param>
    /// <param name="unit">The next unit.</param>
    /// <returns>True when every unit from there on has an entry a line may take.</returns>
    [<TailCall>]
    let rec private learnFrom (work: UnitWork) proof unit =
        match UnitKernel.missingFrom work.Line unit with
        | next when next >= work.Line.Units -> true
        | next ->
            let taken =
                match CrossingKernel.look work.Table work.Run.Infos work.Line next with
                | null -> learnAlone work proof next
                | entry -> not entry.Sensitive
            match taken with
            | true -> learnFrom work proof (next + 1)
            | false -> false

    /// <summary>Glues the units of a line until no rule can reach from one to another, learning what the table does not hold.</summary>
    /// <param name="work">The line.</param>
    /// <param name="proof">The proof.</param>
    /// <param name="unit">The unit from which on they are tested.</param>
    /// <returns>True when the line can be put together.</returns>
    [<TailCall>]
    let rec private settled (work: UnitWork) (proof: CrossingProof) unit =
        match CrossingKernel.clash proof.Rules work.Line unit with
        | head when head < 0 -> true
        | head ->
            match learnFrom work proof head with
            | true -> settled work proof head
            | false -> false

    /// <summary>Shapes a line of a syllabic writing whose pieces are known from the table: the line is cut between the syllables, the pieces a rule can reach across are
    /// glued, and what the table does not hold is shaped by itself.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="otPlan">The ot plan.</param>
    /// <param name="font">The font.</param>
    /// <param name="run">The line.</param>
    /// <param name="table">The table.</param>
    /// <param name="program">The plan's reuse.</param>
    /// <param name="proof">The proof.</param>
    /// <returns>The shaped set, or none when the line must be shaped the ordinary way.</returns>
    let private shapeCrossing (plan: ShapePlan) (otPlan: OtShapePlan) (font: Font) (run: GlyphRun) (table: UnitTable) (program: UnitProgram) (proof: CrossingProof) =
        let length = run.Infos.Length
        let line = table.Lend ()
        CrossingKernel.cutInto proof.Cuts (run.Infos.AsSpan()) line
        let work = { ShapePlan = plan; OtPlan = otPlan; LineFont = font; Run = run; Table = table; Whole = program.Whole; Line = line }
        let repays missing = missing = 0 || (missing > 0 && table.Repays(length, missing))
        let missing =
            match line.Units with
            | 0 -> -1
            | _ -> UnitKernel.find table (run.Infos.AsSpan()) line
        let glued =
            match repays missing && learnFrom work proof 0 with
            | true -> CrossingKernel.glue table run.Infos line
            | false -> -1
        let shaped =
            match glued >= 0 && repays (missing + glued) && learnFrom work proof 0 && settled work proof 0 && not (CrossingKernel.breaksAlike line) && not (UnitKernel.drifts table line) with
            | true ->
                let struct (infos, props, positions) = UnitKernel.join (run.Infos.AsSpan()) line (runsForward run)
                ValueSome (setOf run infos props positions)
            | false -> ValueNone
        table.Return line
        table.Note(length, (match shaped with | ValueSome _ -> min length (missing + glued) | ValueNone -> length))
        shaped

    /// <summary>Shapes a line from the units of a table, once the plan's proof is there.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="otPlan">The ot plan.</param>
    /// <param name="font">The font.</param>
    /// <param name="run">The line, one the units may serve.</param>
    /// <param name="table">The table.</param>
    /// <param name="program">The plan's reuse.</param>
    /// <returns>The shaped set, or none when the line must be shaped the ordinary way.</returns>
    let private shapeFrom (plan: ShapePlan) (otPlan: OtShapePlan) (font: Font) (run: GlyphRun) (table: UnitTable) (program: UnitProgram) =
        let answer = proofOf program otPlan font
        match answer.Proven, answer.Crossing with
        | ValueSome proof, _ -> shapeProved plan otPlan font run table program proof
        | ValueNone, ValueSome proof when run.Flags &&& BufferFlags.DoNotInsertDottedCircle = BufferFlags.Default -> shapeCrossing plan otPlan font run table program proof
        | ValueNone, _ -> ValueNone

    /// <summary>Shapes a line from the units of its plan. The line is only read, so that a caller may shape it the ordinary way after a refusal.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="otPlan">The ot plan.</param>
    /// <param name="font">The font.</param>
    /// <param name="run">The line, not empty.</param>
    /// <returns>The shaped set, or none when the line must be shaped the ordinary way.</returns>
    let tryShape (plan: ShapePlan) (otPlan: OtShapePlan) (font: Font) (run: GlyphRun) =
        match plan.Units with
        | ValueNone -> ValueNone
        | ValueSome program ->
            match takesLine otPlan font run with
            | false -> ValueNone
            | true ->
                let table = tableOf program otPlan font run.ClusterLevel
                match table.Admits run.Infos.Length with
                | false -> ValueNone
                | true -> shapeFrom plan otPlan font run table program
