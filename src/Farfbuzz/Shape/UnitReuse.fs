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
      Line: UnitLine }

/// <summary>Reuse of what the independent stretches of an Arabic line become. The proof of a plan (<see cref="UnitProver"/>) says between which letters no rule of
/// any lookup can reach; a line cut there is the glyphs of its pieces put side by side, so each piece, a unit, is shaped once and looked up
/// after that. A line, a plan or a unit that any guard refuses is shaped the ordinary way.</summary>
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

    /// <summary>The reuse of a plan, with no proof and no table yet: only an Arabic plan the proof may be made for has one.</summary>
    /// <param name="settings">How much the tables learn and when they are asked.</param>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <returns>The program, or none.</returns>
    let programWith settings (plan: OtShapePlan) (font: Font) =
        match UnitProver.serves plan font with
        | true -> ValueSome { Answer = Memo<ProofAnswer>(); Tables = KeyedSlot<UnitMeasures, UnitTable>(Sizes); Settings = settings }
        | false -> ValueNone

    /// <summary>The reuse of a plan as every plan is made with it.</summary>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <returns>The program, or none.</returns>
    let program (plan: OtShapePlan) (font: Font) =
        programWith { Fill = UnitTableSize.Fill; WarmUp = UnitGate.ProofWarmUp; MostMissing = UnitGate.MostMissing } plan font

    /// <summary>Whether a line may be put together from units: text as it was read, right to left in the Arabic script, with nothing around it that joins, with monotone
    /// clusters and the glyphs, limits and functions of a new buffer.</summary>
    /// <param name="font">The font.</param>
    /// <param name="run">The line.</param>
    /// <returns>True when it may.</returns>
    let private takesLine (font: Font) (run: GlyphRun) =
        let monotone =
            match run.ClusterLevel with
            | MonotoneGraphemes | MonotoneCharacters -> true
            | Characters | Graphemes -> false
        run.Successful && monotone && not run.HavePositions && ValueOption.isNone font.Funcs
        && run.SegmentProperties.Direction = Rtl && run.SegmentProperties.Script = Scripts.Arabic
        && Arabic.joinsNothing run.ContextBefore && Arabic.joinsNothing run.ContextAfter
        && run.Flags &&& ~~~servedFlags = BufferFlags.Default
        && run.Invisible = GlyphRun.empty.Invisible && run.NotFound = GlyphRun.empty.NotFound
        && run.MaxOps = GlyphRun.MaxOpsDefault && run.MaxLen = GlyphRun.MaxLenDefault

    /// <summary>The settings of a new table: once the proof is made, a further size of the font need not wait as long as the first.</summary>
    /// <param name="program">The plan's reuse.</param>
    /// <returns>The settings.</returns>
    let private settingsOf (program: UnitProgram) =
        match program.Answer.TryGet () with
        | ValueSome _ -> { program.Settings with WarmUp = min program.Settings.WarmUp UnitGate.SizeWarmUp }
        | ValueNone -> program.Settings

    /// <summary>The table of the units a plan has learned for the measures of a font.</summary>
    /// <param name="program">The plan's reuse.</param>
    /// <param name="font">The font.</param>
    /// <param name="level">The cluster level of the line.</param>
    /// <returns>The table.</returns>
    let internal tableOf (program: UnitProgram) (font: Font) level =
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
        | ValueNone -> program.Tables.Add(measures, UnitTable(settingsOf program))

    /// <summary>The proof of a plan, made the first time it is asked for.</summary>
    /// <param name="program">The plan's reuse.</param>
    /// <param name="plan">The plan.</param>
    /// <param name="font">The font.</param>
    /// <returns>The proof, or none when the font is one it does not cover.</returns>
    let private proofOf (program: UnitProgram) (plan: OtShapePlan) (font: Font) =
        match program.Answer.TryGet () with
        | ValueSome answer -> answer.Proven
        | ValueNone -> (program.Answer.Set (UnitProver.kept plan font)).Proven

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
        match GeneralLine.tryShapeStretch work.ShapePlan work.OtPlan work.LineFont stretch with
        | ValueNone -> ValueNone
        | ValueSome (struct (shaped, taken)) ->
            match UnitKernel.learn work.Table work.Run.Infos work.Line from upto shaped.Infos shaped.Props shaped.Positions taken with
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
    /// <returns>The shaped set, or none when a unit tells nothing by itself.</returns>
    let private joined (work: UnitWork) =
        match fill work 0 with
        | false -> ValueNone
        | true ->
            let struct (infos, props, positions) = UnitKernel.join (work.Run.Infos.AsSpan()) work.Line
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
    /// <param name="proof">The proof.</param>
    /// <returns>The shaped set, or none when the line must be shaped the ordinary way.</returns>
    let private shapeProved (plan: ShapePlan) (otPlan: OtShapePlan) (font: Font) (run: GlyphRun) (table: UnitTable) (proof: UnitProof) =
        let length = run.Infos.Length
        let line = table.Lend ()
        UnitKernel.cutInto { Plan = UnitProver.proverOf otPlan font proof } proof (run.Infos.AsSpan()) line
        let work = { ShapePlan = plan; OtPlan = otPlan; LineFont = font; Run = run; Table = table; Line = line }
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
            match takesLine font run with
            | false -> ValueNone
            | true ->
                let table = tableOf program font run.ClusterLevel
                match (match table.Admits run.Infos.Length with | true -> proofOf program otPlan font | false -> ValueNone) with
                | ValueNone -> ValueNone
                | ValueSome proof -> shapeProved plan otPlan font run table proof
