module Farfbuzz.Tests.Shape.UnitReuseTests

open System
open System.Collections.Immutable
open System.Linq
open Expecto
open FsCheck
open FsCheck.FSharp
open Farfbuzz
open Farfbuzz.Tests

/// <summary>The seed of the random lines, fixed so a failure replays.</summary>
[<Literal>]
let private Seed = 0x52555345UL

/// <summary>The lines each font draws, unless <c>UNIT_REUSE_CASES</c> asks for more.</summary>
let private caseCount =
    match Environment.GetEnvironmentVariable "UNIT_REUSE_CASES" with
    | null | "" -> 3000
    | text -> int text

/// <summary>The fonts: a Nastaliq, a Naskh of many ligatures, a plain Naskh, and a variable font.</summary>
let private fonts =
    [ "Nastaliq", "perf/fonts/NotoNastaliqUrdu-Regular.ttf"; "Amiri", "perf/fonts/Amiri-Regular.ttf"; "Harmattan", "test/subset/data/fonts/Harmattan-Regular.ttf"; "Estedad", "test/api/fonts/Estedad-VF.ttf" ]

/// <summary>A table that is asked from the first line on and never rests.</summary>
let private eager = { Fill = UnitTableSize.Fill; WarmUp = 0; MostMissing = 100 }

/// <summary>Generates a line of words of letters, some with vowel marks, joiners, tatweels, digits and Latin among them.</summary>
let private genLine =
    let range first last = Gen.choose (first, last)
    let codepoint =
        Gen.frequency
            [ 40, Gen.elements [ 0x0627; 0x0628; 0x062A; 0x062F; 0x0631; 0x0633; 0x0639; 0x0644; 0x0645; 0x0646; 0x0647; 0x0648; 0x06CC; 0x06A9 ]
              10, range 0x0621 0x064A
              4, range 0x0671 0x06D3
              5, range 0x064B 0x0655
              9, Gen.constant 0x20
              3, Gen.elements [ 0x200C; 0x200D; 0x0640 ]
              2, Gen.elements [ 0x0660; 0x06F5; 0x31; 0x41; 0x060C; 0x28; 0x5D0 ] ]
    gen {
        let! length = Gen.frequency [ 4, Gen.choose (1, 6); 6, Gen.choose (7, 40); 1, Gen.choose (60, 200) ]
        return! Gen.arrayOfLength length (Gen.map uint32 codepoint)
    }

/// <summary>The random lines of a font.</summary>
/// <param name="name">The font's name, which moves the seed.</param>
/// <returns>The lines.</returns>
let private linesOf (name: string) = Gen.sampleWithSeed (Rnd (Seed + uint64 (Seq.sumBy int name))) 30 caseCount genLine |> Seq.toArray

/// <summary>The run of a line in the Arabic script, right to left.</summary>
/// <param name="text">The code points.</param>
/// <returns>The run.</returns>
let private runOf (text: uint32 array) =
    GlyphRun.addCodepoints (ReadOnlySpan text) 0 text.Length GlyphRun.empty |> GlyphRun.withDirection Rtl |> GlyphRun.withScript Scripts.Arabic

/// <summary>The run of a line in the Thai script, left to right.</summary>
/// <param name="text">The code points.</param>
/// <returns>The run.</returns>
let private thaiRunOf (text: uint32 array) =
    GlyphRun.addCodepoints (ReadOnlySpan text) 0 text.Length GlyphRun.empty |> GlyphRun.withDirection Ltr |> GlyphRun.withScript Scripts.Thai

/// <summary>Generates a Thai line: consonants, vowels on every side of them, many a sara am, tone marks, digits, spaces, joiners and a little Latin.</summary>
let private genThaiLine =
    let range first last = Gen.choose (first, last)
    let codepoint =
        Gen.frequency
            [ 40, range 0x0E01 0x0E2E
              9, range 0x0E40 0x0E44
              9, Gen.elements [ 0x0E30; 0x0E32; 0x0E45; 0x0E46 ]
              9, Gen.constant 0x0E33
              9, Gen.elements [ 0x0E31; 0x0E34; 0x0E35; 0x0E36; 0x0E37; 0x0E38; 0x0E39; 0x0E3A ]
              9, range 0x0E47 0x0E4E
              6, Gen.constant 0x20
              2, Gen.elements [ 0x200B; 0x200C; 0x200D ]
              2, Gen.elements [ 0x0E51; 0x31; 0x41; 0x28; 0x0E3F ] ]
    gen {
        let! length = Gen.frequency [ 4, Gen.choose (1, 6); 6, Gen.choose (7, 40); 1, Gen.choose (60, 200) ]
        let! first = range 0x0E01 0x0E2E
        let! rest = Gen.arrayOfLength length codepoint
        return Array.map uint32 (Array.append [| first |] rest)
    }

/// <summary>The code points of a string.</summary>
/// <param name="text">The string.</param>
/// <returns>The code points.</returns>
let private codepoints (text: string) = text.EnumerateRunes() |> Seq.map (fun rune -> uint32 rune.Value) |> Seq.toArray

/// <summary>A font of the upstream files and its plan for lines of a kind with tables of given settings.</summary>
/// <param name="runOf">The run of a line.</param>
/// <param name="path">The path.</param>
/// <param name="settings">The settings.</param>
/// <returns>The font and the plan.</returns>
let private plannedFor (runOf: uint32 array -> GlyphRun) path settings =
    let font = Font.create (Face.create (UpstreamFiles.read path) 0u)
    match ShapePlan.create font (GlyphRun.segmentProperties (runOf [||])) ImmutableArray.Empty ValueNone with
    | Error error -> failtest $"no plan: {error}"
    | Ok plan -> struct (font, { plan with Units = UnitReuse.programWith settings (ValueOption.get plan.Ot) font })

/// <summary>A font of the upstream files and its Arabic plan with tables of given settings.</summary>
/// <param name="path">The path.</param>
/// <param name="settings">The settings.</param>
/// <returns>The font and the plan.</returns>
let private planned path settings = plannedFor runOf path settings

/// <summary>What the reuse makes of a run.</summary>
/// <param name="plan">The plan.</param>
/// <param name="font">The font.</param>
/// <param name="run">The run.</param>
/// <returns>The shaped set, or none when the run is left to the ordinary route.</returns>
let private reused (plan: ShapePlan) font run = UnitReuse.tryShape plan (ValueOption.get plan.Ot) font run

/// <summary>The table a plan holds for a font.</summary>
/// <param name="plan">The plan.</param>
/// <param name="font">The font.</param>
/// <returns>The table.</returns>
let private tableOf (plan: ShapePlan) font = UnitReuse.tableOf (ValueOption.get plan.Units) (ValueOption.get plan.Ot) font ClusterLevel.MonotoneGraphemes

/// <summary>Expects two shaped runs to hold the same glyphs and positions, in every field.</summary>
/// <param name="message">The message of a failure.</param>
/// <param name="actual">The run.</param>
/// <param name="expected">The run it must equal.</param>
let private same message (actual: Result<GlyphRun, ShapeError>) (expected: Result<GlyphRun, ShapeError>) =
    match actual, expected with
    | Ok actual, Ok expected -> Expect.isTrue (actual.Infos.SequenceEqual expected.Infos && actual.Positions.SequenceEqual expected.Positions) message
    | _ -> failtest $"{message}: not shaped"

/// <summary>Shapes lines with the reuse and expects of each what the reference pipeline makes of it.</summary>
/// <param name="runOf">The run of a line.</param>
/// <param name="name">The name for the message.</param>
/// <param name="font">The font.</param>
/// <param name="plan">The plan with the reuse.</param>
/// <param name="lines">The lines.</param>
let private checkFor (runOf: uint32 array -> GlyphRun) name (font: Font) (plan: ShapePlan) (lines: uint32 array array) =
    let plain = Execute.withoutUnitReuse plan
    for text in lines do
        let run = runOf text
        let shown = text |> Array.map (fun c -> $"{c:X4}") |> String.concat " "
        same $"{name}: {shown}" (Execute.run plan font ImmutableArray.Empty run) (Execute.runGeneral plain font ImmutableArray.Empty run)

/// <summary>Shapes Arabic lines with the reuse and expects of each what the reference pipeline makes of it.</summary>
/// <param name="name">The name for the message.</param>
/// <param name="font">The font.</param>
/// <param name="plan">The plan with the reuse.</param>
/// <param name="lines">The lines.</param>
let private check name font plan lines = checkFor runOf name font plan lines

/// <summary>The tests: a line put together from the units of a plan is the line shaped whole, whatever the table holds and whenever it is asked.</summary>
[<Tests>]
let tests =
    testList "unit reuse" [
        for name, path in fonts do
            test $"{name}: random lines are shaped the same with and without the reuse, twice on one plan" {
                let struct (font, plan) = planned path eager
                let lines = linesOf name
                check name font plan lines
                let learned = (tableOf plan font).Count
                Expect.isGreaterThan learned 100 "the plan learned units"
                check $"{name}, second pass" font plan lines
                Expect.isTrue (Array.exists (fun text -> ValueOption.isSome (reused plan font (runOf text))) lines) "the reuse shapes lines"
            }
        test "Thai: random lines are shaped the same with and without the reuse, twice on one plan, at both monotone cluster levels" {
            let struct (font, plan) = plannedFor thaiRunOf "test/fuzzing/fonts/kanit.ttf" eager
            let lines = Gen.sampleWithSeed (Rnd Seed) 30 caseCount genThaiLine |> Seq.toArray
            for level in [ ClusterLevel.MonotoneGraphemes; ClusterLevel.MonotoneCharacters ] do
                let runOf text = thaiRunOf text |> GlyphRun.withClusterLevel level
                for pass in 1 .. 2 do
                    checkFor runOf $"Thai, {level}, pass {pass}" font plan lines
                Expect.isGreaterThan (UnitReuse.tableOf (ValueOption.get plan.Units) (ValueOption.get plan.Ot) font level).Count 100 "the plan learned units"
                let shaped = lines |> Array.filter (fun text -> ValueOption.isSome (reused plan font (runOf text))) |> Array.length
                Expect.isGreaterThan shaped (lines.Length * 9 / 10) "the reuse shapes lines that start with a letter"
        }
        test "Thai: what is around a line changes nothing in it, and what the units do not cover is left to the ordinary route" {
            let struct (font, plan) = plannedFor thaiRunOf "test/fuzzing/fonts/kanit.ttf" eager
            let text = codepoints "น้ำใจ สำคัญ"
            let run = thaiRunOf text
            let around (before: string) (after: string) =
                GlyphRun.empty
                |> GlyphRun.addCodepoints (ReadOnlySpan (codepoints before)) before.Length 0
                |> GlyphRun.addCodepoints (ReadOnlySpan text) 0 text.Length
                |> GlyphRun.addCodepoints (ReadOnlySpan (codepoints after)) 0 0
                |> GlyphRun.withDirection Ltr
                |> GlyphRun.withScript Scripts.Thai
            let plain = Execute.withoutUnitReuse plan
            let served, refused = true, false
            for name, line, expected in
                [ "a new buffer", run, served
                  "a letter before", around "ป" "", served
                  "a sara am after", around "" "\u0E33", served
                  "marks on both sides", around "\u0E48" "\u0E48", served
                  "unsafe concatenation", GlyphRun.withFlags BufferFlags.ProduceUnsafeToConcat run, refused
                  "clusters that are not monotone", GlyphRun.withClusterLevel ClusterLevel.Graphemes run, refused
                  "right to left", GlyphRun.withDirection Rtl run, refused
                  "another script", GlyphRun.withScript Scripts.Lao run, refused ] do
                Expect.equal (ValueOption.isSome (reused plan font line)) expected name
                same name (Execute.run plan font ImmutableArray.Empty line) (Execute.runGeneral plain font ImmutableArray.Empty line)
        }
        test "a table that is full keeps no more and changes nothing" {
            let struct (font, plan) = planned (snd fonts.Head) { eager with Fill = 10 }
            let lines = Array.truncate 1000 (linesOf "full")
            check "full table" font plan lines
            Expect.equal (tableOf plan font).Count 10 "ten entries"
            check "full table, second pass" font plan lines
        }
        test "a table asked after a warm-up, and one that rests, change nothing" {
            let struct (font, plan) = planned (snd fonts.Head) { Fill = UnitTableSize.Fill; WarmUp = 500; MostMissing = 40 }
            check "gated table" font plan (linesOf "gate")
        }
        test "the marks a stretch is watched by are on no shaped line" {
            let struct (font, plan) = planned "perf/fonts/Amiri-Regular.ttf" eager
            let plain = Execute.withoutUnitReuse plan
            let marks = ScratchFlags.LineWatched ||| ScratchFlags.LineBound
            for text in Array.truncate 500 (linesOf "marks") do
                for shaped in [ Execute.run plan font ImmutableArray.Empty (runOf text); Execute.runGeneral plain font ImmutableArray.Empty (runOf text) ] do
                    match shaped with
                    | Ok shaped -> Expect.equal (shaped.ScratchFlags &&& marks) ScratchFlags.Default "no mark"
                    | Error error -> failtest $"not shaped: {error}"
        }
        test "plans of one font share a proof when they apply the same lookups, and only then" {
            let font = Font.create (Face.create (UpstreamFiles.read "perf/fonts/Amiri-Regular.ttf") 0u)
            let planWith (features: Feature list) =
                match ShapePlan.create font (GlyphRun.segmentProperties (runOf [||])) (ImmutableArray.CreateRange features) ValueNone with
                | Error error -> failtest $"no plan: {error}"
                | Ok plan -> { plan with Units = UnitReuse.programWith eager (ValueOption.get plan.Ot) font }
            let keptOf (plan: ShapePlan) = UnitProver.kept (ValueOption.get plan.Ot) font
            let off tag = { Tag = Tag.ofString tag; Value = 0u; Start = Feature.GlobalStart; End = Feature.GlobalEnd }
            let plain = planWith []
            let others = [ planWith [ off "liga" ]; planWith [ off "calt" ]; planWith [ off "kern"; off "curs" ]; planWith [ off "init" ] ]
            Expect.isTrue (obj.ReferenceEquals(keptOf plain, keptOf (planWith []))) "the same lookups, the same proof"
            for plan in others do
                Expect.isFalse (obj.ReferenceEquals(keptOf plain, keptOf plan)) "other lookups, another proof"
            let lines = Array.truncate 400 (linesOf "features")
            for plan in plain :: others do
                check "a plan with features" font plan lines
        }
        test "one plan holds a table for each size, more sizes than it holds change nothing" {
            let struct (font, plan) = planned "perf/fonts/Amiri-Regular.ttf" eager
            let lines = Array.truncate 60 (linesOf "sizes")
            for round in 1 .. 2 do
                for scale in [ 1000; 1777; 640; 2048; 333; 12000 ] do
                    check $"round {round}, scale {scale}" (Font.withScale scale (scale + 1) font) plan lines
            let bold = Font.withSyntheticBold 0.1f 0.1f false font
            check "synthetic bold" bold plan lines
            check "synthetic slant" (Font.withSyntheticSlant 0.2f font) plan lines
        }
        test "one plan shaped from many threads at once gives every thread the same lines" {
            let struct (font, plan) = planned "perf/fonts/Amiri-Regular.ttf" eager
            let lines = Array.truncate 400 (linesOf "threads")
            let plain = Execute.withoutUnitReuse plan
            let expected = lines |> Array.map (fun text -> Execute.runGeneral plain font ImmutableArray.Empty (runOf text))
            Array.init 8 (fun thread -> thread * 50)
            |> Array.Parallel.map (fun shift -> Array.init lines.Length (fun index -> let at = (index + shift) % lines.Length in struct (at, Execute.run plan font ImmutableArray.Empty (runOf lines[at]))))
            |> Array.iter (Array.iter (fun (struct (at, shaped)) -> same $"line {at}" shaped expected[at]))
        }
        test "a line is left to the ordinary route, and unchanged, whenever its buffer asks for what the units do not cover" {
            let struct (font, plan) = planned "perf/fonts/Amiri-Regular.ttf" eager
            let text = codepoints "درس دارد"
            let run = runOf text
            let around (before: string) (after: string) =
                GlyphRun.empty
                |> GlyphRun.addCodepoints (ReadOnlySpan (codepoints before)) before.Length 0
                |> GlyphRun.addCodepoints (ReadOnlySpan text) 0 text.Length
                |> GlyphRun.addCodepoints (ReadOnlySpan (codepoints after)) 0 0
                |> GlyphRun.withDirection Rtl
                |> GlyphRun.withScript Scripts.Arabic
            let served, refused = true, false
            for name, line, expected in
                [ "a new buffer", run, served
                  "the start and the end of a text", GlyphRun.withFlags (BufferFlags.Bot ||| BufferFlags.Eot) run, served
                  "unsafe concatenation", GlyphRun.withFlags BufferFlags.ProduceUnsafeToConcat run, refused
                  "tatweels", GlyphRun.withFlags BufferFlags.ProduceSafeToInsertTatweel run, refused
                  "ignorables kept", GlyphRun.withFlags BufferFlags.PreserveDefaultIgnorables run, refused
                  "ignorables removed", GlyphRun.withFlags BufferFlags.RemoveDefaultIgnorables run, refused
                  "clusters that are not monotone", GlyphRun.withClusterLevel ClusterLevel.Characters run, refused
                  "left to right", GlyphRun.withDirection Ltr run, refused
                  "a line end on both sides", around "\n" "\n", served
                  "a space and then a letter", around "ب " " ب", served
                  "a letter before that joins", around "ب" "", refused
                  "a letter after that joins", around "" "ب", refused
                  "a letter beyond a mark", around "ب\u064E" "", refused
                  "a glyph for what the font lacks", { run with NotFound = 5u }, refused
                  "a smaller limit", { run with MaxOps = 100 }, refused ] do
                let infos = line.Infos.ToArray()
                Expect.equal (ValueOption.isSome (reused plan font line)) expected name
                Expect.isTrue (line.Infos.SequenceEqual infos) $"{name}: the line is as it was"
        }
        test "a plan of another script has no units, and a plan compares by its other fields" {
            let struct (font, plan) = planned "perf/fonts/Amiri-Regular.ttf" eager
            let latin = GlyphRun.segmentProperties (runOf [||] |> GlyphRun.withScript Scripts.Latin)
            match ShapePlan.create font latin ImmutableArray.Empty ValueNone with
            | Ok latin -> Expect.isTrue (ValueOption.isNone latin.Units) "no units"
            | Error error -> failtest $"no plan: {error}"
            let empty, full = UnitTable eager, tableOf plan font
            Expect.isTrue (empty.Equals full && empty.GetHashCode() = full.GetHashCode()) "tables are equal whatever they hold"
        }
        test "a table is asked after its warm-up, and rests twice as long each time too little of the text was in it" {
            let table = UnitTable { Fill = 100; WarmUp = 1000; MostMissing = 75 }
            let restOf () = Seq.initInfinite id |> Seq.find (fun _ -> table.Admits 512) |> (*) 512
            Expect.equal (restOf ()) 1024 "the warm-up"
            let trial missing = table.Note(1000, 10 * missing); table.Note(UnitGate.Trial - 1000, (UnitGate.Trial - 1000) * missing / 100)
            table.Note(UnitGate.Trial - 1, UnitGate.Trial - 1)
            Expect.isTrue (table.Admits 1) "no judgement before the trial is over"
            table.Note(1, 1)
            Expect.equal (restOf ()) UnitGate.FirstRest "nothing found: the first rest"
            trial 85
            Expect.isTrue (table.Admits 1) "a first trial may miss most"
            trial 74
            Expect.isTrue (table.Admits 1) "a quarter found is enough"
            trial 77
            Expect.equal (restOf ()) (UnitGate.FirstRest * 2) "later trials may not: the second rest"
            trial 85
            Expect.isTrue (table.Admits 1) "after a rest a trial is a first one again"
        }
        test "a table doubles as it fills, loses nothing, and keeps one entry for a key" {
            let table = UnitTable eager
            let letters = ImmutableArray.CreateRange(Seq.init 3001 (fun number -> { Unchecked.defaultof<GlyphInfo> with Codepoint = uint32 number }))
            let foundOf number =
                { Letters = letters
                  LetterStart = number
                  LetterCount = 1
                  LetterHash = uint64 number * 0x9E3779B97F4A7C15UL
                  ShapedInfos = ImmutableArray.Empty
                  ShapedProps = ImmutableArray.Empty
                  ShapedPositions = ImmutableArray.Empty
                  ShapedStart = 0
                  ShapedCount = 0
                  ShapedCluster = 0
                  FoundEdges = null
                  FoundDrift = Array.empty
                  Refused = false }
            for number in 1 .. 3000 do
                let kept = table.Keep(foundOf number)
                Expect.isTrue (obj.ReferenceEquals(table.Keep(foundOf number), kept)) "a unit kept again is the one held"
            Expect.equal table.Count 3000 "one entry each"
            Expect.isGreaterThanOrEqual table.Slots.Entries.Length 6000 "no more than half of the slots are taken"
            Expect.equal (table.Slots.Entries |> Seq.filter (fun slot -> not (isNull slot)) |> Seq.length) 3000 "every entry has its slot"
        }
    ]
