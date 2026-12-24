module Farfbuzz.Tests.Shape.SyllableProofTests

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
let private Seed = 0x53594C4CUL

/// <summary>The lines each font draws, unless <c>UNIT_REUSE_CASES</c> asks for more.</summary>
let private caseCount =
    match Environment.GetEnvironmentVariable "UNIT_REUSE_CASES" with
    | null | "" -> 1500
    | text -> int text

/// <summary>A font of a syllabic writing.</summary>
type private Writing =
    { Name: string
      Path: string
      Script: uint32<script>
      Letters: struct (int * int) list  // the ranges of its letters and signs
      Marks: struct (int * int) list
      Stackers: int list  // what puts the next letter under the one before
      Often: int list }  // characters that some guard of the reuse is for

/// <summary>A writing's font among the upstream files.</summary>
let private writings =
    [ { Name = "Devanagari"; Path = "test/subset/data/fonts/NotoSansDevanagari-Regular.ttf"; Script = Scripts.Devanagari
        Letters = [ struct (0x0905, 0x0939); struct (0x0958, 0x0961) ]; Marks = [ struct (0x0900, 0x0903); struct (0x093A, 0x093C); struct (0x093E, 0x094C); struct (0x0951, 0x0957) ]
        Stackers = [ 0x094D ]; Often = [ 0x0930; 0x093F; 0x0958; 0x095F ] }
      { Name = "Bengali"; Path = "test/subset/data/fonts/IndicTestHowrah-Regular.ttf"; Script = Scripts.Bengali
        Letters = [ struct (0x0985, 0x09B9) ]; Marks = [ struct (0x0981, 0x0983); struct (0x09BC, 0x09CC) ]; Stackers = [ 0x09CD ]; Often = [ 0x09B0; 0x09BF; 0x09C7; 0x09CB; 0x09DF; 0x09CE ] }
      { Name = "Gurmukhi"; Path = "test/subset/data/fonts/IndicTestJalandhar-Regular.ttf"; Script = Scripts.Gurmukhi
        Letters = [ struct (0x0A05, 0x0A39); struct (0x0A59, 0x0A5E); struct (0x0A72, 0x0A74) ]; Marks = [ struct (0x0A01, 0x0A03); struct (0x0A3C, 0x0A4C); struct (0x0A70, 0x0A71) ]
        Stackers = [ 0x0A4D ]; Often = [ 0x0A33; 0x0A36; 0x0A3F ] }
      { Name = "Telugu"; Path = "test/subset/data/fonts/SreeKrushnadevaraya-Regular.ttf"; Script = Scripts.Telugu
        Letters = [ struct (0x0C05, 0x0C39) ]; Marks = [ struct (0x0C01, 0x0C03); struct (0x0C3E, 0x0C4C) ]; Stackers = [ 0x0C4D ]; Often = [ 0x0C30; 0x0C48 ] }
      { Name = "Kannada"; Path = "test/shape/data/text-rendering-tests/fonts/NotoSansKannada-Regular.ttf"; Script = Scripts.Kannada
        Letters = [ struct (0x0C85, 0x0CB9) ]; Marks = [ struct (0x0C82, 0x0C83); struct (0x0CBE, 0x0CCC) ]; Stackers = [ 0x0CCD ]; Often = [ 0x0CB0; 0x0CC6; 0x0CC8 ] }
      { Name = "Khmer"; Path = "test/shape/data/in-house/fonts/3998336402905b8be8301ef7f47cf7e050cbb1bd.ttf"; Script = Scripts.Khmer
        Letters = [ struct (0x1780, 0x17B3) ]; Marks = [ struct (0x17B6, 0x17D1) ]; Stackers = [ 0x17D2 ]; Often = [ 0x179A; 0x17BE; 0x17C1; 0x17C4 ] }
      { Name = "Myanmar"; Path = "test/subset/data/fonts/NotoSerifMyanmar-Regular.otf"; Script = Scripts.Myanmar
        Letters = [ struct (0x1000, 0x102A); struct (0x103F, 0x103F) ]; Marks = [ struct (0x102B, 0x1038); struct (0x103A, 0x103E) ]; Stackers = [ 0x1039 ]; Often = [ 0x1026; 0x101B; 0x1031; 0x103C ] }
      { Name = "Javanese"; Path = "test/shape/data/in-house/fonts/f70f345188472b93f565d1d7fae8c668dd6a3244.ttf"; Script = Scripts.Javanese
        Letters = [ struct (0xA984, 0xA9B2) ]; Marks = [ struct (0xA980, 0xA983); struct (0xA9B3, 0xA9BF) ]; Stackers = [ 0xA9C0 ]; Often = [ 0xA9BA; 0xA9BF; 0xA9B4 ] }
      { Name = "Balinese"; Path = "test/shape/data/text-rendering-tests/fonts/NotoSansBalinese-Regular.ttf"; Script = Scripts.Balinese
        Letters = [ struct (0x1B05, 0x1B33); struct (0x1B45, 0x1B4B) ]; Marks = [ struct (0x1B00, 0x1B04); struct (0x1B34, 0x1B43) ]; Stackers = [ 0x1B44 ]; Often = [ 0x1B06; 0x1B3E; 0x1B40 ] }
      { Name = "Tai Tham"; Path = "test/shape/data/text-rendering-tests/fonts/TestShapeLana.ttf"; Script = Scripts.TaiTham
        Letters = [ struct (0x1A20, 0x1A54) ]; Marks = [ struct (0x1A55, 0x1A5E); struct (0x1A61, 0x1A7C) ]; Stackers = [ 0x1A60 ]; Often = [ 0x1A41; 0x1A55; 0x1A6E ] }
      { Name = "Tibetan"; Path = "test/shape/data/in-house/fonts/2de1ab4907ab688c0cfc236b0bf51151db38bf2e.ttf"; Script = Scripts.Tibetan
        Letters = [ struct (0x0F40, 0x0F6C) ]; Marks = [ struct (0x0F71, 0x0F84) ]; Stackers = [ 0x0F39 ]; Often = [ 0x0F62; 0x0F0B; 0x0F90; 0x0FB2 ] }
      { Name = "Newa"; Path = "test/subset/data/fonts/NotoSansNewa-Regular.ttf"; Script = Scripts.Newa
        Letters = [ struct (0x11400, 0x11434) ]; Marks = [ struct (0x11435, 0x11446) ]; Stackers = [ 0x11442 ]; Often = [ 0x1142C; 0x11436 ] }
      { Name = "Mongolian"; Path = "test/shape/data/in-house/fonts/4d4206e30b2dbf1c1ef492a8eae1c9e7829ebad8.ttf"; Script = Scripts.Mongolian
        Letters = [ struct (0x1820, 0x1842) ]; Marks = [ struct (0x180B, 0x180E) ]; Stackers = [ 0x180E ]; Often = [ 0x1820; 0x182D; 0x1822 ] } ]

/// <summary>A table that is asked from the first line on and never rests.</summary>
let private eager = { Fill = UnitTableSize.Fill; WarmUp = 0; MostMissing = 100 }

/// <summary>Generates a line of a writing: syllables, some broken, with stacked letters, up to three marks, joiners, spaces, digits, a danda, a dotted circle and a little
/// Latin among them.</summary>
/// <param name="writing">The writing.</param>
/// <returns>The generator.</returns>
let private genLine (writing: Writing) =
    let ofRanges ranges = ranges |> List.map (fun (struct (first, last)) -> Gen.choose (first, last)) |> Gen.oneof
    let letter = Gen.frequency [ 5, ofRanges writing.Letters; 2, Gen.elements writing.Often ]
    let mark = ofRanges writing.Marks
    let listOf most (gen: Gen<int>) = Gen.choose (0, most) |> Gen.bind (fun count -> Gen.listOfLength count gen)
    let stacked = Gen.map2 (fun stacker letter -> [ stacker; letter ]) (Gen.elements writing.Stackers) letter
    let syllable = Gen.map3 (fun letter under marks -> letter :: under @ marks) letter (Gen.frequency [ 3, Gen.constant []; 1, stacked ]) (listOf 3 mark)
    let other = Gen.elements [ 0x20; 0x20; 0x20; 0x20; 0x31; 0x41; 0x28; 0x0964; 0x25CC; 0x200C; 0x200D; 0xA0 ] |> Gen.map List.singleton
    let piece = Gen.frequency [ 16, syllable; 6, other; 1, Gen.map List.singleton mark ]
    gen {
        let! length = Gen.frequency [ 4, Gen.choose (1, 3); 6, Gen.choose (4, 16); 1, Gen.choose (40, 90) ]
        let! first = syllable
        let! rest = Gen.listOfLength length piece
        return List.concat (first :: rest) |> List.map uint32 |> List.toArray
    }

/// <summary>The run of a line of a writing.</summary>
/// <param name="writing">The writing.</param>
/// <param name="level">The cluster level.</param>
/// <param name="text">The code points.</param>
/// <returns>The run.</returns>
let private runOf (writing: Writing) level (text: uint32 array) =
    GlyphRun.addCodepoints (ReadOnlySpan text) 0 text.Length GlyphRun.empty |> GlyphRun.withDirection Ltr |> GlyphRun.withScript writing.Script |> GlyphRun.withClusterLevel level

/// <summary>The font of a writing.</summary>
/// <param name="writing">The writing.</param>
/// <returns>The font.</returns>
let private fontOf (writing: Writing) = Font.create (Face.create (UpstreamFiles.read writing.Path) 0u)

/// <summary>The plan of a font for the lines of a writing in a language, with tables that learn from the first line on.</summary>
/// <param name="writing">The writing.</param>
/// <param name="font">The font.</param>
/// <param name="language">The language.</param>
/// <returns>The plan.</returns>
let private planIn (writing: Writing) font language =
    let props = runOf writing ClusterLevel.MonotoneGraphemes [||] |> GlyphRun.withLanguage language |> GlyphRun.segmentProperties
    match ShapePlan.create font props ImmutableArray.Empty ValueNone with
    | Error error -> failtest $"no plan: {error}"
    | Ok plan -> { plan with Units = UnitReuse.programWith eager (ValueOption.get plan.Ot) font }

/// <summary>What the reuse makes of a run.</summary>
/// <param name="plan">The plan.</param>
/// <param name="font">The font.</param>
/// <param name="run">The run.</param>
/// <returns>The shaped set, or none when the run is left to the ordinary route.</returns>
let private reused (plan: ShapePlan) font run = UnitReuse.tryShape plan (ValueOption.get plan.Ot) font run

/// <summary>A text as its code points.</summary>
/// <param name="text">The text.</param>
/// <returns>The code points in hexadecimal.</returns>
let private spelled (text: uint32 array) = text |> Array.map (fun codepoint -> $"{codepoint:X4}") |> String.concat " "

/// <summary>Shapes a line and expects of it, in every field of its glyphs, what the reference pipeline makes of it.</summary>
/// <param name="name">The name for the message.</param>
/// <param name="font">The font.</param>
/// <param name="plan">The plan with the reuse.</param>
/// <param name="run">The line.</param>
/// <param name="text">Its code points.</param>
let private check name font (plan: ShapePlan) (run: GlyphRun) text =
    match Execute.run plan font ImmutableArray.Empty run, Execute.runGeneral (Execute.withoutUnitReuse plan) font ImmutableArray.Empty run with
    | Ok actual, Ok expected ->
        Expect.isTrue (actual.Infos.SequenceEqual expected.Infos && actual.Positions.SequenceEqual expected.Positions) $"{name}: {spelled text}"
    | _ -> failtest $"{name}: {spelled text} is not shaped"

/// <summary>A writing by its name.</summary>
/// <param name="name">The name.</param>
/// <returns>The writing.</returns>
let private named name = writings |> List.find (fun writing -> writing.Name = name)

/// <summary>The cutter of a writing's font: the places a text is cut at, each the number of a unit's first character, or nothing when the text is not served.</summary>
/// <param name="writing">The writing.</param>
/// <returns>The function from a text to the places.</returns>
let private cutterOf (writing: Writing) =
    let font = fontOf writing
    let plan = planIn writing font Language.cLocale
    let proof = SyllableProver.create (ValueOption.get plan.Ot) font |> ValueOption.get
    fun (text: uint32 list) ->
        let run = runOf writing ClusterLevel.MonotoneGraphemes (List.toArray text)
        let starts = Array.zeroCreate (text.Length + 1)
        match CrossingKernel.cut proof.Cuts (run.Infos.AsSpan()) (Span starts) with
        | 0 -> []
        | units -> starts |> Array.truncate (units + 1) |> Array.toList

/// <summary>A step of a unit in a lookup.</summary>
/// <param name="pass">The lookup.</param>
/// <param name="net">What it adds.</param>
/// <param name="ceiling">The most that may be added before it.</param>
/// <param name="floor">The least.</param>
/// <returns>The step.</returns>
let private step pass net ceiling floor = { Pass = pass; Net = net; Ceiling = ceiling; Floor = floor }

/// <summary>Whether a line of units with given steps loses a range of flags.</summary>
/// <param name="units">The steps of each unit.</param>
/// <returns>True when it does.</returns>
let private loses (units: DriftStep array list) =
    let table = UnitTable eager
    let text = Array.init units.Length (fun unit -> { Unchecked.defaultof<GlyphInfo> with Codepoint = uint32 (0x0915 + unit); Cluster = uint32 unit })
    let infos = ImmutableArray.CreateRange text
    let line = table.Lend ()
    line.Reserve text.Length
    for unit in 0 .. text.Length do
        line.Starts[unit] <- unit
    line.Cut text.Length
    units |> List.iteri (fun unit drift ->
        line.Entries[unit] <-
            table.Keep
                { Letters = infos
                  LetterStart = unit
                  LetterCount = 1
                  LetterHash = uint64 (unit + 1) * 0x9E3779B97F4A7C15UL
                  ShapedInfos = ImmutableArray.Empty
                  ShapedProps = ImmutableArray.Empty
                  ShapedPositions = ImmutableArray.Empty
                  ShapedStart = 0
                  ShapedCount = 0
                  ShapedCluster = 0
                  FoundEdges = null
                  FoundDrift = drift
                  Refused = false })
    let first = UnitKernel.drifts table line
    Expect.equal (UnitKernel.drifts table line) first "asked again, the counts of the line before are gone"
    first

/// <summary>The tests: a line of a syllabic writing put together from its pieces is the line shaped whole, and each guard of the pieces does what it is for.</summary>
[<Tests>]
let tests =
    testList "syllable proof" [
        for writing in writings do
            test $"{writing.Name}: random lines are shaped the same with and without the reuse, twice on one plan, at both monotone cluster levels" {
                let font = fontOf writing
                let plan = planIn writing font Language.cLocale
                let lines = Gen.sampleWithSeed (Rnd (Seed + uint64 writing.Script)) 30 caseCount (genLine writing) |> Seq.toArray
                for level in [ ClusterLevel.MonotoneGraphemes; ClusterLevel.MonotoneCharacters ] do
                    for pass in 1 .. 2 do
                        for text in lines do
                            check $"{writing.Name}, {level}, pass {pass}" font plan (runOf writing level text) text
                    Expect.isGreaterThan (UnitReuse.tableOf (ValueOption.get plan.Units) (ValueOption.get plan.Ot) font level).Count 100 "the plan learned units"
                    let shaped = lines |> Array.filter (fun text -> ValueOption.isSome (reused plan font (runOf writing level text))) |> Array.length
                    Expect.isGreaterThan shaped (lines.Length / 3) "the reuse shapes lines"
            }
        test "one plan shaped from many threads at once gives every thread the same lines" {
            for name in [ "Devanagari"; "Myanmar"; "Tibetan"; "Mongolian" ] do
                let writing = named name
                let font = fontOf writing
                let plan = planIn writing font Language.cLocale
                let lines = Gen.sampleWithSeed (Rnd (Seed + 8UL)) 30 400 (genLine writing) |> Seq.toArray
                let runAt at = runOf writing ClusterLevel.MonotoneGraphemes lines[at]
                let expected = Array.init lines.Length (fun at -> Execute.runGeneral (Execute.withoutUnitReuse plan) font ImmutableArray.Empty (runAt at))
                Array.init 8 (fun thread -> thread * 50)
                |> Array.Parallel.map (fun shift -> Array.init lines.Length (fun index -> let at = (index + shift) % lines.Length in struct (at, Execute.run plan font ImmutableArray.Empty (runAt at))))
                |> Array.iter (Array.iter (fun (struct (at, shaped)) ->
                    match shaped, expected[at] with
                    | Ok shaped, Ok expected -> Expect.isTrue (shaped.Infos.SequenceEqual expected.Infos && shaped.Positions.SequenceEqual expected.Positions) $"{name}: {spelled lines[at]}"
                    | _ -> failtest $"{name}: {spelled lines[at]} is not shaped"))
        }
        test "a watch that is cleared sees of a stretch what a new one sees" {
            for writing in writings do
                let font = fontOf writing
                let plan = planIn writing font Language.cLocale
                let otPlan = ValueOption.get plan.Ot
                let proof = SyllableProver.create otPlan font |> ValueOption.get
                let whole = Memo<GsubWindow>()
                let seenOf (watch: EdgeWatch) text =
                    let shaped = GeneralLine.tryShapeWatched plan otPlan font whole watch (runOf writing ClusterLevel.MonotoneGraphemes text)
                    let edges = watch.Edges
                    let sides = [ edges.Left0; edges.Left1; edges.Left2; edges.Left3; edges.Right0; edges.Right1; edges.Right2; edges.Right3 ]
                    let drift = [ for step in watch.Drift -> step.Pass, step.Net, step.Ceiling, step.Floor ]
                    ValueOption.isSome shaped, sides, (edges.Passes, edges.Syllables, edges.Broken, watch.Sensitive), drift
                let used = proof.Lend ()
                proof.Return used
                let lines = Gen.sampleWithSeed (Rnd (Seed + 9UL)) 30 400 (genLine writing) |> Seq.toArray
                for text in lines do
                    let lent = proof.Lend ()
                    Expect.isTrue (obj.ReferenceEquals(lent, used)) "the watch is lent again"
                    Expect.equal (seenOf lent text) (seenOf (EdgeWatch proof.Rules) text) $"{writing.Name}: {spelled text}"
                    proof.Return lent
                Expect.isFalse (obj.ReferenceEquals(proof.Lend (), proof.Lend ())) "a watch that is lent is not lent twice"
        }
        test "a line is cut between syllables and nowhere in one" {
            let cut = cutterOf (named "Devanagari")
            for name, text, places in
                [ "letters", [ 0x0915u; 0x0916u; 0x0917u ], [ 0; 1; 2; 3 ]
                  "a mark with its letter", [ 0x0915u; 0x0940u; 0x0916u ], [ 0; 2; 3 ]
                  "a stack", [ 0x0915u; 0x094Du; 0x0937u; 0x0916u ], [ 0; 3; 4 ]
                  "a vowel letter under a reph", [ 0x0928u; 0x0930u; 0x094Du; 0x0907u; 0x0928u ], [ 0; 1; 4; 5 ]
                  "a letter with the sign that would make it another", [ 0x0928u; 0x0905u; 0x0946u; 0x0928u ], [ 0; 1; 3; 4 ]
                  "nothing after a joiner", [ 0x0915u; 0x200Du; 0x0916u; 0x0917u ], [ 0; 3; 4 ]
                  "a space and a digit", [ 0x0915u; 0x20u; 0x31u ], [ 0; 1; 2; 3 ] ] do
                Expect.equal (cut text) places name
            for name, text in
                [ "a mark at the start", [ 0x093Fu; 0x0915u ]
                  "a joiner at the start", [ 0x200Du; 0x0915u ]
                  "a letter of another writing", [ 0x0915u; 0x0E01u ]
                  "a fraction", [ 0x0915u; 0x31u; 0x2044u; 0x32u ]
                  "an emoji", [ 0x0915u; 0x1F600u ]
                  "no text", [] ] do
                Expect.isEmpty (cut text) name
        }
        test "a pre-base matra that asks what is before it is not cut from the letter before its syllable" {
            let cut = cutterOf (named "Bengali")
            Expect.equal (cut [ 0x0995u; 0x0996u; 0x09BFu; 0x0997u ]) [ 0; 3; 4 ] "after a letter the matra has another form"
            Expect.equal (cut [ 0x0995u; 0x20u; 0x0996u; 0x09C7u ]) [ 0; 1; 2; 4 ] "after a space it has the initial one, whatever is before the space"
            Expect.equal (cut [ 0x0995u; 0x0996u; 0x09BEu ]) [ 0; 1; 3 ] "a matra after its letter asks nothing"
        }
        test "broken syllables fifteen apart are shaped whole, and nearer ones from the table" {
            let writing = named "Devanagari"
            let font = fontOf writing
            let plan = planIn writing font Language.cLocale
            let served =
                [ for between in 0 .. 40 do
                      let text = Array.concat [ [| 0x0915u; 0x20u; 0x094Du; 0x093Fu |]; Array.replicate between 0x0916u; [| 0x20u; 0x094Du; 0x093Fu; 0x0917u |] ]
                      let run = runOf writing ClusterLevel.MonotoneGraphemes text
                      check $"{between} letters between" font plan run text
                      ValueOption.isSome (reused plan font run) ]
            Expect.isTrue (List.contains true served) "some of the lines are put together"
            Expect.isTrue (List.contains false served) "those with two numbers alike are not"
        }
        test "plans of one font for tables of other scripts have proofs of their own, and shape the same with them" {
            let writing = named "Kannada"
            let font = fontOf writing
            let lines = Gen.sampleWithSeed (Rnd Seed) 30 300 (genLine writing) |> Seq.toArray
            let plans = [ Language.cLocale; Language.ofString "x-hbscknda"; Language.ofString "x-hbscknd2" ] |> List.map (fun language -> planIn writing font language)
            let keptOf (plan: ShapePlan) = SyllableProver.kept (ValueOption.get plan.Ot) font
            let scripts = plans |> List.map (fun plan -> (ValueOption.get plan.Ot).Map.ChosenGsubScript)
            Expect.isGreaterThan (List.distinct scripts).Length 1 "the languages choose other tables"
            for one, oneScript in List.zip plans scripts do
                for other, otherScript in List.zip plans scripts do
                    Expect.equal (obj.ReferenceEquals(keptOf one, keptOf other)) (oneScript = otherScript) "one proof for one table"
                for text in lines do
                    check "a chosen table" font one (runOf writing ClusterLevel.MonotoneGraphemes text) text
        }
        test "what a lookup adds and takes is counted for each unit, and what of it a range of flags bears" {
            let notes = DriftNotes([| 0; 2; 5; 6 |], 0, 3)
            notes.Enter 2
            notes.Apply(1u, 2)
            notes.Reach(3u, 4)
            notes.Apply(4u, 1)
            notes.End 0
            notes.Apply(5u, -1)
            notes.End 1
            notes.Enter 1
            notes.Reach(0u, 255)
            notes.End 0
            let stepsOf unit = notes.Of unit |> Array.map (fun step -> struct (step.Pass, step.Net, step.Ceiling, step.Floor)) |> Array.toList
            Expect.equal (stepsOf 0) [ struct (0, 2, Int32.MaxValue, Int32.MinValue); struct (2, 0, 255, 0) ] "two glyphs more, and in a later window the longest range"
            Expect.equal (stepsOf 1) [ struct (0, -1, 6, -249) ] "one less, and a range that bears six more before it, of which the first unit adds two"
            Expect.equal (stepsOf 2) [ struct (1, -1, Int32.MaxValue, Int32.MinValue) ] "the second lookup starts from nothing"
            Expect.isFalse notes.Blurred "each range is set in the stretch and alone"
            let blurred = DriftNotes([| 0; 2; 5 |], 0, 2)
            blurred.Enter 1
            blurred.Apply(0u, 3)
            blurred.Reach(2u, -1)
            Expect.isTrue blurred.Blurred "a range that is lost only for what is before it in the stretch"
        }
        test "a line whose units add more glyphs before a range of flags than it bears is refused, in the same lookup only" {
            Expect.isFalse (loses [ [| step 0 3 9 -9 |]; [| step 0 0 3 0 |] ]) "as many as it bears"
            Expect.isTrue (loses [ [| step 0 3 9 -9 |]; [| step 0 0 2 0 |] ]) "one more"
            Expect.isTrue (loses [ [| step 0 -1 9 -9 |]; [| step 0 0 2 0 |] ]) "one less than it bears"
            Expect.isFalse (loses [ [| step 0 3 9 -9 |]; [| step 1 0 2 0 |] ]) "another lookup"
            Expect.isFalse (loses [ [| step 0 3 9 -9 |]; [| step 0 -3 9 -9 |]; [| step 0 0 0 0 |] ]) "what is taken again"
            Expect.isTrue (loses [ [| step 4 2 9 -9 |]; [| step 4 2 9 -9 |]; [| step 1 5 9 -9; step 4 0 3 -9 |] ]) "the sum of two units"
            Expect.isFalse (loses [ [| step 0 0 0 0 |]; [| step 0 0 0 0 |] ]) "nothing added at all"
        }
        test "a stretch whose first glyph is deleted, or any glyph of several units, tells nothing" {
            let watching upto = StretchWatch([| 0; 2; 4 |], 0, upto)
            let dropped upto first =
                let watch = watching upto
                (watch :> ILookupWatch).Dropped first
                watch.Hides
            Expect.isFalse (watching 2).Hides "nothing deleted"
            Expect.isTrue (dropped 1 true) "the first glyph of a unit"
            Expect.isFalse (dropped 1 false) "a later one of a single unit"
            Expect.isTrue (dropped 2 false) "one of two units, which may be the first of the second"
        }
    ]
