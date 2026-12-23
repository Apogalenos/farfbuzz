module Farfbuzz.Tests.Shape.BackwardLineTests

open System
open System.Collections.Immutable
open Expecto
open FsCheck
open FsCheck.FSharp
open Farfbuzz
open Farfbuzz.Harness
open Farfbuzz.Tests
open Farfbuzz.Tests.PreparedFonts
open Farfbuzz.Tests.Shape.SimpleRunTests
open Farfbuzz.Tests.Shape.GeneralLineTests

/// <summary>The seed of the random cases, fixed so a failure replays.</summary>
[<Literal>]
let private Seed = 0x4EB2E3UL

/// <summary>The fonts of a right-to-left line by what positions them: the lookups, the legacy kerning beside them or alone, the tracking, or
/// the AAT tables.</summary>
let private sources =
    let tinos = "test/subset/data/fonts/Tinos-Italic.ttf"
    let ikea = "test/subset/data/fonts/NotoIKEAHebrewLatin-Regular.ttf"
    let tracked = "test/shape/data/text-rendering-tests/fonts/TestTRAKOne.ttf"
    let read = UpstreamFiles.read
    [| "lookups", [ read ikea; read "test/api/fonts/OpenSans-Regular.ttf"; read "test/api/fonts/Mplus1p-Regular.ttf"; read "test/api/fonts/Estedad-VF.ttf"; read "util/gpu/default-font.ttf" ]
       "kern", [ read tinos; read "test/subset/data/fonts/Ubuntu-Regular.ttf"; read "test/subset/data/fonts/Caudex-Regular.ttf"
                 read "test/shape/data/in-house/fonts/e39391c77a6321c2ac7a2d644de0396470cd4bfe.ttf"; read "test/shape/data/text-rendering-tests/fonts/TestKERNOne.otf" ]
       "trak", [ withTableOf (Tag.ofString "trak") (read tracked) (read tinos); withTableOf (Tag.ofString "trak") (read tracked) (read ikea); read tracked ]
       "AAT", [ read "test/shape/data/text-rendering-tests/fonts/TestAATMorx.ttf"; read "test/shape/data/text-rendering-tests/fonts/TestMORXFour.ttf"
                read "test/shape/data/in-house/fonts/a8b4a746c2d1a1fd5d5d6108e366e79c0ae74ef5.ttf"; read "test/shape/data/in-house/fonts/1bfb8aab9b49ef30e8deae3db271ca3dbc6208a1.ttf"
                read "test/shape/data/in-house/fonts/7ac4822ace9d0c1ebdb3dd52f15408c1be9582e0.ttf"; read "test/shape/data/in-house/fonts/TRAK.ttf" ] |]

/// <summary>A font of a kind with the code points its text is drawn from: those it maps of the Latin, Hebrew and Arabic blocks, or of its whole
/// cmap below U+3000 when it maps few of them.</summary>
[<NoEquality; NoComparison>]
type private BackwardFont =
    { Kind: string
      Font: Font
      Letters: uint32 array
      Mapped: uint32 array }

/// <summary>The fonts, loaded once.</summary>
let private backwardFonts =
    lazy
        [| for kind, files in sources do
             for bytes in files do
                 let font = Font.create (Face.create bytes 0u)
                 let mapped = [| 0x20u .. 0x2FFFu |] |> Array.filter (fun codepoint -> Font.nominalGlyph font codepoint |> ValueOption.isSome)
                 { Kind = kind
                   Font = font
                   Letters = mapped |> Array.filter (fun codepoint -> codepoint >= 0x5D0u && codepoint <= 0x5EAu)
                   Mapped = mapped |> Array.filter (fun codepoint -> codepoint < 0x250u || (codepoint >= 0x590u && codepoint < 0x700u) || mapped.Length < 300) } |]

/// <summary>The code points right-to-left text mirrors, spaces, digits and code points no simple line has.</summary>
let private genStray =
    Gen.frequency
        [ 6, Gen.elements [ 0x28; 0x29; 0x3C; 0x3E; 0x5B; 0x5D; 0x7B; 0x7D; 0xAB; 0xBB; 0x2039; 0x203A; 0x2264; 0x2265 ]
          6, Gen.elements [ 0x20; 0x2C; 0x2E; 0x30; 0x31; 0x5BE; 0x5F3; 0x5F4 ]
          1, Gen.elements [ 0x200D; 0x200C; 0x200F; 0xA0; 0x5B8; 0x2044; 0x4E00; 0x1F600 ] ]
    |> Gen.map uint32

/// <summary>Generates a line of a right-to-left script, every field of the run varied.</summary>
let private genBackwardCase =
    gen {
        let! index = Gen.choose (0, backwardFonts.Value.Length - 1)
        let font = backwardFonts.Value[index]
        let! length = Gen.frequency [ 4, Gen.choose (1, 3); 8, Gen.choose (4, 40); 1, Gen.choose (41, 150) ]
        let! clean = Gen.frequency [ 5, Gen.constant true; 2, Gen.constant false ]
        let pool = match font.Letters.Length > 0 && clean with | true -> font.Letters | false -> font.Mapped
        let! text = Gen.arrayOfLength length (Gen.frequency [ 14, Gen.elements pool; (match clean with | true -> 1 | false -> 3), genStray ])
        let! script = Gen.frequency [ 6, Gen.constant Scripts.Hebrew; 2, Gen.constant Scripts.Phoenician; 1, Gen.constant Scripts.Lydian; 2, Gen.constant Scripts.Arabic ]
        let! direction = Gen.frequency [ 12, Gen.constant Direction.Rtl; 1, Gen.constant Direction.Ltr ]
        let! features = Gen.frequency [ 5, Gen.constant ImmutableArray<Feature>.Empty; 2, genFeatures 0 ]
        let! flags = genFlags
        let! level = Gen.elements [ ClusterLevel.MonotoneGraphemes; ClusterLevel.MonotoneCharacters; ClusterLevel.Characters; ClusterLevel.Graphemes ]
        let! clusters = genClusters text.Length
        let! ops = Gen.frequency [ 5, Gen.constant GlyphRun.MaxOpsDefault; 2, Gen.choose (0, 40); 1, Gen.choose (0, 5000) ]
        let! invisible = Gen.elements [ 0u; 0u; 3u ]
        let! successful = Gen.frequency [ 24, Gen.constant true; 1, Gen.constant false ]
        let run =
            { GlyphRun.empty with
                Infos = Sealed.init text.Length (fun position -> { Codepoint = text[position]; Mask = 0u; Cluster = clusters[position]; Var1 = 0u; Var2 = 0u })
                ContentType = UnicodeContent
                SegmentProperties = { Direction = direction; Script = script; Language = Language.cLocale }
                Flags = flags
                ClusterLevel = level
                Invisible = invisible
                Successful = successful
                MaxOps = ops }
        return struct (index, features, run)
    }

/// <summary>Whether the kernel shaped a run as a line of a right-to-left script.</summary>
/// <param name="font">The font.</param>
/// <param name="features">The user features.</param>
/// <param name="run">The run.</param>
let private tookBackward (font: Font) (features: ImmutableArray<Feature>) (run: GlyphRun) =
    match Execute.createPlan font run.SegmentProperties features ValueNone with
    | Error _ -> false
    | Ok plan ->
        match SimpleRun.tryShapePath plan font run with
        | ValueSome (struct ((BackwardSimple | AatSimple), _)) -> true
        | ValueSome (struct ((LookupFree | NoLookupApplies | SubstitutionUnchanged | SubstitutionFast | SubstitutionGeneral | PositioningGeneral | PositioningFast | PositioningTail), _)) -> false
        | ValueNone -> false

/// <summary>Runs a check on a case and prints what replays it when it fails.</summary>
/// <param name="what">What the case is.</param>
/// <param name="run">The run.</param>
/// <param name="check">The check.</param>
let private reporting (what: string) (run: GlyphRun) (check: unit -> 'T) =
    try
        check ()
    with error ->
        let text = String.Join (" ", run.Infos.AsSpan().ToArray() |> Array.map (fun info -> info.Codepoint.ToString "X"))
        printfn $"FAILED {what}: ops {run.MaxOps} flags {run.Flags} level {run.ClusterLevel} props {run.SegmentProperties} text {text} {error.Message}"
        reraise ()

/// <summary>Generates a pointed Hebrew line: letters followed by none to three points, with spaces, maqaf and brackets.</summary>
let private genPointedText =
    gen {
        let! count = Gen.frequency [ 3, Gen.choose (1, 3); 8, Gen.choose (4, 25) ]
        let genChunk =
            gen {
                let! letter = Gen.frequency [ 12, Gen.choose (0x5D0, 0x5EA); 2, Gen.elements [ 0x20; 0x5BE; 0x28; 0x29; 0x2E ] ]
                let! points = Gen.frequency [ 3, Gen.constant 0; 6, Gen.constant 1; 3, Gen.constant 2; 1, Gen.constant 3 ]
                let! marks = Gen.arrayOfLength points (Gen.frequency [ 9, Gen.choose (0x5B0, 0x5BC); 2, Gen.elements [ 0x5BD; 0x5BF; 0x5C1; 0x5C2; 0x5C7 ]; 1, Gen.choose (0x591, 0x5AF) ])
                return Array.append [| uint32 letter |] (Array.map uint32 marks)
            }
        let! chunks = Gen.arrayOfLength count genChunk
        return Array.concat chunks
    }

/// <summary>Generates a run of a text with its flags, clusters, cluster level and operation budget varied.</summary>
/// <param name="script">The script.</param>
/// <param name="direction">The direction.</param>
/// <param name="genText">The generator of the text.</param>
let private genRunOf script direction (genText: Gen<uint32 array>) =
    gen {
        let! text = genText
        let! flags = genFlags
        let! level = Gen.elements [ ClusterLevel.MonotoneGraphemes; ClusterLevel.MonotoneCharacters; ClusterLevel.Characters; ClusterLevel.Graphemes ]
        let! clusters = genClusters text.Length
        let! ops = Gen.frequency [ 6, Gen.constant GlyphRun.MaxOpsDefault; 3, Gen.choose (0, 120); 1, Gen.choose (0, 5000) ]
        return
            { GlyphRun.empty with
                Infos = Sealed.init text.Length (fun position -> { Codepoint = text[position]; Mask = 0u; Cluster = clusters[position]; Var1 = 0u; Var2 = 0u })
                ContentType = UnicodeContent
                SegmentProperties = { Direction = direction; Script = script; Language = Language.cLocale }
                Flags = flags
                ClusterLevel = level
                MaxOps = ops }
    }

/// <summary>The variable fonts whose mark anchors carry devices, with the letters and the marks of their text.</summary>
let private deviceFonts =
    lazy
        [| "test/api/fonts/Mada-VF.ttf", Scripts.Arabic, Direction.Rtl, [| 0x628u .. 0x63Au |], [| 0x64Bu .. 0x652u |]
           "test/api/fonts/Estedad-VF.ttf", Scripts.Arabic, Direction.Rtl, [| 0x628u .. 0x63Au |], [| 0x64Bu .. 0x652u |]
           "test/subset/data/fonts/RobotoFlex-Variable.ttf", Scripts.Latin, Direction.Ltr, [| 0x61u .. 0x7Au |], [| 0x300u .. 0x30Cu |]
           "test/subset/data/fonts/SourceSerifVariable-Roman.ttf", Scripts.Latin, Direction.Ltr, [| 0x61u .. 0x7Au |], [| 0x300u .. 0x30Cu |] |]
        |> Array.map (fun (path, script, direction, letters, marks) ->
            let genText =
                gen {
                    let! count = Gen.choose (1, 12)
                    let! chunks = Gen.arrayOfLength count (Gen.map2 (fun letter mark -> [| letter; mark |]) (Gen.elements letters) (Gen.elements marks))
                    return Array.concat chunks
                }
            struct (Font.create (Face.create (UpstreamFiles.read path) 0u), genRunOf script direction genText))

/// <summary>The right-to-left lines of the kernel and of the working set, equal to the reference general pipeline in every field.</summary>
[<Tests>]
let backwardLineTests =
    testList "right-to-left lines" [
        test "a line of a right-to-left script takes the kernel and equals the general pipeline in every field, over fonts of lookups, legacy kerning, tracking and AAT tables" {
            let cases = Gen.sampleWithSeed (Rnd Seed) 30 16000 genBackwardCase
            let results =
                cases
                |> Array.map (fun (struct (index, features, run)) ->
                    let font = backwardFonts.Value[index]
                    let before = run.Infos.AsSpan().ToArray()
                    reporting $"backward font {index} features {features.Length}" run (fun () ->
                        expectSame font.Font features run
                        Expect.sequenceEqual (run.Infos.AsSpan().ToArray()) before "the input is untouched")
                    struct (font.Kind, tookBackward font.Font features run))
            for kind, _ in sources do
                let ofKind = results |> Array.filter (fun (struct (found, _)) -> found = kind)
                let taken = ofKind |> Array.filter (fun (struct (_, took)) -> took) |> Array.length
                printfn $"right-to-left script property, {kind}: {ofKind.Length} cases, {taken} took the kernel"
                Expect.isGreaterThan taken 500 $"many lines of the fonts of {kind} take the kernel"
        }

        test "a line whose AAT ligatures delete glyphs flags and charges the bases they follow as the general pipeline does, in both directions and at every budget" {
            let ligating =
                [| "TestAATMorx.ttf"; "TestMORXFourtyone.ttf"; "TestMORXTwentyseven.ttf"; "TestMORXTwentyeight.ttf" |]
                |> Array.map (fun name ->
                    let font = Font.create (Face.create (UpstreamFiles.read $"test/shape/data/text-rendering-tests/fonts/{name}") 0u)
                    struct (font, [| 0x20u .. 0x2FFFu |] |> Array.filter (fun codepoint -> Font.nominalGlyph font codepoint |> ValueOption.isSome)))
            let genLine =
                gen {
                    let! index = Gen.choose (0, ligating.Length - 1)
                    let struct (_, mapped) = ligating[index]
                    let! direction, script = Gen.elements [ Direction.Ltr, Scripts.Latin; Direction.Rtl, Scripts.Hebrew ]
                    let! length = Gen.choose (2, 14)
                    let! run = genRunOf script direction (Gen.arrayOfLength length (Gen.elements mapped))
                    let! ops = Gen.frequency [ 1, Gen.constant GlyphRun.MaxOpsDefault; 5, Gen.choose (0, 90) ]
                    return struct (index, { run with MaxOps = ops })
                }
            let mutable shortened = 0
            for struct (index, run) in Gen.sampleWithSeed (Rnd (Seed + 9UL)) 30 12000 genLine do
                let struct (font, _) = ligating[index]
                reporting $"ligating font {index}" run (fun () -> expectSame font ImmutableArray<Feature>.Empty run)
                match Execute.createPlan font run.SegmentProperties ImmutableArray<Feature>.Empty ValueNone with
                | Error _ -> ()
                | Ok plan ->
                    match Execute.run plan font ImmutableArray<Feature>.Empty run with
                    | Ok shaped -> shortened <- shortened + (match shaped.Infos.Length < run.Infos.Length with | true -> 1 | false -> 0)
                    | Error _ -> ()
            printfn $"AAT deleted glyph property: 12000 cases, {shortened} shorter than their text"
            Expect.isGreaterThan shortened 500 "many lines lose glyphs to a ligature"
        }

        test "a pointed Hebrew line of a font with legacy kerning or tracking is shaped on the working set and equals the reference pipeline in every field" {
            let kerned = Font.create (Face.create (UpstreamFiles.read "test/subset/data/fonts/Tinos-Italic.ttf") 0u)
            let both = backwardFonts.Value |> Array.filter (fun font -> font.Kind = "trak") |> Array.map _.Font
            let pointed = [| kerned; both[0]; both[1] |]
            let cases = Gen.sampleWithSeed (Rnd (Seed + 1UL)) 30 6000 (genRunOf Scripts.Hebrew Direction.Rtl genPointedText)
            let mutable owned = 0
            cases
            |> Array.iteri (fun index run ->
                match reporting $"pointed font {index % pointed.Length}" run (fun () -> ownedAgainstReference pointed[index % pointed.Length] ImmutableArray<Feature>.Empty run) with
                | ValueSome true -> owned <- owned + 1
                | ValueSome false | ValueNone -> ())
            printfn $"pointed Hebrew property: {cases.Length} cases, {owned} shaped on the working set"
            Expect.isGreaterThan owned 4000 "most lines are shaped on the working set"
        }

        test "the marks of a variable font are attached as the reference attaches them, with and without coordinates and pixel sizes" {
            let mutable attached = 0
            let mutable inert = 0
            deviceFonts.Value
            |> Array.iteri (fun index (struct (font, genRun)) ->
                let variants =
                    [| font
                       Font.setVariation (Tag.ofString "wght") 650f font
                       Font.withPpem 12u 12u font
                       Font.withScale 977 1013 font |]
                Gen.sampleWithSeed (Rnd (Seed + 2UL + uint64 index)) 30 800 genRun
                |> Array.iteri (fun position run ->
                    let variant = variants[position % variants.Length]
                    reporting $"device font {index} variant {position % variants.Length}" run (fun () -> ownedAgainstReference variant ImmutableArray<Feature>.Empty run |> ignore)
                    match Execute.createPlan variant run.SegmentProperties ImmutableArray<Feature>.Empty ValueNone with
                    | Error _ -> ()
                    | Ok plan ->
                        inert <- inert + (match (Engine.pairsForFont variant plan.GposPairs).Marks.Equals plan.GposPairs.Marks with | true -> 0 | false -> 1)
                        match Execute.run plan variant ImmutableArray<Feature>.Empty run with
                        | Ok shaped -> attached <- attached + (match shaped.Positions |> Seq.exists (fun glyph -> glyph.XOffset <> 0 || glyph.YOffset <> 0) with | true -> 1 | false -> 0)
                        | Error _ -> ()))
            printfn $"device anchors: {attached} lines with a moved mark, {inert} through the tables of a font whose devices do nothing"
            Expect.isGreaterThan attached 800 "many lines have a moved mark"
            Expect.isGreaterThan inert 800 "many lines read the tables of a font whose devices do nothing"
        }

        test "every pair that composes has a second code point the filter lets through, and a pair excluded from composition does not put its own there" {
            let pairs =
                Array.append
                    (UcdTables.dm2U32 |> Seq.map (fun value -> struct (value >>> 21, ((value >>> 14) &&& 0x7Fu) ||| 0x300u)) |> Seq.toArray)
                    (UcdTables.dm2U64 |> Seq.map (fun value -> struct (uint32 (value >>> 42), uint32 ((value >>> 21) &&& 0x1FFFFFUL))) |> Seq.toArray)
            let composing, excluded = pairs |> Array.partition (fun (struct (first, second)) -> Unicode.composeBySearch first second |> ValueOption.isSome)
            for struct (_, second) in composing do
                Expect.isTrue (Unicode.mightBeSecond second) $"U+{second:X4} is the second of a pair that composes"
            let seconds = composing |> Array.map (fun (struct (_, second)) -> second) |> Set.ofArray
            let points = excluded |> Array.map (fun (struct (_, second)) -> second) |> Array.filter (fun second -> second < 0x10000u && not (seconds.Contains second)) |> Array.distinct
            for second in points do
                Expect.isFalse (Unicode.mightBeSecond second) $"U+{second:X4} is only the second of excluded pairs"
            Expect.contains points 0x5BCu "the dagesh is one of them"
        }
    ]
