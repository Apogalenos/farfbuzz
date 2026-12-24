module Farfbuzz.Tests.Shape.UnitProofTests

open System
open System.Collections.Immutable
open Expecto
open FsCheck
open FsCheck.FSharp
open Farfbuzz
open Farfbuzz.Harness
open Farfbuzz.Tests

/// <summary>The seed of the random lines, fixed so a failure replays.</summary>
[<Literal>]
let private Seed = 0x50524F4FUL

/// <summary>The path of a Nastaliq, a Naskh of many ligatures, and a font whose lookups skip base glyphs.</summary>
let private nastaliq, private amiri, private gulzar = "perf/fonts/NotoNastaliqUrdu-Regular.ttf", "perf/fonts/Amiri-Regular.ttf", "perf/fonts/Gulzar-Regular.ttf"

/// <summary>The path of a Thai font with a GSUB script for Thai.</summary>
let private kanit = "test/fuzzing/fonts/kanit.ttf"

/// <summary>A subset of the Nastaliq that holds alef and lam and no space.</summary>
let private spaceless = "test/subset/data/expected/layout.notonastaliqurdu/NotoNastaliqUrdu-Regular.default.627,644.ttf"

/// <summary>The run of a text in a script.</summary>
/// <param name="script">The script.</param>
/// <param name="direction">The direction.</param>
/// <param name="text">The text.</param>
/// <returns>The run.</returns>
let private runIn script direction (text: string) =
    let codepoints = text.EnumerateRunes() |> Seq.map (fun rune -> uint32 rune.Value) |> Seq.toArray
    GlyphRun.addCodepoints (ReadOnlySpan codepoints) 0 codepoints.Length GlyphRun.empty |> GlyphRun.withDirection direction |> GlyphRun.withScript script

/// <summary>A font of the upstream files with its plan for a script.</summary>
/// <param name="script">The script.</param>
/// <param name="path">The path.</param>
/// <param name="direction">The direction of the plan.</param>
/// <param name="features">The user features.</param>
/// <returns>The font and the plan.</returns>
let private plannedIn script path direction (features: Feature list) =
    let font = Font.create (Face.create (UpstreamFiles.read path) 0u)
    struct (font, OtPlan.create font (GlyphRun.segmentProperties (runIn script direction "")) (ImmutableArray.CreateRange features))

/// <summary>A font of the upstream files with its Arabic plan.</summary>
/// <param name="path">The path.</param>
/// <param name="direction">The direction of the plan.</param>
/// <param name="features">The user features.</param>
/// <returns>The font and the plan.</returns>
let private planned path direction (features: Feature list) = plannedIn Scripts.Arabic path direction features

/// <summary>The cutter of a font for a script: the places a text is cut at, each the number of a unit's first character, or nothing when the text has a
/// character the proof does not serve.</summary>
/// <param name="script">The script.</param>
/// <param name="direction">The direction of its lines.</param>
/// <param name="path">The font's path.</param>
/// <returns>The function from a text to the places.</returns>
let private cutterIn script direction path =
    let struct (font, plan) = plannedIn script path direction []
    match UnitProver.create plan font with
    | ValueNone -> failtest $"{path} is refused"
    | ValueSome proof ->
        let prover: LetterProver = { Plan = UnitProver.proverOf plan font proof }
        fun text ->
            let run = runIn script direction text
            let starts: int array = Array.zeroCreate (run.Infos.Length + 1)
            let units = UnitKernel.cut prover proof (run.Infos.AsSpan()) (Span starts) |> TailCalls.settle
            match units with
            | 0 -> []
            | _ -> List.ofArray starts[.. units]

/// <summary>The cutter of a font for Arabic lines.</summary>
/// <param name="path">The font's path.</param>
/// <returns>The function from a text to the places.</returns>
let private cutter path = cutterIn Scripts.Arabic Rtl path

/// <summary>Whether a text is one unit.</summary>
/// <param name="cut">The cutter.</param>
/// <param name="text">The text.</param>
/// <returns>True when it is not cut.</returns>
let private isWhole (cut: string -> int list) text = List.length (cut text) = 2

/// <summary>Letters that join on neither side or only on their right, so that a letter after one starts anew.</summary>
let private closing = [ "ا"; "د"; "ذ"; "ر"; "ز"; "ژ"; "و"; "ة"; "ء" ]

/// <summary>Letters of every shape, to follow those.</summary>
let private following = closing @ [ "ب"; "ج"; "س"; "ص"; "ط"; "ع"; "ف"; "ق"; "ک"; "ل"; "م"; "ن"; "ه"; "ی" ]

/// <summary>The tests of the proof of independent letters: each line that once broke a model of it is a named case.</summary>
[<Tests>]
let tests =
    testList "unit proof" [
        test "a tatweel, which Nastaliq turns into a glyph it calls a mark, takes part in no boundary" {
            let cut = cutter nastaliq
            let line = "ب\u200Cدبإـ شی"
            let tatweel = line.IndexOf 'ـ'
            Expect.equal (cut line) [ 0; tatweel + 2; line.Length ] "the only boundary is after the space"
            Expect.isTrue (isWhole cut "دـد") "no boundary on either side of a tatweel"
            Expect.isFalse (isWhole cut "دد") "the same letters without it are apart"
        }
        test "a joiner is looked through: letters no boundary parts are not parted by a zero-width non-joiner between them" {
            let cut = cutter amiri
            Expect.isTrue (isWhole cut "وا") "Amiri kerns waw and alef"
            Expect.isTrue (isWhole cut "و\u200Cا") "and does so across the joiner"
            for path in [ amiri; nastaliq ] do
                let cut = cutter path
                for before, after in List.allPairs closing following do
                    match isWhole cut (before + after) with
                    | true -> Expect.isTrue (isWhole cut $"{before}\u200C{after}") $"{path}: {before} and {after} across a joiner"
                    | false -> ()
        }
        test "a space is context like any glyph: a final alef and a space are one unit in Nastaliq" {
            let cut = cutter nastaliq
            Expect.equal (cut "با ب") [ 0; 3; 4 ] "the space belongs to the alef that ends a word"
            Expect.equal (cut "ا ا") [ 0; 1; 2; 3 ] "and stands alone after an isolated alef"
        }
        test "a mark that composes with a letter keeps its neighbours, one that does not only its letter" {
            let cut = cutter amiri
            Expect.isTrue (isWhole cut "ا\u0653ب") "a madda above composes with the alef"
            Expect.equal (cut "دَد") [ 0; 2; 3 ] "a fatha stays with its letter"
        }
        test "a font without a space serves no ignorable, since there they are deleted and their clusters merged" {
            Expect.isEmpty (cutter spaceless "ل\u200Cل") "a line with a joiner is not cut at all"
            Expect.isNonEmpty (cutter spaceless "لا") "a line without one is"
            Expect.isNonEmpty (cutter nastaliq "ل\u200Cل") "nor is a joiner refused where the font has a space"
        }
        test "a line that starts with a mark or a joiner, or has a character of no served block, is not cut" {
            let cut = cutter amiri
            for line in [ "\u064Eب"; "\u200Cب"; "ب中"; "ب\U0001F600"; "ب\uFE0F" ] do
                Expect.isEmpty (cut line) line
        }
        test "Gulzar, whose lookups skip base glyphs, has no proof and no program" {
            let struct (font, plan) = planned gulzar Rtl []
            Expect.isTrue (ValueOption.isNone (UnitProver.create plan font)) "no proof"
            Expect.isTrue (ValueOption.isNone (UnitReuse.program plan font)) "no program"
        }
        test "a plan that runs left to right, or that has a feature on a part of the line, has no proof" {
            let struct (font, plan) = planned amiri Ltr []
            Expect.isTrue (ValueOption.isNone (UnitProver.create plan font)) "left to right"
            for spelled, served in [ "kern[1:3]=0", false; "aalt[2:]=1", false; "kern=0", true; "ss01", true ] do
                let feature = match Feature.parse spelled with | Ok feature -> feature | Error _ -> failtest spelled
                let struct (font, plan) = planned amiri Rtl [ feature ]
                Expect.equal (ValueOption.isSome (UnitProver.create plan font)) served spelled
        }
        test "the units of a line follow each other from its first character to its last" {
            let letters = Gen.elements [ for c in Seq.concat [ seq { 0x0621 .. 0x063A }; seq { 0x0640 .. 0x0655 }; seq { 0x0660 .. 0x06D3 }; [ 0x20; 0x200C; 0x200D; 0x41 ] ] -> char c ]
            let lines = Gen.sampleWithSeed (Rnd Seed) 30 2000 (Gen.arrayOf letters |> Gen.map String)
            for path in [ amiri; nastaliq ] do
                let cut = cutter path
                for line in lines do
                    match cut line with
                    | [] -> ()
                    | starts ->
                        Expect.equal struct (List.head starts, List.last starts) struct (0, line.Length) line
                        Expect.isTrue (List.pairwise starts |> List.forall (fun (at, next) -> at < next)) line
        }
        test "a Thai sara am belongs to the letter before it, whatever marks stand between them" {
            let cut = cutterIn Scripts.Thai Ltr kanit
            Expect.equal (cut "นนน") [ 0; 1; 2; 3 ] "letters that no rule brings together are apart"
            for syllable in [ "น\u0E33"; "น\u0E49\u0E33"; "น\u0E38\u0E33"; "น\u0E31\u0E48\u0E33"; "น\u200B\u0E33"; "น\u0E33\u0E33" ] do
                Expect.equal (cut $"น{syllable}น") [ 0; 1; 1 + syllable.Length; 2 + syllable.Length ] $"{syllable} between two letters"
        }
        test "a Thai line is not cut when it starts with a sara am or a mark, or has a character the nikhahit moves over that is no mark, or one of another writing" {
            let cut = cutterIn Scripts.Thai Ltr kanit
            for line in [ "\u0E33น"; "\u0E48น"; "น\u0E3Bน"; "น\u0E3B\u0E33"; "นລ"; "นب" ] do
                Expect.isEmpty (cut line) line
            Expect.isNonEmpty (cut "น a1") "Latin and digits are served"
            Expect.isEmpty (cutter amiri "بน") "Thai is not, in an Arabic line"
        }
        test "a Thai plan has a proof only from left to right in a font with a GSUB script for Thai" {
            for path, direction, served in [ kanit, Ltr, true; kanit, Rtl, false; kanit, Ttb, false; amiri, Ltr, false ] do
                let struct (font, plan) = plannedIn Scripts.Thai path direction []
                Expect.equal (ValueOption.isSome (UnitProver.create plan font)) served $"{path}, {direction}"
            let struct (font, plan) = plannedIn Scripts.Lao kanit Ltr []
            Expect.isTrue (ValueOption.isNone (UnitProver.create plan font)) "Lao has none"
        }
    ]
