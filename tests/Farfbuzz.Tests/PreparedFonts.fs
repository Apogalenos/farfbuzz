module Farfbuzz.Tests.PreparedFonts

open System
open System.Buffers.Binary
open System.Collections.Immutable
open Farfbuzz
open Farfbuzz.OpenType

/// <summary>What is prepared for each lookup of a table, built on first use as a face builds it.</summary>
/// <param name="table">The table.</param>
/// <param name="prepare">What is prepared from a lookup.</param>
let private perLookup (table: LayoutTable<'S>) (prepare: LookupAccel<'S> -> 'T) =
    lazy (Sealed.init table.Lookups.Length (fun lookupIndex -> lazy (prepare table.Lookups[lookupIndex].Value)))

/// <summary>Puts a GSUB table on a font with what a face prepares for its lookups: the dense sets, the rule indexes and the second components.</summary>
/// <param name="table">The table.</param>
/// <param name="font">The font.</param>
let internal withGsub (table: LayoutTable<SubstSubtable>) (font: Font) =
    { font with Ot = { font.Ot with Gsub = lazy table; GsubIndexes = perLookup table RuleIndex.ofSubstLookup } }

/// <summary>Puts a GPOS table on a font with what a face prepares for its lookups: the pair tables, the mark tables, the target sets, the dense
/// sets and the rule indexes.</summary>
/// <param name="table">The table.</param>
/// <param name="font">The font.</param>
let internal withGpos (table: LayoutTable<PosSubtable>) (font: Font) =
    { font with
        Ot =
            { font.Ot with
                Gpos = lazy table
                GposPairTables = perLookup table (fun lookup -> PairTables.ofLookup lookup.Subtables)
                GposPairTablesInert = perLookup table (fun lookup -> PairTables.ofLookupInert lookup.Subtables)
                GposMarkTables = perLookup table (fun lookup -> MarkTables.ofLookup lookup.Subtables)
                GposMarkTablesInert = perLookup table (fun lookup -> MarkTables.ofLookupInert lookup.Subtables)
                GposTargetSets = lazy (LookupGlyphs.targetSetsOf table)
                GposIndexes = perLookup table RuleIndex.ofPosLookup } }

/// <summary>A plan whose map a caller replaces.</summary>
let private template =
    lazy (OtPlan.create (Font.create Face.empty) { Direction = Direction.Ltr; Script = Scripts.Latin; Language = Language.cLocale } ImmutableArray<Feature>.Empty)

/// <summary>Positions a run with the lookups of a table the way a plan of a face does, with everything the face prepares for them.</summary>
/// <param name="font">The font.</param>
/// <param name="table">The table.</param>
/// <param name="maps">The map's lookups.</param>
/// <param name="stages">The map's stages.</param>
/// <param name="run">The run.</param>
let internal positionPrepared (font: Font) (table: LayoutTable<PosSubtable>) (maps: ImmutableArray<LookupMap>) (stages: ImmutableArray<StageMap>) (run: GlyphRun) =
    let prepared = withGpos table font
    let plan = { template.Value with Map = { template.Value.Map with GposLookups = maps; GposStages = stages } }
    let covered = Engine.gposLookupCoveredOf table maps
    let glyphLookups = Engine.gposGlyphLookupsOf table maps
    Engine.positionPlanned plan prepared covered glyphLookups (Engine.gposPairs plan prepared covered glyphLookups) run

/// <summary>The tables of a single-face font file.</summary>
/// <param name="source">The font bytes.</param>
let private tablesOf (source: ReadOnlyMemory<byte>) =
    let word (offset: int) = BinaryPrimitives.ReadUInt32BigEndian (source.Span.Slice(offset, 4))
    let count = int (BinaryPrimitives.ReadUInt16BigEndian (source.Span.Slice(4, 2)))
    [ for record in 0 .. count - 1 ->
        let start = 12 + 16 * record
        LanguagePrimitives.UInt32WithMeasure<tag> (word start), source.Slice(int (word (start + 8)), int (word (start + 12))).ToArray() ]

/// <summary>A font file with one table of another file added, or put in the place of its own.</summary>
/// <param name="tag">The table.</param>
/// <param name="donor">The font the table comes from.</param>
/// <param name="source">The font.</param>
let withTableOf (tag: Tag) (donor: ReadOnlyMemory<byte>) (source: ReadOnlyMemory<byte>) =
    let kept = tablesOf source |> List.filter (fun (name, _) -> name <> tag)
    let added = tablesOf donor |> List.filter (fun (name, _) -> name = tag)
    let padded (bytes: byte array) = Array.append bytes (Array.zeroCreate ((4 - bytes.Length % 4) % 4))
    SfntBuilder.sfnt 0x00010000u (kept @ added |> List.sortBy (fun (name, _) -> uint32 name) |> List.map (fun (name, bytes) -> name, padded bytes)) |> ReadOnlyMemory
