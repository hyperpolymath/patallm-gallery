-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) Jonathan D.A. Jewell <j.d.a.jewell@open.ac.uk>
||| SPDX-License-Identifier: MPL-2.0
||| DYADT Memory Layouts
|||
||| Memory layouts of the C-compatible structs used in DYADT's verification
||| pipeline. For each of the four fixed layouts below it proves that every
||| field offset is a multiple of the field's alignment, that every field ends
||| within the struct, and that the furthest field ends at the total size.
||| These are statements about the numbers written here; they are not checked
||| against the compiled Zig structs.
|||
||| @see https://en.wikipedia.org/wiki/Data_structure_alignment

module Abi.Layout

import Abi.Types
import Data.Vect
import Data.Vect.Quantifiers
import Data.So

%default total

--------------------------------------------------------------------------------
-- Alignment Invariants
--------------------------------------------------------------------------------

||| Predicate: n divides m
public export
data Divides : (n, m : Nat) -> Type where
  MkDivides : (k : Nat) -> (0 prf : m = k * n) -> Divides n m

||| Calculate padding required for an offset to meet alignment
public export
paddingFor : (offset : Nat) -> (alignment : Nat) -> Nat
paddingFor offset 0 = 0
paddingFor offset alignment =
  let m = offset `mod` alignment in
  if m == 0
    then 0
    else alignment `minus` m

||| Align a size up to the next multiple of alignment
public export
alignUp : (size : Nat) -> (alignment : Nat) -> Nat
alignUp size alignment =
  size + paddingFor size alignment

--------------------------------------------------------------------------------
-- Struct Model
--------------------------------------------------------------------------------

||| A field in a struct with its offset and size
public export
record Field where
  constructor MkField
  name : String
  offset : Nat
  size : Nat
  alignment : Nat

||| A struct layout: fields, total size and alignment, where the alignment
||| divides the total size
public export
record StructLayout where
  constructor MkStructLayout
  {n : Nat}
  fields : Vect n Field
  totalSize : Nat
  alignment : Nat
  {auto 0 aligned : Divides alignment totalSize}

||| The largest `offset + size` over the fields (0 when there are none)
public export
fieldsEnd : Vect k Field -> Nat
fieldsEnd [] = 0
fieldsEnd (f :: fs) = max (f.offset + f.size) (fieldsEnd fs)

--------------------------------------------------------------------------------
-- Compliance Predicates
--------------------------------------------------------------------------------

||| Proof that all fields in a struct are correctly aligned
public export
data FieldsAligned : Vect k Field -> Type where
  NoFields : FieldsAligned []
  ConsField :
    (f : Field) ->
    (rest : Vect k Field) ->
    (0 prf : Divides f.alignment f.offset) ->
    FieldsAligned rest ->
    FieldsAligned (f :: rest)

||| Predicate: every field offset is a multiple of the field's alignment
public export
data CABICompliant : StructLayout -> Type where
  CABIOk : (l : StructLayout) ->
           (0 prf : FieldsAligned l.fields) ->
           CABICompliant l

--------------------------------------------------------------------------------
-- DYADT Struct Layouts
--------------------------------------------------------------------------------

||| LayerResultFFI layout
||| Field order and types follow `LayerResult` in the Zig side
public export
layerResultLayout : StructLayout
layerResultLayout =
  MkStructLayout
    [ MkField "layer"      0  4 4     -- u32 at offset 0
    , MkField "verdict"    4  4 4     -- u32 at offset 4
    , MkField "confidence" 8  8 8     -- f64 at offset 8
    ]
    16  -- Total size: 16 bytes
    8   -- Alignment: 8 bytes (due to f64)
    {aligned = MkDivides 2 Refl}

||| VoteFFI layout
||| Field order and types follow `Vote` in the Zig side. It holds the numeric
||| fields of a vote only; voter and reasoning are strings, handled separately.
public export
voteLayout : StructLayout
voteLayout =
  MkStructLayout
    [ MkField "decision"   0  4 4     -- u32 at offset 0 (VoteDecision)
    , MkField "_pad0"      4  4 4     -- padding for alignment
    , MkField "confidence" 8  8 8     -- f64 at offset 8
    , MkField "weight"     16 8 8     -- f64 at offset 16
    ]
    24  -- Total size: 24 bytes
    8   -- Alignment: 8 bytes (due to f64)
    {aligned = MkDivides 3 Refl}

||| EnsembleResultFFI layout
||| Field order and types follow `EnsembleResult` in the Zig side (the list of
||| votes is not part of the struct)
public export
ensembleResultLayout : StructLayout
ensembleResultLayout =
  MkStructLayout
    [ MkField "approve_weight"    0  8 8    -- f64 at offset 0
    , MkField "reject_weight"     8  8 8    -- f64 at offset 8
    , MkField "abstain_count"     16 4 4    -- u32 at offset 16
    , MkField "suggested_verdict" 20 4 4    -- u32 at offset 20 (Verdict)
    , MkField "vote_count"        24 4 4    -- u32 at offset 24
    , MkField "_pad0"             28 4 4    -- padding for 8-byte alignment
    ]
    32  -- Total size: 32 bytes
    8   -- Alignment: 8 bytes (due to f64)
    {aligned = MkDivides 4 Refl}

||| Verification report summary layout
||| Field order and types follow `ReportSummary` in the Zig side. No bound
||| function passes this struct; full reports are passed as JSON strings.
public export
reportSummaryLayout : StructLayout
reportSummaryLayout =
  MkStructLayout
    [ MkField "verdict"        0  4 4     -- u32 at offset 0 (Verdict)
    , MkField "layer_count"    4  4 4     -- u32 at offset 4
    , MkField "confidence"     8  8 8     -- f64 at offset 8 (aggregate)
    , MkField "violation_count" 16 4 4    -- u32 at offset 16
    , MkField "_pad0"          20 4 4     -- padding
    ]
    24  -- Total size: 24 bytes
    8   -- Alignment: 8 bytes
    {aligned = MkDivides 3 Refl}

--------------------------------------------------------------------------------
-- Field Alignment Proofs
--------------------------------------------------------------------------------

||| Proof that every LayerResult field is aligned
export
layerResultValid : CABICompliant Abi.Layout.layerResultLayout
layerResultValid =
  CABIOk Abi.Layout.layerResultLayout (
    ConsField (MkField "layer" 0 4 4) _ (MkDivides 0 Refl) (
    ConsField (MkField "verdict" 4 4 4) _ (MkDivides 1 Refl) (
    ConsField (MkField "confidence" 8 8 8) _ (MkDivides 1 Refl) (
    NoFields))))

||| Proof that every Vote field is aligned
export
voteLayoutValid : CABICompliant Abi.Layout.voteLayout
voteLayoutValid =
  CABIOk Abi.Layout.voteLayout (
    ConsField (MkField "decision" 0 4 4) _ (MkDivides 0 Refl) (
    ConsField (MkField "_pad0" 4 4 4) _ (MkDivides 1 Refl) (
    ConsField (MkField "confidence" 8 8 8) _ (MkDivides 1 Refl) (
    ConsField (MkField "weight" 16 8 8) _ (MkDivides 2 Refl) (
    NoFields)))))

||| Proof that every EnsembleResult field is aligned
export
ensembleResultValid : CABICompliant Abi.Layout.ensembleResultLayout
ensembleResultValid =
  CABIOk Abi.Layout.ensembleResultLayout (
    ConsField (MkField "approve_weight" 0 8 8) _ (MkDivides 0 Refl) (
    ConsField (MkField "reject_weight" 8 8 8) _ (MkDivides 1 Refl) (
    ConsField (MkField "abstain_count" 16 4 4) _ (MkDivides 4 Refl) (
    ConsField (MkField "suggested_verdict" 20 4 4) _ (MkDivides 5 Refl) (
    ConsField (MkField "vote_count" 24 4 4) _ (MkDivides 6 Refl) (
    ConsField (MkField "_pad0" 28 4 4) _ (MkDivides 7 Refl) (
    NoFields)))))))

||| Proof that every report summary field is aligned
export
reportSummaryValid : CABICompliant Abi.Layout.reportSummaryLayout
reportSummaryValid =
  CABIOk Abi.Layout.reportSummaryLayout (
    ConsField (MkField "verdict" 0 4 4) _ (MkDivides 0 Refl) (
    ConsField (MkField "layer_count" 4 4 4) _ (MkDivides 1 Refl) (
    ConsField (MkField "confidence" 8 8 8) _ (MkDivides 1 Refl) (
    ConsField (MkField "violation_count" 16 4 4) _ (MkDivides 4 Refl) (
    ConsField (MkField "_pad0" 20 4 4) _ (MkDivides 5 Refl) (
    NoFields))))))

--------------------------------------------------------------------------------
-- Total Sizes
--------------------------------------------------------------------------------

||| The furthest LayerResult field ends at the total size (16)
export
layerResultFieldsEnd :
  fieldsEnd Abi.Layout.layerResultLayout.fields
    = Abi.Layout.layerResultLayout.totalSize
layerResultFieldsEnd = Refl

||| The furthest Vote field ends at the total size (24)
export
voteFieldsEnd :
  fieldsEnd Abi.Layout.voteLayout.fields = Abi.Layout.voteLayout.totalSize
voteFieldsEnd = Refl

||| The furthest EnsembleResult field ends at the total size (32)
export
ensembleResultFieldsEnd :
  fieldsEnd Abi.Layout.ensembleResultLayout.fields
    = Abi.Layout.ensembleResultLayout.totalSize
ensembleResultFieldsEnd = Refl

||| The furthest report summary field ends at the total size (24)
export
reportSummaryFieldsEnd :
  fieldsEnd Abi.Layout.reportSummaryLayout.fields
    = Abi.Layout.reportSummaryLayout.totalSize
reportSummaryFieldsEnd = Refl

--------------------------------------------------------------------------------
-- Offset Calculation
--------------------------------------------------------------------------------

||| Look a field up by name, returning its index and the field
public export
fieldOffset : (layout : StructLayout) -> (fieldName : String) -> Maybe (n : Nat ** Field)
fieldOffset layout name =
  case findIndex (\f => f.name == name) layout.fields of
    Just idx => Just (finToNat idx ** index idx layout.fields)
    Nothing => Nothing

||| Every LayerResult field ends within the struct
export
layerResultInBounds :
  All (\f => So (f.offset + f.size <= Abi.Layout.layerResultLayout.totalSize))
      Abi.Layout.layerResultLayout.fields
layerResultInBounds = [Oh, Oh, Oh]

||| Every Vote field ends within the struct
export
voteInBounds :
  All (\f => So (f.offset + f.size <= Abi.Layout.voteLayout.totalSize))
      Abi.Layout.voteLayout.fields
voteInBounds = [Oh, Oh, Oh, Oh]

||| Every EnsembleResult field ends within the struct
export
ensembleResultInBounds :
  All (\f => So (f.offset + f.size <= Abi.Layout.ensembleResultLayout.totalSize))
      Abi.Layout.ensembleResultLayout.fields
ensembleResultInBounds = [Oh, Oh, Oh, Oh, Oh, Oh]

||| Every report summary field ends within the struct
export
reportSummaryInBounds :
  All (\f => So (f.offset + f.size <= Abi.Layout.reportSummaryLayout.totalSize))
      Abi.Layout.reportSummaryLayout.fields
reportSummaryInBounds = [Oh, Oh, Oh, Oh, Oh]
