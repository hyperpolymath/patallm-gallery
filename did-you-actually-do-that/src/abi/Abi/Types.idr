-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) Jonathan D.A. Jewell <j.d.a.jewell@open.ac.uk>
||| SPDX-License-Identifier: MPL-2.0
||| DYADT ABI Type Definitions
|||
||| This module defines the Application Binary Interface (ABI) for
||| did-you-actually-do-that (DYADT) — the verification framework that
||| catches when LLMs claim work they haven't done.
|||
||| Its Zig side is src/main.zig of the FFI directory. `Result`, `Verdict` and
||| `VoteDecision` carry the same integer codes as the Zig enums of those names.
|||
||| @see https://idris2.readthedocs.io for Idris2 documentation

module Abi.Types

import Data.Bits
import Data.So
import Data.Vect
import Decidable.Equality

%default total

--------------------------------------------------------------------------------
-- Platform Model
--------------------------------------------------------------------------------

||| Target platforms for the FFI bridge
public export
data Platform = Linux | MacOS | Windows | WASM | RISCV

||| Pointer size in bits per platform
public export
ptrSize : Platform -> Nat
ptrSize Linux = 64
ptrSize MacOS = 64
ptrSize Windows = 64
ptrSize WASM = 32
ptrSize RISCV = 64

||| The platform assumed by this model. It is fixed to Linux, not detected.
public export
thisPlatform : Platform
thisPlatform = Linux

--------------------------------------------------------------------------------
-- Core Result Type
--------------------------------------------------------------------------------

||| Result codes for FFI operations. The Zig side is `Result = enum(c_int)`.
public export
data Result : Type where
  ||| Operation succeeded
  Ok : Result
  ||| Generic error
  Error : Result
  ||| Invalid parameter provided
  InvalidParam : Result
  ||| Out of memory
  OutOfMemory : Result
  ||| Null pointer encountered
  NullPointer : Result
  ||| Claim verification failed
  VerificationFailed : Result
  ||| SLM ensemble timeout
  EnsembleTimeout : Result

||| The C integer each constructor crosses the seam as
public export
resultCode : Result -> Bits32
resultCode Ok = 0
resultCode Error = 1
resultCode InvalidParam = 2
resultCode OutOfMemory = 3
resultCode NullPointer = 4
resultCode VerificationFailed = 5
resultCode EnsembleTimeout = 6

||| Decode a C integer from the seam. Anything outside the table is Nothing.
public export
fromCode : Bits32 -> Maybe Result
fromCode 0 = Just Ok
fromCode 1 = Just Error
fromCode 2 = Just InvalidParam
fromCode 3 = Just OutOfMemory
fromCode 4 = Just NullPointer
fromCode 5 = Just VerificationFailed
fromCode 6 = Just EnsembleTimeout
fromCode _ = Nothing

||| The code table round-trips: decoding what we encode gives back the
||| constructor.
export
fromCodeResultCode : (r : Result) -> fromCode (resultCode r) = Just r
fromCodeResultCode Ok = Refl
fromCodeResultCode Error = Refl
fromCodeResultCode InvalidParam = Refl
fromCodeResultCode OutOfMemory = Refl
fromCodeResultCode NullPointer = Refl
fromCodeResultCode VerificationFailed = Refl
fromCodeResultCode EnsembleTimeout = Refl

||| `Just` is injective (local, so the proof below needs no extra import).
justInjective : {0 x, y : a} -> Just x = Just y -> x = y
justInjective Refl = Refl

||| No two constructors share a code. Derived from the round trip alone.
export
resultCodeInjective : (a, b : Result) -> resultCode a = resultCode b -> a = b
resultCodeInjective a b prf =
  justInjective (trans (sym (fromCodeResultCode a))
                       (trans (cong fromCode prf) (fromCodeResultCode b)))

||| Results are decidably equal (one clause per pair)
public export
DecEq Result where
  decEq Ok Ok = Yes Refl
  decEq Ok Error = No (\case Refl impossible)
  decEq Ok InvalidParam = No (\case Refl impossible)
  decEq Ok OutOfMemory = No (\case Refl impossible)
  decEq Ok NullPointer = No (\case Refl impossible)
  decEq Ok VerificationFailed = No (\case Refl impossible)
  decEq Ok EnsembleTimeout = No (\case Refl impossible)
  decEq Error Ok = No (\case Refl impossible)
  decEq Error Error = Yes Refl
  decEq Error InvalidParam = No (\case Refl impossible)
  decEq Error OutOfMemory = No (\case Refl impossible)
  decEq Error NullPointer = No (\case Refl impossible)
  decEq Error VerificationFailed = No (\case Refl impossible)
  decEq Error EnsembleTimeout = No (\case Refl impossible)
  decEq InvalidParam Ok = No (\case Refl impossible)
  decEq InvalidParam Error = No (\case Refl impossible)
  decEq InvalidParam InvalidParam = Yes Refl
  decEq InvalidParam OutOfMemory = No (\case Refl impossible)
  decEq InvalidParam NullPointer = No (\case Refl impossible)
  decEq InvalidParam VerificationFailed = No (\case Refl impossible)
  decEq InvalidParam EnsembleTimeout = No (\case Refl impossible)
  decEq OutOfMemory Ok = No (\case Refl impossible)
  decEq OutOfMemory Error = No (\case Refl impossible)
  decEq OutOfMemory InvalidParam = No (\case Refl impossible)
  decEq OutOfMemory OutOfMemory = Yes Refl
  decEq OutOfMemory NullPointer = No (\case Refl impossible)
  decEq OutOfMemory VerificationFailed = No (\case Refl impossible)
  decEq OutOfMemory EnsembleTimeout = No (\case Refl impossible)
  decEq NullPointer Ok = No (\case Refl impossible)
  decEq NullPointer Error = No (\case Refl impossible)
  decEq NullPointer InvalidParam = No (\case Refl impossible)
  decEq NullPointer OutOfMemory = No (\case Refl impossible)
  decEq NullPointer NullPointer = Yes Refl
  decEq NullPointer VerificationFailed = No (\case Refl impossible)
  decEq NullPointer EnsembleTimeout = No (\case Refl impossible)
  decEq VerificationFailed Ok = No (\case Refl impossible)
  decEq VerificationFailed Error = No (\case Refl impossible)
  decEq VerificationFailed InvalidParam = No (\case Refl impossible)
  decEq VerificationFailed OutOfMemory = No (\case Refl impossible)
  decEq VerificationFailed NullPointer = No (\case Refl impossible)
  decEq VerificationFailed VerificationFailed = Yes Refl
  decEq VerificationFailed EnsembleTimeout = No (\case Refl impossible)
  decEq EnsembleTimeout Ok = No (\case Refl impossible)
  decEq EnsembleTimeout Error = No (\case Refl impossible)
  decEq EnsembleTimeout InvalidParam = No (\case Refl impossible)
  decEq EnsembleTimeout OutOfMemory = No (\case Refl impossible)
  decEq EnsembleTimeout NullPointer = No (\case Refl impossible)
  decEq EnsembleTimeout VerificationFailed = No (\case Refl impossible)
  decEq EnsembleTimeout EnsembleTimeout = Yes Refl

--------------------------------------------------------------------------------
-- Verification Domain Types
--------------------------------------------------------------------------------

||| Verification verdicts
||| Same codes as the Zig `Verdict` enum
public export
data Verdict : Type where
  ||| Evidence confirms the claim
  Confirmed : Verdict
  ||| Evidence refutes the claim
  Refuted : Verdict
  ||| Evidence is ambiguous
  Inconclusive : Verdict
  ||| Not enough evidence to judge
  Unverifiable : Verdict

||| Convert Verdict to C integer
public export
verdictToInt : Verdict -> Bits32
verdictToInt Confirmed = 0
verdictToInt Refuted = 1
verdictToInt Inconclusive = 2
verdictToInt Unverifiable = 3

||| Convert C integer to Verdict
public export
verdictFromInt : Bits32 -> Maybe Verdict
verdictFromInt 0 = Just Confirmed
verdictFromInt 1 = Just Refuted
verdictFromInt 2 = Just Inconclusive
verdictFromInt 3 = Just Unverifiable
verdictFromInt _ = Nothing

||| Verdicts are decidably equal (one clause per pair)
public export
DecEq Verdict where
  decEq Confirmed Confirmed = Yes Refl
  decEq Confirmed Refuted = No (\case Refl impossible)
  decEq Confirmed Inconclusive = No (\case Refl impossible)
  decEq Confirmed Unverifiable = No (\case Refl impossible)
  decEq Refuted Confirmed = No (\case Refl impossible)
  decEq Refuted Refuted = Yes Refl
  decEq Refuted Inconclusive = No (\case Refl impossible)
  decEq Refuted Unverifiable = No (\case Refl impossible)
  decEq Inconclusive Confirmed = No (\case Refl impossible)
  decEq Inconclusive Refuted = No (\case Refl impossible)
  decEq Inconclusive Inconclusive = Yes Refl
  decEq Inconclusive Unverifiable = No (\case Refl impossible)
  decEq Unverifiable Confirmed = No (\case Refl impossible)
  decEq Unverifiable Refuted = No (\case Refl impossible)
  decEq Unverifiable Inconclusive = No (\case Refl impossible)
  decEq Unverifiable Unverifiable = Yes Refl

||| SLM vote decisions
||| Same codes as the Zig `VoteDecision` enum
public export
data VoteDecision : Type where
  ||| Work appears genuinely completed
  Approve : VoteDecision
  ||| Work appears incomplete, fabricated, or sloppy
  Reject : VoteDecision
  ||| Cannot determine (insufficient evidence)
  Abstain : VoteDecision

||| Convert VoteDecision to C integer
public export
voteDecisionToInt : VoteDecision -> Bits32
voteDecisionToInt Approve = 0
voteDecisionToInt Reject = 1
voteDecisionToInt Abstain = 2

||| Convert C integer to VoteDecision
public export
voteDecisionFromInt : Bits32 -> Maybe VoteDecision
voteDecisionFromInt 0 = Just Approve
voteDecisionFromInt 1 = Just Reject
voteDecisionFromInt 2 = Just Abstain
voteDecisionFromInt _ = Nothing

||| The 12 violation categories from cognitive-gating
public export
data ViolationCategory : Type where
  IncompleteImplementation : ViolationCategory
  MissingErrorHandling : ViolationCategory
  UntestedCodePaths : ViolationCategory
  StubPlaceholderLeftInPlace : ViolationCategory
  ClaimedButNonExistentFile : ViolationCategory
  BrokenImportsExports : ViolationCategory
  RegressionIntroduced : ViolationCategory
  DocumentationMismatch : ViolationCategory
  DependencyNotAdded : ViolationCategory
  ConfigurationNotUpdated : ViolationCategory
  TestNotActuallyRun : ViolationCategory
  ScopeSilentlyReduced : ViolationCategory

||| Convert ViolationCategory to C integer (1-indexed, as the Zig enum)
public export
violationToInt : ViolationCategory -> Bits32
violationToInt IncompleteImplementation = 1
violationToInt MissingErrorHandling = 2
violationToInt UntestedCodePaths = 3
violationToInt StubPlaceholderLeftInPlace = 4
violationToInt ClaimedButNonExistentFile = 5
violationToInt BrokenImportsExports = 6
violationToInt RegressionIntroduced = 7
violationToInt DocumentationMismatch = 8
violationToInt DependencyNotAdded = 9
violationToInt ConfigurationNotUpdated = 10
violationToInt TestNotActuallyRun = 11
violationToInt ScopeSilentlyReduced = 12

||| The 12 verification layers
public export
data VerificationLayer : Type where
  FileExistence : VerificationLayer
  ContentHash : VerificationLayer
  SyntacticValidity : VerificationLayer
  SemanticIntegrity : VerificationLayer
  TestExecution : VerificationLayer
  DiffCoherence : VerificationLayer
  DependencyResolution : VerificationLayer
  CrossReference : VerificationLayer
  CompletenessAudit : VerificationLayer
  RegressionGuard : VerificationLayer
  SlmConsensus : VerificationLayer
  PatternLearning : VerificationLayer

||| Convert VerificationLayer to C integer (0-indexed)
public export
layerToInt : VerificationLayer -> Bits32
layerToInt FileExistence = 0
layerToInt ContentHash = 1
layerToInt SyntacticValidity = 2
layerToInt SemanticIntegrity = 3
layerToInt TestExecution = 4
layerToInt DiffCoherence = 5
layerToInt DependencyResolution = 6
layerToInt CrossReference = 7
layerToInt CompletenessAudit = 8
layerToInt RegressionGuard = 9
layerToInt SlmConsensus = 10
layerToInt PatternLearning = 11

--------------------------------------------------------------------------------
-- Opaque Handles
--------------------------------------------------------------------------------

||| Opaque handle for library resources
||| Invariant: Handle pointer must be non-null
public export
record Handle where
  constructor MkHandle
  ptr : Bits64
  0 prf : So (ptr /= 0)

||| Returns Nothing if pointer is null
public export
createHandle : Bits64 -> Maybe Handle
createHandle 0 = Nothing
createHandle ptr = case decSo (ptr /= 0) of
  Yes p => Just (MkHandle ptr p)
  No _ => Nothing

--------------------------------------------------------------------------------
-- C-Types Mapping
--------------------------------------------------------------------------------

||| Tagged types for C-FFI boundary
public export
data CType = CInt | CUInt | CLong | CULong | CPtrType

||| Pointer type for platform. Simplified: 64 bits for every platform.
public export
CPtr : Platform -> CType -> Type
CPtr p _ = Bits64

--------------------------------------------------------------------------------
-- DYADT C-Compatible Structs
--------------------------------------------------------------------------------

||| LayerResult: result from a single verification layer
||| C layout: { layer: u32, verdict: u32, confidence: f64 }, 16 bytes
||| (see Abi.Layout.layerResultLayout)
public export
record LayerResultFFI where
  constructor MkLayerResultFFI
  layer : Bits32        -- VerificationLayer as u32
  verdict : Bits32      -- Verdict as u32
  confidence : Double   -- 0.0 to 1.0

||| EnsembleResultFFI: aggregated result from SLM ensemble
||| C layout: { approve_weight: f64, reject_weight: f64, abstain_count: u32,
|||             suggested_verdict: u32, vote_count: u32, padding: [4]u8 },
||| 32 bytes (see Abi.Layout.ensembleResultLayout)
public export
record EnsembleResultFFI where
  constructor MkEnsembleResultFFI
  approveWeight : Double     -- Total approve weight
  rejectWeight : Double      -- Total reject weight
  abstainCount : Bits32      -- Number of abstain votes
  suggestedVerdict : Bits32  -- Verdict as u32
  voteCount : Bits32         -- Number of votes cast

||| VoteFFI: a single SLM vote
||| C layout: { decision: u32, padding: [4]u8, confidence: f64, weight: f64 },
||| 24 bytes (see Abi.Layout.voteLayout)
public export
record VoteFFI where
  constructor MkVoteFFI
  decision : Bits32      -- VoteDecision as u32
  confidence : Double    -- 0.0 to 1.0
  weight : Double        -- Vote weight (1.0 normal, 1.5 rejection)

--------------------------------------------------------------------------------
-- Summaries
--------------------------------------------------------------------------------

||| Printed summaries of the struct sizes. These actions only print text; the
||| layout statements are in Abi.Layout.
namespace Verify

  ||| Print the DYADT struct sizes
  export
  verifySizes : IO ()
  verifySizes = do
    putStrLn "LayerResultFFI: 16 bytes, 8-byte aligned"
    putStrLn "EnsembleResultFFI: 32 bytes, 8-byte aligned"
    putStrLn "VoteFFI: 24 bytes, 8-byte aligned"

  ||| Print the DYADT struct alignment
  export
  verifyAlignments : IO ()
  verifyAlignments = do
    putStrLn "All structs use 8-byte alignment (Double fields)"
