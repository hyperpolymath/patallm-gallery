-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) Jonathan D.A. Jewell <j.d.a.jewell@open.ac.uk>
||| SPDX-License-Identifier: MPL-2.0
||| DYADT Foreign Function Interface Declarations
|||
||| Raw FFI declarations for libdyadt and their wrappers. The Zig side is
||| src/main.zig of the FFI directory; it declares an `export fn` for each
||| `dyadt_` symbol bound here. Several of its functions are placeholders that
||| check their arguments and store a fixed answer. `prim__getString` is bound
||| to the Idris2 support library, not to libdyadt. Nothing here has been
||| linked or run.

module Abi.Foreign

import Abi.Types
import Abi.Layout

%default total

--------------------------------------------------------------------------------
-- String Operations
--------------------------------------------------------------------------------

||| Convert C string to Idris String
export
%foreign "support:idris2_getString, libidris2_support"
prim__getString : Bits64 -> String

||| Free C string
export
%foreign "C:dyadt_free_string,libdyadt"
prim__freeString : Bits64 -> PrimIO ()

--------------------------------------------------------------------------------
-- Library Lifecycle
--------------------------------------------------------------------------------

||| Raw FFI call to initialise the engine (Zig: returns null on failure)
export
%foreign "C:dyadt_init,libdyadt"
prim__init : PrimIO Bits64

||| Wrapper for engine initialization
export
init : IO (Maybe Handle)
init = do
  ptr <- primIO prim__init
  pure (createHandle ptr)

||| Clean up engine resources
export
%foreign "C:dyadt_free,libdyadt"
prim__free : Bits64 -> PrimIO ()

||| Wrapper for cleanup
export
free : Handle -> IO ()
free h = primIO (prim__free h.ptr)

--------------------------------------------------------------------------------
-- Claim Verification
--------------------------------------------------------------------------------

||| Verify a single claim
||| Takes: handle, claim JSON (UTF-8 pointer), claim length
||| Returns: Result code. Retrieve result via dyadt_get_verdict / dyadt_get_report
export
%foreign "C:dyadt_verify_claim,libdyadt"
prim__verifyClaim : Bits64 -> Bits64 -> Bits32 -> PrimIO Bits32

||| Wrapper for claim verification
export
verifyClaim : Handle -> (claimPtr : Bits64) -> (claimLen : Bits32) -> IO (Either Result ())
verifyClaim h ptr len = do
  result <- primIO (prim__verifyClaim h.ptr ptr len)
  pure $ case fromCode result of
    Just Ok => Right ()
    Just err => Left err
    Nothing => Left Error

||| Get the verdict from the last verification
||| Returns: Verdict as u32 (use verdictFromInt to decode)
export
%foreign "C:dyadt_get_verdict,libdyadt"
prim__getVerdict : Bits64 -> PrimIO Bits32

||| Wrapper for verdict retrieval
export
getVerdict : Handle -> IO (Maybe Verdict)
getVerdict h = do
  v <- primIO (prim__getVerdict h.ptr)
  pure (verdictFromInt v)

||| Get the full verification report as JSON string
||| Caller must free the returned string with dyadt_free_string
export
%foreign "C:dyadt_get_report,libdyadt"
prim__getReport : Bits64 -> PrimIO Bits64

||| Wrapper for report retrieval
export
getReport : Handle -> IO (Maybe String)
getReport h = do
  ptr <- primIO (prim__getReport h.ptr)
  if ptr == 0
    then pure Nothing
    else do
      let str = prim__getString ptr
      primIO (prim__freeString ptr)
      pure (Just str)

--------------------------------------------------------------------------------
-- SLM Ensemble Evaluation
--------------------------------------------------------------------------------

||| Evaluate a claim through the SLM ensemble
||| Takes: handle, evaluation context JSON (UTF-8 pointer), context length
||| Returns: Result code. Retrieve result via dyadt_get_ensemble_result
export
%foreign "C:dyadt_evaluate_slm,libdyadt"
prim__evaluateSlm : Bits64 -> Bits64 -> Bits32 -> PrimIO Bits32

||| Wrapper for SLM evaluation
export
evaluateSlm : Handle -> (contextPtr : Bits64) -> (contextLen : Bits32) -> IO (Either Result ())
evaluateSlm h ptr len = do
  result <- primIO (prim__evaluateSlm h.ptr ptr len)
  pure $ case fromCode result of
    Just Ok => Right ()
    Just err => Left err
    Nothing => Left Error

||| Get the ensemble result as JSON string
||| Caller must free the returned string with dyadt_free_string
export
%foreign "C:dyadt_get_ensemble_result,libdyadt"
prim__getEnsembleResult : Bits64 -> PrimIO Bits64

||| Wrapper for ensemble result retrieval
export
getEnsembleResult : Handle -> IO (Maybe String)
getEnsembleResult h = do
  ptr <- primIO (prim__getEnsembleResult h.ptr)
  if ptr == 0
    then pure Nothing
    else do
      let str = prim__getString ptr
      primIO (prim__freeString ptr)
      pure (Just str)

||| Get the suggested verdict from the last SLM evaluation
export
%foreign "C:dyadt_get_suggested_verdict,libdyadt"
prim__getSuggestedVerdict : Bits64 -> PrimIO Bits32

||| Wrapper for suggested verdict
export
getSuggestedVerdict : Handle -> IO (Maybe Verdict)
getSuggestedVerdict h = do
  v <- primIO (prim__getSuggestedVerdict h.ptr)
  pure (verdictFromInt v)

--------------------------------------------------------------------------------
-- Claim Extraction
--------------------------------------------------------------------------------

||| Extract claims from text
||| Takes: handle, text pointer, text length
||| Returns: Result code. Retrieve claims via dyadt_get_claims
export
%foreign "C:dyadt_extract_claims,libdyadt"
prim__extractClaims : Bits64 -> Bits64 -> Bits32 -> PrimIO Bits32

||| Wrapper for claim extraction
export
extractClaims : Handle -> (textPtr : Bits64) -> (textLen : Bits32) -> IO (Either Result ())
extractClaims h ptr len = do
  result <- primIO (prim__extractClaims h.ptr ptr len)
  pure $ case fromCode result of
    Just Ok => Right ()
    Just err => Left err
    Nothing => Left Error

||| Get extracted claims as JSON array string
export
%foreign "C:dyadt_get_claims,libdyadt"
prim__getClaims : Bits64 -> PrimIO Bits64

||| Wrapper for claim retrieval
export
getClaims : Handle -> IO (Maybe String)
getClaims h = do
  ptr <- primIO (prim__getClaims h.ptr)
  if ptr == 0
    then pure Nothing
    else do
      let str = prim__getString ptr
      primIO (prim__freeString ptr)
      pure (Just str)

--------------------------------------------------------------------------------
-- Error Handling
--------------------------------------------------------------------------------

||| Get last error message
export
%foreign "C:dyadt_last_error,libdyadt"
prim__lastError : PrimIO Bits64

||| Retrieve last error as string
export
lastError : IO (Maybe String)
lastError = do
  ptr <- primIO prim__lastError
  if ptr == 0
    then pure Nothing
    else pure (Just (prim__getString ptr))

||| Get error description for result code
export
errorDescription : Result -> String
errorDescription Ok = "Success"
errorDescription Error = "Generic error"
errorDescription InvalidParam = "Invalid parameter"
errorDescription OutOfMemory = "Out of memory"
errorDescription NullPointer = "Null pointer"
errorDescription VerificationFailed = "Verification failed"
errorDescription EnsembleTimeout = "Ensemble evaluation timeout"

--------------------------------------------------------------------------------
-- Version Information
--------------------------------------------------------------------------------

||| Get library version
export
%foreign "C:dyadt_version,libdyadt"
prim__version : PrimIO Bits64

||| Get version as string
export
version : IO String
version = do
  ptr <- primIO prim__version
  pure (prim__getString ptr)

||| Get library build info
export
%foreign "C:dyadt_build_info,libdyadt"
prim__buildInfo : PrimIO Bits64

||| Get build information
export
buildInfo : IO String
buildInfo = do
  ptr <- primIO prim__buildInfo
  pure (prim__getString ptr)

--------------------------------------------------------------------------------
-- Utility Functions
--------------------------------------------------------------------------------

||| Check if engine is initialized
export
%foreign "C:dyadt_is_initialized,libdyadt"
prim__isInitialized : Bits64 -> PrimIO Bits32

||| Check initialization status
export
isInitialized : Handle -> IO Bool
isInitialized h = do
  result <- primIO (prim__isInitialized h.ptr)
  pure (result /= 0)

||| Get the number of SLM backends registered
export
%foreign "C:dyadt_backend_count,libdyadt"
prim__backendCount : Bits64 -> PrimIO Bits32

||| Get backend count
export
backendCount : Handle -> IO Bits32
backendCount h = primIO (prim__backendCount h.ptr)

||| Get the number of verification layers active
export
%foreign "C:dyadt_layer_count,libdyadt"
prim__layerCount : Bits64 -> PrimIO Bits32

||| Get layer count
export
layerCount : Handle -> IO Bits32
layerCount h = primIO (prim__layerCount h.ptr)
