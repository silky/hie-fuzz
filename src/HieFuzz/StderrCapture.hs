-- | Run an `IO` action with the process's stderr redirected to a
-- temporary file, then return the captured stderr alongside the
-- action's result.
--
-- The point is to catch writes that happen BELOW the Haskell handle
-- abstraction -- e.g., the OS dynamic linker's error messages when a
-- TH-loaded `.so` fails a symbol lookup. `hSilence`/`hCapture` from
-- the `silently` package only redirect at the `Handle` level; the
-- dyn-linker writes directly to fd 2 via the `write` syscall, so
-- handle-level redirection misses it. Here we use `hDuplicateTo`,
-- which delegates to `dup2` and so retargets fd 2 itself.
--
-- This is used by `compileToHieRich` (the GHC-API path) so that the
-- linker's bare \"<no location info>: error: ...\" messages don't
-- leak into hie-fuzz's stderr unattributed. The captured text is
-- discarded on success and folded into `GhcApiFailed` on failure.
module HieFuzz.StderrCapture
  ( withCapturedStderr
  ) where

import Control.Exception (finally)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.IO (IOMode(..), hClose, hFlush, openFile, stderr)
import System.IO.Temp (withSystemTempFile)

-- | Run ACTION with fd 2 redirected to a temp file; return the
-- action's result and whatever ended up in the temp file as a
-- `String`. Restores the original stderr (even on exception) before
-- returning.
withCapturedStderr :: IO a -> IO (a, String)
withCapturedStderr action =
  withSystemTempFile "hie-fuzz-stderr-" $ \path tmpHandle -> do
    -- `withSystemTempFile` gives us an opened handle to the temp
    -- file; we don't actually need it directly (we just need the
    -- path), so close it and re-open in write mode for the redirect.
    hClose tmpHandle
    redirectHandle <- openFile path WriteMode
    -- Save a duplicate of the current fd-2 target so we can restore
    -- it later. `hDuplicate` here uses `dup`, returning a fresh
    -- handle that refers to the same OS file as `stderr` does today.
    hFlush stderr
    origStderr <- hDuplicate stderr
    -- Point fd 2 at the temp file. After this, every `write(2, ...)`
    -- system call lands in `path` -- including the dyn linker's
    -- error messages and `hPutStrLn stderr ...` alike.
    hDuplicateTo redirectHandle stderr
    result <- action `finally` do
      hFlush stderr
      -- Restore fd 2 to whatever it pointed to before. Order: flush
      -- *before* swapping so any buffered writes still go to the
      -- temp file.
      hDuplicateTo origStderr stderr
      hClose origStderr
      hClose redirectHandle
    captured <- readFile path
    pure (result, captured)
