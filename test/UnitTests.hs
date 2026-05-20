{-# LANGUAGE OverloadedStrings #-}
module UnitTests (unitTests) where

import Data.List (sort)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeDirectory)
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import qualified System.Posix.IO.ByteString as PosixBS
import qualified Data.ByteString.Char8 as BC
import System.Posix.Types (Fd(..))
import Test.Tasty
import Test.Tasty.HUnit

import HieFuzz.Cabal.Autogen (discoverAutogenDirs)
import HieFuzz.StderrCapture (withCapturedStderr)

unitTests :: TestTree
unitTests = testGroup "unit"
  [ testGroup "HieFuzz.Cabal.Autogen"
      [ test_mainLibraryOnly
      , test_subLibrary
      , test_testSuite
      , test_executableAndBenchmark
      , test_globalAutogen
      , test_distNewstyleMissing
      , test_multipleGhcVersions
      , test_wrongPackageName
      ]
  , testGroup "HieFuzz.StderrCapture"
      [ test_capturesHaskellHandle
      , test_capturesFdLevelWrite
      , test_restoresStderrAfter
      , test_passesThroughResult
      ]
  ]

-- ---------------------------------------------------------------------------
-- Fixture helpers

-- | Cabal-style project root path inside `tmp`. All fixtures use the
-- same layout: `<tmp>/proj/...`.
projRoot :: FilePath -> FilePath
projRoot tmp = tmp </> "proj"

-- | Stamp out a fake `Paths_<pkg>.hs` (or any) file at PATH relative to
-- the project root. Creates parent directories as needed.
stampFile :: FilePath -> FilePath -> IO ()
stampFile root rel = do
  let p = root </> rel
  createDirectoryIfMissing True (takeDirectory p)
  writeFile p "-- placeholder\n"

-- | Convenience: stamp many files at once.
stampFiles :: FilePath -> [FilePath] -> IO ()
stampFiles root = mapM_ (stampFile root)

-- | Standard arch/ghc-version segments used by every test below.
archDir, ghcDir :: FilePath
archDir = "x86_64-linux"
ghcDir  = "ghc-9.6.7"

-- | Compose `dist-newstyle/build/<arch>/<ghc>/<pkg>-<ver>` for a given
-- package label (e.g. "foo-1.0"). Relative to the project root.
pkgBuildDir :: String -> FilePath
pkgBuildDir pkgLabel =
  "dist-newstyle" </> "build" </> archDir </> ghcDir </> pkgLabel

-- | Run a test with a populated dist-newstyle layout under
-- `<tmp>/proj/`, then call `discoverAutogenDirs` and compare the sorted
-- result against EXPECTED (also relative to the project root).
runAutogenCase
  :: TestName
  -> String          -- ^ package name passed to discoverAutogenDirs
  -> [FilePath]      -- ^ files to stamp out (relative to project root)
  -> [FilePath]      -- ^ expected returned dirs (relative to project root)
  -> TestTree
runAutogenCase name pkgName toStamp expected =
  testCase name $ withSystemTempDirectory "hie-fuzz-autogen-" $ \tmp -> do
    let root = projRoot tmp
    stampFiles root toStamp
    got <- discoverAutogenDirs root pkgName
    let want = sort (map (root </>) expected)
    sort got @?= want

-- ---------------------------------------------------------------------------
-- The tests

-- (1) Only the main library autogen present -- the simplest case, and the
-- one the current implementation already handles. Establishes the baseline.
test_mainLibraryOnly :: TestTree
test_mainLibraryOnly = runAutogenCase
  "main library autogen"
  "foo"
  [ pkgBuildDir "foo-1.0" </> "build" </> "autogen" </> "Paths_foo.hs" ]
  [ pkgBuildDir "foo-1.0" </> "build" </> "autogen" ]

-- (2) Sub-library: `l/<name>/build/<name>/autogen/`. Hydra's `testlib`
-- (a public sub-library of hydra-node) lives at this shape.
test_subLibrary :: TestTree
test_subLibrary = runAutogenCase
  "sub-library autogen"
  "foo"
  [ pkgBuildDir "foo-1.0" </> "build" </> "autogen" </> "Paths_foo.hs"
  , pkgBuildDir "foo-1.0" </> "l" </> "testlib" </> "build" </> "testlib"
      </> "autogen" </> "Paths_foo.hs"
  ]
  [ pkgBuildDir "foo-1.0" </> "build" </> "autogen"
  , pkgBuildDir "foo-1.0" </> "l" </> "testlib" </> "build" </> "testlib"
      </> "autogen"
  ]

-- (3) Test suite: `t/<name>/build/<name>/autogen/`. The test suite has
-- its own autogen because its build environment differs from the
-- library's (extra build-depends, extra extensions, etc.).
test_testSuite :: TestTree
test_testSuite = runAutogenCase
  "test-suite autogen"
  "foo"
  [ pkgBuildDir "foo-1.0" </> "build" </> "autogen" </> "Paths_foo.hs"
  , pkgBuildDir "foo-1.0" </> "t" </> "tests" </> "build" </> "tests"
      </> "autogen" </> "Paths_foo.hs"
  ]
  [ pkgBuildDir "foo-1.0" </> "build" </> "autogen"
  , pkgBuildDir "foo-1.0" </> "t" </> "tests" </> "build" </> "tests"
      </> "autogen"
  ]

-- (4) Executables and benchmarks share the same shape as test suites
-- (`x/<name>/build/<name>/autogen/`, `b/<name>/build/<name>/autogen/`).
-- Combine in one test so a regression in the component dispatch is
-- caught in one place.
test_executableAndBenchmark :: TestTree
test_executableAndBenchmark = runAutogenCase
  "executable and benchmark autogen"
  "foo"
  [ pkgBuildDir "foo-1.0" </> "x" </> "exe1" </> "build" </> "exe1"
      </> "autogen" </> "Paths_foo.hs"
  , pkgBuildDir "foo-1.0" </> "b" </> "bench1" </> "build" </> "bench1"
      </> "autogen" </> "Paths_foo.hs"
  ]
  [ pkgBuildDir "foo-1.0" </> "x" </> "exe1" </> "build" </> "exe1"
      </> "autogen"
  , pkgBuildDir "foo-1.0" </> "b" </> "bench1" </> "build" </> "bench1"
      </> "autogen"
  ]

-- (5) `build/global-autogen/` sits alongside `build/autogen/`. Cabal
-- puts cross-component shared headers and the package-id file here.
test_globalAutogen :: TestTree
test_globalAutogen = runAutogenCase
  "build/global-autogen included"
  "foo"
  [ pkgBuildDir "foo-1.0" </> "build" </> "autogen" </> "Paths_foo.hs"
  , pkgBuildDir "foo-1.0" </> "build" </> "global-autogen" </> "cabal_macros.h"
  ]
  [ pkgBuildDir "foo-1.0" </> "build" </> "autogen"
  , pkgBuildDir "foo-1.0" </> "build" </> "global-autogen"
  ]

-- (6) No `dist-newstyle/` at all -- `cabal build` hasn't run yet (or the
-- user cleaned). Must return an empty list, not raise.
test_distNewstyleMissing :: TestTree
test_distNewstyleMissing =
  testCase "no dist-newstyle returns []" $
    withSystemTempDirectory "hie-fuzz-autogen-" $ \tmp -> do
      let root = projRoot tmp
      createDirectoryIfMissing True root
      got <- discoverAutogenDirs root "foo"
      got @?= []

-- (7) Two GHC versions have built the same package -- pick up both.
-- (We don't try to be clever about which is "current"; GHC's `-i`
-- search is order-independent for our purposes.)
test_multipleGhcVersions :: TestTree
test_multipleGhcVersions =
  testCase "multiple GHC versions both included" $
    withSystemTempDirectory "hie-fuzz-autogen-" $ \tmp -> do
      let root = projRoot tmp
          mk ghc =
            "dist-newstyle" </> "build" </> archDir </> ghc
              </> "foo-1.0" </> "build" </> "autogen"
      stampFiles root
        [ mk "ghc-9.6.7"  </> "Paths_foo.hs"
        , mk "ghc-9.10.3" </> "Paths_foo.hs"
        ]
      got <- discoverAutogenDirs root "foo"
      sort got @?= sort
        [ root </> mk "ghc-9.6.7"
        , root </> mk "ghc-9.10.3"
        ]

-- (8) A neighbouring package whose name starts with the same prefix
-- ("foo-bar-1.0" alongside "foo-1.0") must NOT be matched when we ask
-- for "foo". This guards the `<pkg>-<version>` boundary check.
test_wrongPackageName :: TestTree
test_wrongPackageName = runAutogenCase
  "prefix-overlap package not matched"
  "foo"
  [ pkgBuildDir "foo-1.0"     </> "build" </> "autogen" </> "Paths_foo.hs"
  , pkgBuildDir "foo-bar-1.0" </> "build" </> "autogen" </> "Paths_foo_bar.hs"
  ]
  [ pkgBuildDir "foo-1.0" </> "build" </> "autogen" ]

-- ---------------------------------------------------------------------------
-- HieFuzz.StderrCapture
--
-- The motivation is the GHC-API path inside `compileToHieRich`: when GHC
-- dlopens a `.so` whose dyn-linker symbol lookup fails, the OS dynamic
-- linker writes the error directly to fd 2, bypassing every Haskell
-- handle abstraction (`hSilence`, etc. only redirect at the `Handle`
-- level, not at the OS fd). Our wrapper must capture *both* kinds of
-- writes to fd 2.

-- (a) Haskell-level writes through System.IO.stderr -- the easy case,
-- covered by any handle-level redirect.
test_capturesHaskellHandle :: TestTree
test_capturesHaskellHandle =
  testCase "captures Haskell stderr writes" $ do
    ((), captured) <- withCapturedStderr $
      hPutStrLn stderr "hello-from-handle"
    assertBool ("expected 'hello-from-handle' in captured, got: "
                 ++ show captured)
               ("hello-from-handle" `isInfixOf'` captured)

-- (b) Direct fd-2 writes via the POSIX `write` syscall. This is what
-- the dynamic linker does. Handle-level redirects miss this entirely.
test_capturesFdLevelWrite :: TestTree
test_capturesFdLevelWrite =
  testCase "captures direct fd-2 writes" $ do
    ((), captured) <- withCapturedStderr $ do
      _ <- PosixBS.fdWrite (Fd 2) (BC.pack "hello-from-fd2\n")
      pure ()
    assertBool ("expected 'hello-from-fd2' in captured, got: "
                 ++ show captured)
               ("hello-from-fd2" `isInfixOf'` captured)

-- (c) After the wrapper returns, the next `hPutStrLn stderr` must go
-- to the real stderr, not be silently lost or kept in the capture
-- handle. Otherwise hie-fuzz's normal status output disappears.
test_restoresStderrAfter :: TestTree
test_restoresStderrAfter =
  testCase "restores stderr after capture" $ do
    _ <- withCapturedStderr (pure ())
    -- After restore: stderr should be open and writable. If the
    -- restore broke things, writing throws or no-ops; here we just
    -- assert no exception is raised when probing it.
    hPutStrLn stderr "(test_restoresStderrAfter: this line is expected on stderr)"
    pure ()

-- (d) The wrapper must thread the action's value through unchanged.
-- (Sanity check: catching the value, not just side-effects.)
test_passesThroughResult :: TestTree
test_passesThroughResult =
  testCase "passes through the action's result" $ do
    (n, _) <- withCapturedStderr (pure (42 :: Int))
    n @?= 42

-- Tiny isInfixOf for String to avoid pulling Data.List.isInfixOf into
-- the qualified-import section above.
isInfixOf' :: String -> String -> Bool
isInfixOf' needle = any (needle `startsWith`) . tails
  where
    startsWith p s = take (length p) s == p
    tails xs = xs : case xs of { [] -> []; _:rest -> tails rest }

