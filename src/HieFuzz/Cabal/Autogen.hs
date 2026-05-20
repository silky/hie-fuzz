-- | Locate Cabal autogen directories under a project's `dist-newstyle/`.
--
-- Cabal writes generated modules like `Paths_<pkg>.hs`,
-- `PackageInfo_<pkg>.hs`, and CPP headers like `cabal_macros.h` into
-- per-component `autogen/` directories. Without these on GHC's import
-- path, files that `import Paths_<pkg>` fail with a "hidden module"
-- error.
--
-- The directory layout under
-- `<root>/dist-newstyle/build/<arch>/<ghc>/<pkg>-<ver>/`
-- is:
--
--   * `build/autogen/`              — main library
--   * `build/global-autogen/`       — cross-component shared
--   * `l/<name>/build/<name>/autogen/`  — sub-libraries
--   * `t/<name>/build/<name>/autogen/`  — test suites
--   * `x/<name>/build/<name>/autogen/`  — executables
--   * `b/<name>/build/<name>/autogen/`  — benchmarks
--
-- `discoverAutogenDirs` returns every existing such directory for a
-- given package name. Callers add them to GHC's `-i` search path.
module HieFuzz.Cabal.Autogen
  ( discoverAutogenDirs
  ) where

import Control.Monad (forM)
import Data.Char (isDigit)
import Data.List (isPrefixOf)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))

-- | Find all autogen dirs under `<root>/dist-newstyle/` for the package
-- named `pkgName`. Returns an empty list if `dist-newstyle/` doesn't
-- exist yet (e.g. `cabal build` hasn't run). The result may include
-- multiple GHC-version slices if the project has been built with more
-- than one compiler -- we don't try to pick a "current" one.
discoverAutogenDirs :: FilePath -> String -> IO [FilePath]
discoverAutogenDirs projRoot pkgName = do
  let distBuild = projRoot </> "dist-newstyle" </> "build"
  archs <- listDirIfExists distBuild
  fmap concat . forM archs $ \arch -> do
    ghcs <- listDirIfExists (distBuild </> arch)
    fmap concat . forM ghcs $ \ghc -> do
      let base = distBuild </> arch </> ghc
      pkgDirs <- listDirIfExists base
      let matches = [ base </> p | p <- pkgDirs, matchesPkg pkgName p ]
      fmap concat (forM matches scanPackageDir)

-- | Given a `<pkg>-<ver>/` directory, return every autogen dir that
-- exists underneath. Looks for the main library (`build/autogen`), the
-- global cross-component dir (`build/global-autogen`), and the
-- per-component dirs under `l/`, `t/`, `x/`, `b/`.
scanPackageDir :: FilePath -> IO [FilePath]
scanPackageDir pkgDir = do
  topLevel <- existingDirs
    [ pkgDir </> "build" </> "autogen"
    , pkgDir </> "build" </> "global-autogen"
    ]
  -- Components live one level under `l/`, `t/`, `x/`, `b/`. Each
  -- component has its own `build/<name>/autogen` (note the name
  -- repeats: `t/tests/build/tests/autogen`). We discover component
  -- names by listing the bucket dir rather than assuming a fixed set.
  components <- fmap concat . forM ["l", "t", "x", "b"] $ \bucket -> do
    let bucketDir = pkgDir </> bucket
    names <- listDirIfExists bucketDir
    pure [ bucketDir </> n </> "build" </> n </> "autogen" | n <- names ]
  componentExisting <- existingDirs components
  pure (topLevel ++ componentExisting)

existingDirs :: [FilePath] -> IO [FilePath]
existingDirs ps = do
  flags <- mapM doesDirectoryExist ps
  pure [ p | (p, True) <- zip ps flags ]

-- | A cabal `dist-newstyle/build/.../<dir>/` entry belongs to package
-- `pkg` iff the dir starts with `pkg-<digit>`. The trailing-digit check
-- rules out neighbours like `foo-bar-1.0` when asked for `foo` (where
-- `foo` is a prefix and `-bar...` looks like a version separator but
-- isn't).
matchesPkg :: String -> FilePath -> Bool
matchesPkg pkg dir =
  pkg `isPrefixOf` dir
    && case drop (length pkg) dir of
         '-':c:_ -> isDigit c
         _       -> False

listDirIfExists :: FilePath -> IO [FilePath]
listDirIfExists d = do
  ok <- doesDirectoryExist d
  if ok then listDirectory d else pure []
