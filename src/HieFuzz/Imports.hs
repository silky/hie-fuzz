{-# LANGUAGE OverloadedStrings #-}
module HieFuzz.Imports
  ( unqualifiedImports
  , explicitImportMap
  , explicitImportMapIO
  , qualifiedImportAliases
  , ImportSpec(..)
  , nameVisible
  ) where

import qualified Data.ByteString.Char8 as BSC
import Data.ByteString (ByteString)
import Data.Char (isSpace, isAlphaNum)
import Data.Maybe (mapMaybe)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Set (Set)
import Data.List (isPrefixOf)

import GHC.Driver.Env (HscEnv)

import HieFuzz.Iface (lookupConstructorsHybrid)

-- | Per-module visibility descriptor for the *Hoogle filter*.
data ImportSpec
  = ImportAll                  -- ^ `import X`            (whole module)
  | ImportOnly !(Set String)   -- ^ `import X (a, b)`     (only the listed names)
  | ImportHiding !(Set String) -- ^ `import X hiding (…)` (everything except those)
  deriving (Show, Eq)

-- | Decide whether a candidate name from a given module is admissible
-- under the user's imports. Used by the Hoogle filter.
nameVisible :: Map String ImportSpec -> String -> String -> Bool
nameVisible importMap modName nameStr =
  case Map.lookup modName importMap of
    Nothing                  -> False
    Just ImportAll           -> True
    Just (ImportOnly nms)    -> nameStr `Set.member` nms
    Just (ImportHiding nms)  -> not (nameStr `Set.member` nms)

-- | Per-source-file map from home-module name to the alias the user
-- imported it as.
--
-- For `import qualified Data.List as L`, the entry is
-- `"Data.List" -> "L"`. For `import qualified Data.Map.Strict`, the
-- entry is `"Data.Map.Strict" -> "Data.Map.Strict"` (no `as`, so the
-- alias is the full module name).
--
-- Unqualified imports are NOT in this map; they live in
-- `explicitImportMap` instead.
qualifiedImportAliases :: ByteString -> Map String String
qualifiedImportAliases src =
  let ls       = map BSC.unpack (BSC.lines src)
      stripped = stripCommentsForImports ls
      joined   = joinImports stripped
      parsedRaw = mapMaybe parseImport joined
  in Map.fromList [ (m, a) | (m, _, Just a) <- parsedRaw ]

-- | Permissive scope used by the *walker*. Includes the user's explicit
-- unqualified imports plus every qualified-imported module plus the
-- implicit Prelude plus the transitive re-export tree
-- (GHC.Internal.*, GHC.Types, etc.) so that HIE-attributed names like
-- `GHC.Internal.Data.OldList.sort` get classified as in-scope. The
-- walker doesn't need to distinguish qualified from unqualified at
-- this layer; the splicer is the place that re-qualifies the output.
--
-- When the source uses `NoImplicitPrelude` together with an alt-Prelude
-- (Protolude/Relude/etc.), the alt-Prelude is treated as a Prelude-equivalent:
-- its declared re-exports (`altPreludeReexports`) are accepted just as the
-- vanilla Prelude's are. Without that, the walker would reject every
-- HIE-attributed name from `GHC.Internal.*` whenever the source opted out
-- of the real Prelude.
unqualifiedImports :: ByteString -> Set String
unqualifiedImports src =
  let unqual = Map.keysSet (explicitImportMap src)
      quals  = Map.keysSet (qualifiedImportAliases src)
      imports = unqual `Set.union` quals
      alts    = case findAltPrelude imports of
                  Nothing  -> Set.empty
                  Just alt -> Set.fromList (altPreludeReexports alt)
  in expandPreludeReexports imports `Set.union` alts

-- | Strict per-module import descriptor used by the *Hoogle filter*.
--
-- Handles:
--   * `import X`                       -> ImportAll
--   * `import X (a, b, …)`             -> ImportOnly
--   * `import X hiding (a, b, …)`      -> ImportHiding
--   * `Foo(..)` inside an explicit list expands to Foo + its constructors
--     (for the small set of Prelude types we recognise).
--   * Multi-line import lists where `(`, `,`, `)` span several source lines.
--   * `--` line comments and `{- ... -}` block comments anywhere in the
--     import block. They're stripped before parens are balanced; nested
--     block comments and comments spanning lines are handled.
--
-- Limitations:
--   * `(..)` for types not in `knownConstructors` keeps only the type name.
explicitImportMap :: ByteString -> Map String ImportSpec
explicitImportMap = fst . explicitImportMapWithPending

-- | The IO-augmented version. For every `Mod (Foo(..), ...)` whose `Foo`
-- isn't in `knownConstructors`, look up the constructors — first via the
-- live `HscEnv`'s External Package State (when the rich GHC-library
-- compile succeeded), then by shelling out to `ghc -e ":info Mod.Foo"`.
-- `extraGhcArgs` carries `-package-env` and any `--ghc-arg` so the
-- shell-out path queries the same package db that the compile step used.
--
-- On any iface lookup failure we leave the map as the pure version had
-- it. A debug warning is emitted on residual failure when
-- `HIE_FUZZ_DEBUG=1` is set (handled inside `lookupConstructorsHybrid`).
explicitImportMapIO
  :: Maybe HscEnv -> [String] -> ByteString -> IO (Map String ImportSpec)
explicitImportMapIO mHsc extraGhcArgs src = do
  let (m, pending) = explicitImportMapWithPending src
  if null pending
    then pure m
    else do
      extras <- mapM (resolveOne extraGhcArgs) pending
      pure (foldr mergeInto m extras)
  where
    resolveOne args (modName, typeName) = do
      cs <- lookupConstructorsHybrid mHsc args modName typeName
      pure (modName, cs)

    mergeInto (modName, cs) m
      | null cs   = m
      | otherwise = Map.adjust (extendSpec cs) modName m

    extendSpec cs (ImportOnly names) = ImportOnly (names `Set.union` Set.fromList cs)
    extendSpec _  other              = other

-- | The shared parse used by both the pure and the IO entry points. The
-- second element of the result is the list of `(Mod, Foo)` pairs whose
-- `(..)` we couldn't expand from `knownConstructors`.
--
-- We only put *unqualified* imports into the explicit-import map. Qualified
-- imports contribute to a separate alias map exposed via
-- `qualifiedImportAliases` — they don't participate in the
-- name-visibility filter (since the user must write `L.x` to reach them).
explicitImportMapWithPending :: ByteString -> (Map String ImportSpec, [(String, String)])
explicitImportMapWithPending src =
  let ls       = map BSC.unpack (BSC.lines src)
      stripped = stripCommentsForImports ls
      joined   = joinImports stripped
      parsedRaw = mapMaybe parseImport joined
      unqual    = [ (m, sp) | (m, sp, Nothing) <- parsedRaw ]
      parsed    = Map.fromList unqual
      pending   = [ (modName, ty)
                  | (modName, _) <- unqual
                  , ty           <- collectUnknownDotDot joined modName
                  ]
      noImplicitPrelude = hasNoImplicitPrelude src
  -- Prelude handling depends on `NoImplicitPrelude`:
  --
  --   * absent  -> a synthetic `Prelude -> ImportAll` is inserted (unless
  --     the user wrote their own explicit Prelude import, which we keep).
  --   * present + an alt-Prelude (Protolude/Relude/Prelude.Compat/…) is
  --     imported open -> we leave `parsed` alone. The walker side
  --     (unqualifiedImports) is the one that needs to expand the alt-
  --     Prelude's re-exports.
  --   * present + no alt-Prelude -> nothing is inserted. Hoogle candidates
  --     from Prelude/GHC.Base etc. won't pass the `nameVisible` filter,
  --     which is the correct behavior.
      finalMap =
        if noImplicitPrelude
          then parsed
          else Map.insertWith (\_new old -> old) "Prelude" ImportAll parsed
  in (finalMap, pending)

-- If Prelude is in scope, also accept identifiers whose home module is one
-- of Prelude's transitive re-exports — both the user-visible names (Data.List,
-- GHC.List, …) for filtering Hoogle results, and the GHC.Internal.* names
-- that show up in HIE files.
expandPreludeReexports :: Set String -> Set String
expandPreludeReexports s
  | Set.notMember "Prelude" s = s
  | otherwise = s `Set.union` Set.fromList preludeReexportModules

preludeReexportModules :: [String]
preludeReexportModules =
  [ "Data.List", "Data.Maybe", "Data.Either", "Data.Tuple"
  , "Data.Bool", "Data.Char", "Data.Eq", "Data.Ord"
  , "Data.Function", "Data.Functor", "Data.Foldable", "Data.Traversable"
  , "Control.Monad", "Control.Applicative"
  , "GHC.List", "GHC.Num", "GHC.Real", "GHC.Show", "GHC.Read"
  , "GHC.Enum", "GHC.Base", "GHC.Classes"
  , "GHC.Types", "GHC.Tuple"
  , "GHC.Internal.List", "GHC.Internal.Num", "GHC.Internal.Real"
  , "GHC.Internal.Show", "GHC.Internal.Read", "GHC.Internal.Enum"
  , "GHC.Internal.Base", "GHC.Internal.Classes"
  , "GHC.Internal.Maybe"
  , "GHC.Internal.Data.Bool", "GHC.Internal.Data.Eq", "GHC.Internal.Data.Ord"
  , "GHC.Internal.Data.Either", "GHC.Internal.Data.Maybe"
  ]

-- ----------------------------------------------------------------------------
-- NoImplicitPrelude / alt-Prelude detection

-- | True iff the source carries a `{-# LANGUAGE NoImplicitPrelude #-}` pragma.
-- Recognises multi-pragma `{-# LANGUAGE A, B, NoImplicitPrelude #-}` and the
-- whitespace variants. Case-sensitive on the extension name.
hasNoImplicitPrelude :: ByteString -> Bool
hasNoImplicitPrelude src =
  any pragmaHasIt (collectLanguagePragmas (BSC.unpack src))
  where
    pragmaHasIt body = "NoImplicitPrelude" `elem` splitOnCommaWs body

-- Find every `{-# LANGUAGE ... #-}` body in the source.
collectLanguagePragmas :: String -> [String]
collectLanguagePragmas = go
  where
    go [] = []
    go s
      | "{-# LANGUAGE" `isPrefixOf` s =
          let body                  = drop (length ("{-# LANGUAGE" :: String)) s
              (bodyText, leftover)  = breakOnPragmaEnd body
          in bodyText : go leftover
    go (_:rest) = go rest

    breakOnPragmaEnd s = case break (== '#') s of
      (before, '#':'-':'}':after) -> (before, after)
      (_, [])                     -> ("", [])
      (_, _:after)                -> ("", after)

splitOnCommaWs :: String -> [String]
splitOnCommaWs = words . map (\c -> if c == ',' then ' ' else c)

-- | Recognised alt-Prelude module names. If one of these is imported open,
-- we treat it as a Prelude-equivalent for visibility purposes.
altPreludeNames :: [String]
altPreludeNames =
  [ "Protolude"
  , "Prelude.Compat"
  , "Relude"
  , "ClassyPrelude"
  , "Universum"
  , "RIO"
  ]

-- | If any of the alt-Prelude modules is in the import set, return the first
-- match. Otherwise Nothing.
findAltPrelude :: Set String -> Maybe String
findAltPrelude imports =
  case filter (`Set.member` imports) altPreludeNames of
    (name:_) -> Just name
    []       -> Nothing

-- | The module re-export footprint we treat as visible when a given
-- alt-Prelude is imported. The lists are approximations -- they cover the
-- modules whose names actually appear in HIE files when the alt-Prelude is
-- in scope. We conservatively mirror `preludeReexportModules` plus the
-- alt-Prelude itself.
altPreludeReexports :: String -> [String]
altPreludeReexports name = name : preludeReexportModules

-- ----------------------------------------------------------------------------
-- Comment stripping
--
-- We strip Haskell comments BEFORE joining and parsing imports because:
--   * `import X ( foo  -- a, b\n      , bar )` would otherwise cause the
--     joiner to see an unbalanced `(` (the `--` truncates nothing) and merge
--     subsequent lines incorrectly.
--   * `{- ... -}` block comments can carry parens that throw off the depth
--     count: `import X ( {- (NOTE) -} foo, bar )` has an opening paren in
--     the comment that doesn't really open a list.
--
-- Stripping is conservative: we walk each line as a small state machine,
-- track block-comment depth across line boundaries, and respect string
-- literals (`"..."`) so `import X ("--" ?)` doesn't mistreat the dashes.
-- Pragmas (`{-# ... #-}`) are NOT stripped -- they're already handled by
-- `dropPragmaWords` after the join.

-- | Pre-pass over the source lines. Removes `--` line comments and
-- `{- ... -}` block comments (possibly nested, possibly multi-line),
-- preserving string-literal content.
stripCommentsForImports :: [String] -> [String]
stripCommentsForImports = go 0
  where
    go _ []     = []
    go d (l:ls) = let (l', d') = scanLine d l in l' : go d' ls

-- | Scan one line with a starting block-comment depth. Returns the line
-- with comments blanked out (replaced by spaces, so column positions are
-- preserved) and the new depth at end-of-line.
scanLine :: Int -> String -> (String, Int)
scanLine d0 s0
  | d0 > 0    = goInside d0 s0
  | otherwise = goOutside s0
  where
    -- Inside a block comment: look for nested "{-" / closer "-}".
    goInside d [] = ([], d)
    goInside d s  = case s of
      '-':'}':rest ->
        let (out, d') = (if d <= 1 then goOutside else goInside (d - 1)) rest
        in ("  " ++ out, d')
      '{':'-':rest -> let (out, d') = goInside (d + 1) rest in ("  " ++ out, d')
      _:rest       -> let (out, d') = goInside d rest in (' ' : out, d')

    -- Outside comments: watch for line comment, block comment, string lit.
    goOutside [] = ([], 0)
    goOutside s  = case s of
      -- Pragma `{-# ... #-}` is preserved verbatim. We pass the bytes
      -- through and resume scanning after `#-}`. If the pragma is
      -- unterminated on this line we leave the rest alone (rare).
      '{':'-':'#':rest ->
        let (pragma, after) = takePragma rest
            (out, d')       = goOutside after
        in ("{-#" ++ pragma ++ out, d')
      '{':'-':rest -> let (out, d') = goInside 1 rest in ("  " ++ out, d')
      '-':'-':rest
        | isLineCommentStart rest ->
            -- Everything after `--` is a comment, but block-comment depth
            -- doesn't change inside a line comment.
            (replicate (2 + length rest) ' ', 0)
      '"':rest ->
        let (str, after) = takeStringLit rest
            (out, d')    = goOutside after
        in ('"' : str ++ out, d')
      c:rest -> let (out, d') = goOutside rest in (c : out, d')

-- After `{-#` we look for the matching `#-}`. Return the pragma body
-- (including the closer if found) and what's left after it.
takePragma :: String -> (String, String)
takePragma = goP []
  where
    goP acc []                = (reverse acc, [])
    goP acc ('#':'-':'}':rs)  = (reverse ('}':'-':'#':acc), rs)
    goP acc (c:rs)            = goP (c:acc) rs

-- After an opening `"`, consume until the closing one. Recognise the
-- standard `\"` and `\\` escapes; anything else is taken literally so we
-- don't have to model every Haskell escape (we only care about boundaries).
takeStringLit :: String -> (String, String)
takeStringLit = goS []
  where
    goS acc []           = (reverse acc, [])           -- unterminated; bail
    goS acc ('"':rs)     = (reverse ('"':acc), rs)
    goS acc ('\\':c:rs)  = goS (c:'\\':acc) rs
    goS acc (c:rs)       = goS (c:acc) rs

-- A `--` introduces a line comment unless followed by another operator
-- character (which would make it part of a symbolic identifier like `-->`).
isLineCommentStart :: String -> Bool
isLineCommentStart []    = True
isLineCommentStart (c:_) = not (isOpChar c)

isOpChar :: Char -> Bool
isOpChar c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)

-- ----------------------------------------------------------------------------
-- Multi-line joining

-- | Coalesce import statements that span multiple lines. A line beginning
-- with `import ` opens an accumulator; subsequent lines are appended while
-- the running parenthesis depth is positive. Non-import lines outside any
-- import are skipped.
joinImports :: [String] -> [String]
joinImports = go
  where
    go [] = []
    go (l:rest)
      | "import " `isPrefixOf` dropWhile (== ' ') l =
          let depth = parenDelta l
          in if depth <= 0
               then l : go rest
               else let (joined, after) = consume depth [l] rest
                    in joined : go after
      | otherwise = go rest

    consume 0 accum rest = (unwords (reverse accum), rest)
    consume _ accum []   = (unwords (reverse accum), [])
    consume d accum (l:rest) =
      let d' = d + parenDelta l
      in consume d' (l : accum) rest

    parenDelta s = countChar '(' s - countChar ')' s
    countChar c = length . filter (== c)

-- ----------------------------------------------------------------------------
-- Per-import parsing

-- An import line may look like:
--   import Data.List
--   import Data.List (foo, bar)
--   import Data.List hiding (foo)
--   import Data.List as L           -- counts as unqualified-with-alias
--   import safe Data.List
--   import {-# SOURCE #-} Data.List
--   import Data.Maybe (Maybe(..), fromMaybe)
-- We strip leading {-# SOURCE #-} / safe markers, take the module name, and
-- if a `(` or `hiding` follows, parse it as the explicit import list.
-- | Parse one import line.
--
-- Returns `(moduleName, spec, mAlias)`:
--   * `mAlias = Nothing`  -- import is unqualified
--   * `mAlias = Just "L"` -- import is `qualified … as L` (or
--                            `qualified Data.List` -> alias = "Data.List")
parseImport :: String -> Maybe (String, ImportSpec, Maybe String)
parseImport line0 =
  let line = dropWhile (== ' ') line0
  in case stripPrefix' "import " line of
       Nothing -> Nothing
       Just rest ->
         let rest1                    = dropWhile (== ' ') rest
             (isQual, afterQualKw)    =
               if "qualified " `isPrefixOf` rest1
                 then (True, dropWhile (== ' ') (drop (length ("qualified " :: String)) rest1))
                 else (False, rest1)
             stripped                 = dropPragmaWords afterQualKw
             (modName, t)             = span isModuleChar stripped
             (spec, mExplicitAlias)   = parseSpecAndAlias (dropWhile isSpace t)
             mAlias
               | isQual    = Just (case mExplicitAlias of
                                     Just a  -> a
                                     Nothing -> modName)
               | otherwise = Nothing
         in if null modName then Nothing else Just (modName, spec, mAlias)
  where
    isModuleChar c = c /= ' ' && c /= '(' && c /= '\t'

-- | After the module name, parse the rest. Recognises `hiding (...)`,
-- `(...)`, or nothing (whole module). Returns the alias (if `as X`) too.
parseSpecAndAlias :: String -> (ImportSpec, Maybe String)
parseSpecAndAlias s0 =
  let (s, mAlias) = extractAlias (dropWhile isSpace s0)
      spec = case s of
        _ | "hiding" `isPrefixOf` s
          , let after = dropWhile isSpace (drop (length ("hiding" :: String)) s)
          , '(':_ <- after
          -> ImportHiding (parseNameList after)
        '(':_ -> ImportOnly (parseNameList s)
        _     -> ImportAll
  in (spec, mAlias)
  where
    -- Pull out `as Foo` if present, returning the remainder and the alias.
    extractAlias t = case stripPrefix' "as " (dropWhile isSpace t) of
      Just rest ->
        let (alias, rest') = span (\c -> isAlphaNum c || c == '.' || c == '_')
                                  (dropWhile isSpace rest)
        in if null alias then (rest', Nothing) else (dropWhile isSpace rest', Just alias)
      Nothing   -> (t, Nothing)

-- | Parse a parenthesised import list. Expects the input to start with `(`.
-- Returns the union of every item's expansion (`Foo(..)` expands to the
-- type plus its constructors when known).
parseNameList :: String -> Set String
parseNameList s = case dropWhile isSpace s of
  '(':rest ->
    let inner = takeWhile (/= ')') rest  -- joinImports ensures the matching
                                         -- `)` is on the same logical line
        items = splitOnComma inner
    in Set.unions (map parseItem items)
  _ -> Set.empty

-- | Split a string on top-level commas. The input has already had outer
-- `(...)` stripped, so we don't need to track nesting; commas inside
-- `(..)` or `(<op>)` are handled by the item-level parser.
splitOnComma :: String -> [String]
splitOnComma s = case break (== ',') s of
  (chunk, [])     -> [chunk]
  (chunk, _:rest) -> chunk : splitOnComma rest

-- | Parse one item from an import list. Recognises:
--   * `foo`                bare identifier
--   * `(++)`               operator
--   * `Foo`                type name only
--   * `Foo(..)`            type name + its constructors (table lookup)
--   * `Foo(C1, C2)`        type name + the listed constructors
parseItem :: String -> Set String
parseItem raw =
  case dropWhile isSpace raw of
    ""        -> Set.empty
    '(':rest  ->
      -- Operator import like "(++)" -- take everything up to the next ')'.
      let op = takeWhile (/= ')') rest
      in if null op then Set.empty else Set.singleton op
    name ->
      let typeName = takeWhile isItemChar name
          afterTy  = dropWhile isItemChar name
      in case dropWhile isSpace afterTy of
           '(':parenRest
             | "..)" `isPrefixOf` dropWhile isSpace parenRest
             -> Set.insert typeName (Set.fromList (knownConstructors typeName))
             | otherwise
             -> -- Explicit ctor list: `Foo(C1, C2, ...)`
                let ctorBody = takeWhile (/= ')') parenRest
                    ctors    = mapMaybe parseSimpleName (splitOnComma ctorBody)
                in Set.insert typeName (Set.fromList ctors)
           _ -> if null typeName then Set.empty else Set.singleton typeName
  where
    isItemChar c = isAlphaNum c || c == '_' || c == '\''

-- | Walk all joined import lines and emit `(Mod, Foo)` pairs for every
-- `Foo(..)` whose constructors aren't in `knownConstructors`. Used by the
-- IO finalizer to know which types it has to query via `:info`.
collectUnknownDotDot :: [String] -> String -> [String]
collectUnknownDotDot joined modName =
  [ ty
  | l <- joined
  , Just (m', spec, Nothing) <- [parseImport l]
  , m' == modName
  , ty <- dotDotTypesInSpec spec l
  , null (knownConstructors ty)
  ]
  where
    -- We need to re-extract the type names that had `(..)`. Easiest: search
    -- the raw joined line for `Foo(..)` occurrences. (parseSpec doesn't
    -- preserve that level of detail.)
    dotDotTypesInSpec ImportAll        _ = []
    dotDotTypesInSpec (ImportHiding _) _ = []
    dotDotTypesInSpec (ImportOnly _)   l = scanForDotDot l

scanForDotDot :: String -> [String]
scanForDotDot = go
  where
    go []  = []
    go s   =
      let (before, after) = break (== '(') s
      in case after of
           '(':'.':'.':')':rest ->
             let ty = takeIdent (reverse (dropWhile isSpace (reverse before)))
             in if null ty then go rest else ty : go rest
           '(':rest -> go rest
           _        -> []

    -- Walk backwards from end of `before` to find a contiguous identifier.
    takeIdent s =
      let revIdent = takeWhile isItemChar (reverse s)
      in reverse revIdent

    isItemChar c = isAlphaNum c || c == '_' || c == '\''

-- | Parse a bare identifier from a string (whitespace-stripped). Used
-- inside a `Foo(C1, C2)` constructor list.
parseSimpleName :: String -> Maybe String
parseSimpleName s =
  let trimmed = dropWhile isSpace s
      name    = takeWhile (\c -> isAlphaNum c || c == '_' || c == '\'') trimmed
  in if null name then Nothing else Just name

-- | The constructors brought into scope by `Foo(..)` for a small set of
-- well-known Prelude types. For unknown `Foo`, we conservatively keep
-- only the type name itself -- losing the constructors is safer than
-- offering names that aren't really visible.
knownConstructors :: String -> [String]
knownConstructors ty = case ty of
  "Maybe"    -> ["Just", "Nothing"]
  "Either"   -> ["Left", "Right"]
  "Bool"     -> ["True", "False"]
  "Ordering" -> ["LT", "EQ", "GT"]
  _          -> []

dropPragmaWords :: String -> String
dropPragmaWords s
  | "{-#" `isPrefixOf` s =
      case dropWhile (/= '}') s of
        '}':rest -> dropPragmaWords (dropWhile (== ' ') rest)
        _        -> s
  | "safe " `isPrefixOf` s = dropPragmaWords (drop 5 s)
  | otherwise = s

stripPrefix' :: String -> String -> Maybe String
stripPrefix' p s
  | p `isPrefixOf` s = Just (drop (length p) s)
  | otherwise        = Nothing
