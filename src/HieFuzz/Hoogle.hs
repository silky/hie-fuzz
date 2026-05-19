{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module HieFuzz.Hoogle
  ( HoogleResult(..)
  , HoogleError(..)
  , queryAlternatives
  ) where

import Control.Exception (try, SomeException)
import qualified Data.Aeson as A
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Set (Set)
import qualified Data.Text as T
import Data.Text (Text)
import Network.HTTP.Client
  ( newManager, parseRequest, httpLbs, responseBody, responseStatus )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Status (statusCode)

import HieFuzz.Imports (ImportSpec, nameVisible)

data HoogleResult = HoogleResult
  { hrName    :: !Text   -- bare identifier, e.g. "last"
  , hrModule  :: !Text   -- "Data.List"
  , hrItem    :: !Text   -- raw "last :: [a] -> a"
  } deriving (Show, Eq)

data HoogleError
  = HoogleHttpError !String
  | HoogleParseError !String
  | HoogleStatus !Int
  deriving (Show, Eq)

-- | Query the local Hoogle server for identifiers whose type matches the
-- given query. Returns alternatives that pass:
--
--   1. name /= original (don't suggest the identifier as a swap for itself)
--   2. name not in our `magicNames` blacklist (GHC.Base no-ops)
--   3. module key is present in `importMap` AND, if that module was imported
--      with an explicit name list, the candidate's name is in that list
--
-- The per-name filter (rule 3) is what stops us from suggesting
-- `permutations` for `group` when the user wrote `import Data.List (sort,
-- nub, group)` -- both come from Data.List, but only the three listed
-- names are actually visible.
queryAlternatives
  :: String                       -- base URL, e.g. "http://localhost:8080"
  -> Map String ImportSpec        -- in-scope unqualified imports
  -> Map String String            -- module -> alias for qualified imports
  -> String                       -- the original identifier OccName (excluded)
  -> Text                         -- the query, e.g. ":: [a] -> a"
  -> IO (Either HoogleError [HoogleResult])
queryAlternatives baseUrl importMap qualMap originalName query = do
  let url = baseUrl <> "/?hoogle=" <> urlEncode (T.unpack query) <> "&mode=json&count=40"
  attempt <- try $ do
    mgr <- newManager tlsManagerSettings
    req <- parseRequest url
    httpLbs req mgr
  case attempt of
    Left (e :: SomeException) -> pure (Left (HoogleHttpError (show e)))
    Right resp ->
      let code = statusCode (responseStatus resp)
      in if code /= 200
           then pure (Left (HoogleStatus code))
           else case A.eitherDecode (responseBody resp) of
                  Left err  -> pure (Left (HoogleParseError err))
                  Right (xs :: [HoogleRaw]) -> pure (Right (filterAndConvert xs))
  where
    -- Hoogle's matcher is permissive: a query `:: OccName -> String`
    -- will return shape-near results like `show :: Show a => a -> String`.
    -- Those have a wider constraint set than the hole and are NOT safe
    -- to splice. We post-filter for EXACT body match between the hole's
    -- declared type and each candidate's parsed type.
    queryBody = stripQueryPrefix query

    filterAndConvert =
      filter ((/= T.pack originalName) . hrName)
        . filter (not . (`Set.member` magicNames) . hrName)
        . filter (\r -> nameVisible importMap (T.unpack (hrModule r)) (T.unpack (hrName r))
                    || T.unpack (hrModule r) `Map.member` qualMap)
        . filter typeBodyMatchesQuery
        . map fromRaw

    typeBodyMatchesQuery r =
      let candidateBody = stripQueryPrefix (extractTypeFromItem (hrItem r))
      in normaliseTypeBody candidateBody == normaliseTypeBody queryBody

    -- The Hoogle JSON `item` field is `"name :: type"`. The name is
    -- wrapped in HTML (`<span class=name>...`) and arrows are encoded
    -- as `&gt;`. We strip HTML and decode entities before splitting so
    -- the resulting body matches the rendered query (which uses raw
    -- `=>` / `->` glyphs).
    extractTypeFromItem :: Text -> Text
    extractTypeFromItem t0 =
      let t = decodeEntities (stripHtml t0)
      in case T.breakOn " :: " t of
           (_, rest) | not (T.null rest) -> ":: " <> T.drop 4 rest
           _ -> t

-- | Strip the leading `:: ` from a query, then strip any constraint
-- prefix (anything before `=>`). Whitespace-normalises the result.
stripQueryPrefix :: Text -> Text
stripQueryPrefix t =
  let t1 = case T.stripPrefix ":: " t of
             Just rest -> rest
             Nothing   -> t
  in case T.breakOn " => " t1 of
       (_, rest) | not (T.null rest) -> T.drop 4 rest
       _ -> t1

-- | Collapse internal whitespace and trim, for comparing two rendered
-- type bodies that may differ only in formatting.
normaliseTypeBody :: Text -> Text
normaliseTypeBody = T.unwords . T.words

-- | Identifier names that match common type queries but produce semantically
-- uninteresting mutations: GHC.Base's compiler-hint primitives. They're
-- legitimately re-exported (often through GHC.Base or Prelude) so a module-
-- level filter can't reject them.
magicNames :: Set Text
magicNames = Set.fromList
  [ "lazy"         -- a -> a  (rt.no-op, blocks strictness analysis)
  , "inline"       -- a -> a  (suggests inlining)
  , "noinline"     -- a -> a  (suppresses inlining)
  , "breakpoint"   -- a -> a  (GHCi breakpoint hook)
  , "breakpointCond" -- Bool -> a -> a
  , "asTypeOf"     -- a -> a -> a  (id with a type hint)
  ]

-- ----------------------------------------------------------------------------
-- JSON shape
-- Hoogle JSON: [ { "item": "last :: [a] -> a", "module": { "name": "Data.List" }, ... } ]

data HoogleRaw = HoogleRaw
  { rawItem    :: !Text
  , rawModule  :: !Text
  } deriving Show

instance A.FromJSON HoogleRaw where
  parseJSON = A.withObject "HoogleRaw" $ \o -> do
    item <- o A..: "item"
    mObj <- o A..:? "module" A..!= A.Null
    modName <- case mObj of
      A.Object om -> om A..:? "name" A..!= ""
      _           -> pure ""
    pure (HoogleRaw item modName)

fromRaw :: HoogleRaw -> HoogleResult
fromRaw r =
  let nm = parseName (rawItem r)
  in HoogleResult { hrName = nm, hrModule = rawModule r, hrItem = rawItem r }

-- "last :: [a] -> a"   →  "last"
-- "(+) :: Num a => …"  →  "+"      (we want just `+` so it can be operator-spliced)
-- "&lt;b&gt;foo&lt;/b&gt; :: …"   →  "foo"   (Hoogle wraps highlighted chars in HTML)
parseName :: Text -> Text
parseName item =
  let cleaned = decodeEntities (stripHtml item)
      bare    = T.takeWhile (\c -> c /= ' ' && c /= ':') cleaned
      paren   = T.length bare >= 2 && T.head bare == '(' && T.last bare == ')'
  in if paren then T.init (T.tail bare) else bare

-- Decode the small set of HTML entities Hoogle actually emits.
decodeEntities :: Text -> Text
decodeEntities =
    T.replace "&lt;"   "<"
  . T.replace "&gt;"   ">"
  . T.replace "&quot;" "\""
  . T.replace "&#39;"  "'"
  . T.replace "&amp;"  "&"

stripHtml :: Text -> Text
stripHtml = go
  where
    go t = case T.breakOn "<" t of
      (before, rest) | T.null rest -> before
                     | otherwise   ->
                         case T.breakOn ">" rest of
                           (_, "")       -> before
                           (_, rest')    -> before <> go (T.drop 1 rest')

-- ----------------------------------------------------------------------------
-- url encoding (minimal, ascii-safe)

urlEncode :: String -> String
urlEncode = concatMap enc
  where
    enc c
      | c `elem` ("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_.~" :: String) = [c]
      | c == ' '   = "+"
      | otherwise  = '%' : pad2 (showHex16 (fromEnum c))
    pad2 s = if length s < 2 then '0' : s else s
    showHex16 n
      | n < 16    = [hex n]
      | otherwise = showHex16 (n `div` 16) ++ [hex (n `mod` 16)]
    hex n
      | n < 10    = toEnum (fromEnum '0' + n)
      | otherwise = toEnum (fromEnum 'A' + n - 10)
