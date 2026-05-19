{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
module HieFuzz.Registry
  ( ValueSpec(..)
  , Mode(..)
  , lookupSpec
  , lookupSpec'
  , generateValue
  , defaultValueFor
  , defaultValueFor'
  ) where

import qualified Data.ByteString.Char8 as BSC
import Data.ByteString (ByteString)
import Data.Int (Int8, Int16, Int32, Int64)
import qualified Data.Text as T
import Data.Text (Text)
import Data.Word (Word8, Word16, Word32, Word64)
import Numeric.Natural (Natural)
import System.Random (StdGen, random)
import Test.QuickCheck (Arbitrary, Gen, arbitrary, shrink, elements, listOf)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

data Mode = Fresh | Shrink deriving (Show, Eq)

-- | A pure value generator. Given a `StdGen`, produces a single source-form
-- ByteString (e.g. "5", "\"hi\""). Determinism: same gen + spec -> same out.
-- `shrinkOf` is independent of randomness.
data ValueSpec = ValueSpec
  { genFresh :: StdGen -> ByteString
  , shrinkOf :: ByteString -> [ByteString]
  }

-- Mode-aware single-shot generator. For Shrink mode we try to parse the
-- existing source-form, take all one-step shrinks, and pick the first;
-- if parsing fails or there are no shrinks we fall back to Fresh.
generateValue :: ValueSpec -> Mode -> ByteString -> StdGen -> ByteString
generateValue spec mode original gen = case mode of
  Fresh -> genFresh spec gen
  Shrink -> case shrinkOf spec original of
    (s:_) -> s
    []    -> genFresh spec gen

-- | A *static* sample value for a type. Used by the `NothingExpr` rewrite
-- when the use-site type is known: instead of `Just undefined` we splice
-- `Just <static>` for a real value. Static values are deterministic so
-- mutation output stays reproducible under the same seed.
--
-- For unknown types we return Nothing; the caller falls back to `undefined`.
defaultValueFor :: Text -> Maybe ByteString
defaultValueFor key = case T.unpack key of
  "Int"      -> Just "0"
  "Integer"  -> Just "0"
  "Word"     -> Just "0"
  "Word8"    -> Just "0"
  "Word16"   -> Just "0"
  "Word32"   -> Just "0"
  "Word64"   -> Just "0"
  "Int8"     -> Just "0"
  "Int16"    -> Just "0"
  "Int32"    -> Just "0"
  "Int64"    -> Just "0"
  "Natural"  -> Just "0"
  "Double"   -> Just "0.0"
  "Float"    -> Just "0.0"
  "Bool"     -> Just "False"
  "Char"     -> Just "' '"
  "String"   -> Just "\"\""
  "[Char]"   -> Just "\"\""
  "Text"     -> Just "\"\""
  "ByteString" -> Just "\"\""
  "[Int]"    -> Just "[]"
  "[Bool]"   -> Just "[]"
  "[String]" -> Just "[]"
  _          -> Nothing

-- | `lookupSpec` but with a polymorphic-class fallback when the type
-- is a single type-variable under a recognised constraint
-- (`Num a => a`, `Fractional a => a`, `IsString a => a`, …). These
-- holes are common in Haskell — bare literals under polymorphic
-- signatures — and previously went dead because the registry only
-- keyed on concrete type names.
lookupSpec' :: Text -> Maybe ValueSpec
lookupSpec' key = case lookupSpec key of
  Just s  -> Just s
  Nothing -> polymorphicFallbackSpec key

-- | Like `defaultValueFor`, with the same polymorphic-class fallback
-- as `lookupSpec'`.
defaultValueFor' :: Text -> Maybe ByteString
defaultValueFor' key = case defaultValueFor key of
  Just v  -> Just v
  Nothing -> polymorphicFallbackKey key >>= defaultValueFor

-- | If the rendered type is a single type-variable constrained by one
-- of the recognised classes, map it to the concrete type whose spec
-- we'll use as a source of values. `Num a => a` → `Int`, etc.
--
-- The check is deliberately syntactic: it inspects the rendered text
-- rather than the structured HieType, because we run after canonicalisation.
polymorphicFallbackKey :: Text -> Maybe Text
polymorphicFallbackKey key =
  let s = T.strip key
  in case T.splitOn " => " s of
       [ctx, body]
         | isSingleTypeVar body
         , Just concrete <- lookupClassConstraint ctx body -> Just concrete
       _ -> Nothing

polymorphicFallbackSpec :: Text -> Maybe ValueSpec
polymorphicFallbackSpec key = polymorphicFallbackKey key >>= lookupSpec

-- | A "single type var" is a body like `a`, `b`, …, `a1`. We accept
-- single-letter names possibly followed by digits (matching the
-- tidier in `Type.hs`).
isSingleTypeVar :: Text -> Bool
isSingleTypeVar t = case T.unpack (T.strip t) of
  (c:rest) | c >= 'a' && c <= 'z', all isDigit rest -> True
  _                                                  -> False
  where
    isDigit ch = ch >= '0' && ch <= '9'

-- | Given a (possibly tuple) constraint context like `Num a` or
-- `(Num a, Show a)`, and the body's variable name, return the concrete
-- type we should sample from.
--
-- Class precedence when multiple apply: numeric beats string beats
-- generic. `Fractional` / `Floating` → Double; `Integral` / `Num` → Int;
-- `IsString` → String. We only honour constraints that apply to the
-- body's variable — `Num a => b -> a` (rare but valid) still gets `a`'s
-- constraint enforced.
lookupClassConstraint :: Text -> Text -> Maybe Text
lookupClassConstraint ctxRaw body =
  let v        = T.strip body
      ctxBody  = T.dropAround (\c -> c == '(' || c == ')') (T.strip ctxRaw)
      ctxItems = map T.strip (T.splitOn "," ctxBody)
      classes  = [ cls
                 | item <- ctxItems
                 , let ws = T.words item
                 , length ws >= 2
                 , last ws == v
                 , let cls = T.unwords (init ws)
                 ]
  in pickClass classes

pickClass :: [Text] -> Maybe Text
pickClass cs
  | any (`elem` cs) ["Fractional", "Floating", "RealFloat", "RealFrac"] = Just "Double"
  | any (`elem` cs) ["Integral", "Num", "Real", "Bounded", "Enum"]     = Just "Int"
  | "IsString" `elem` cs                                                = Just "String"
  | otherwise                                                           = Nothing

lookupSpec :: Text -> Maybe ValueSpec
lookupSpec key = case T.unpack key of
  "Int"      -> Just intSpec
  "Integer"  -> Just integerSpec
  "Word"     -> Just wordSpec
  "Word8"    -> Just word8Spec
  "Word16"   -> Just word16Spec
  "Word32"   -> Just word32Spec
  "Word64"   -> Just word64Spec
  "Int8"     -> Just int8Spec
  "Int16"    -> Just int16Spec
  "Int32"    -> Just int32Spec
  "Int64"    -> Just int64Spec
  "Natural"  -> Just naturalSpec
  "Double"   -> Just doubleSpec
  "Float"    -> Just floatSpec
  "Bool"     -> Just boolSpec
  "Char"     -> Just charSpec
  "String"   -> Just stringSpec
  "[Char]"   -> Just stringSpec
  -- Text and ByteString accept string-literal syntax under
  -- `OverloadedStrings`; falling back to a quoted string here works
  -- whenever that extension is enabled (which most real projects do).
  "Text"     -> Just stringSpec
  "ByteString" -> Just stringSpec
  "[Int]"    -> Just intListSpec
  "[Bool]"   -> Just boolListSpec
  "[String]" -> Just stringListSpec
  _          -> Nothing

-- ---------------------------------------------------------------------------
-- Generic plumbing

-- | Run a QC `Gen` deterministically using a `StdGen`-derived seed.
runGen :: Int -> Gen a -> StdGen -> a
runGen sz g stdGen =
  let (seed, _) = random stdGen :: (Int, StdGen)
  in unGen g (mkQCGen seed) sz

genericSpec
  :: forall a. (Arbitrary a, Read a, Show a)
  => Int           -- size for resize
  -> ValueSpec
genericSpec sz = ValueSpec
  { genFresh = \stdGen -> renderShow (runGen sz (arbitrary :: Gen a) stdGen)
  , shrinkOf = \src -> case readMaybe (BSC.unpack src) of
      Just (x :: a) -> map renderShow (shrink x)
      Nothing       -> []
  }

renderShow :: Show a => a -> ByteString
renderShow = BSC.pack . show

-- A Read shim that doesn't import Text.Read at module level
readMaybe :: Read a => String -> Maybe a
readMaybe s = case reads s of
  [(x, "")] -> Just x
  _         -> Nothing

-- ---------------------------------------------------------------------------
-- Concrete specs

intSpec, integerSpec, doubleSpec, boolSpec, charSpec, stringSpec :: ValueSpec
intListSpec, boolListSpec, stringListSpec :: ValueSpec
floatSpec, wordSpec, naturalSpec :: ValueSpec
word8Spec, word16Spec, word32Spec, word64Spec :: ValueSpec
int8Spec, int16Spec, int32Spec, int64Spec :: ValueSpec

intSpec        = genericSpec @Int        20
integerSpec    = genericSpec @Integer    20
doubleSpec     = genericSpec @Double     5
floatSpec      = genericSpec @Float      5
boolSpec       = genericSpec @Bool       0
charSpec       = printableCharSpec
stringSpec     = printableStringSpec
intListSpec    = genericSpec @[Int]      4
boolListSpec   = genericSpec @[Bool]     4
stringListSpec = genericSpec @[String]   3
wordSpec       = genericSpec @Word       20
word8Spec      = genericSpec @Word8       8
word16Spec     = genericSpec @Word16     16
word32Spec     = genericSpec @Word32     20
word64Spec     = genericSpec @Word64     20
int8Spec       = genericSpec @Int8        8
int16Spec      = genericSpec @Int16      16
int32Spec      = genericSpec @Int32      20
int64Spec      = genericSpec @Int64      20
-- `Natural` has no `Arbitrary` instance in QuickCheck. Build one via
-- `Word`'s instance and `fromIntegral` so we never produce a negative
-- candidate (which wouldn't typecheck against `Natural` anyway).
naturalSpec = ValueSpec
  { genFresh = \gen ->
      let w = runGen 20 (arbitrary :: Gen Word) gen
      in renderShow (fromIntegral w :: Natural)
  , shrinkOf = \src -> case readMaybe (BSC.unpack src) of
      Just (x :: Natural) -> map renderShow (shrink (fromIntegral x :: Word))
      Nothing             -> []
  }

-- QC's default `arbitrary @String` happily produces strings with NULs,
-- escape sequences, and codepoints like `\1086245`. They typecheck but are
-- visually useless in mutation output. `PrintableString` is no help either
-- -- it uses `isPrint`, which admits all printable Unicode (CJK, symbols,
-- etc.). Restrict to printable ASCII (' '..'~') for both String and Char.
printableAscii :: Gen Char
printableAscii = elements [' ' .. '~']

printableStringSpec :: ValueSpec
printableStringSpec = ValueSpec
  { genFresh = \gen -> renderShow (runGen 6 (listOf printableAscii) gen)
  , shrinkOf = \src -> case readMaybe (BSC.unpack src) of
      Just (x :: String) -> map renderShow (shrink x)
      Nothing            -> []
  }

printableCharSpec :: ValueSpec
printableCharSpec = ValueSpec
  { genFresh = \gen -> renderShow (runGen 0 printableAscii gen)
  , shrinkOf = \_ -> []
  }
