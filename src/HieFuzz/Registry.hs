{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
module HieFuzz.Registry
  ( ValueSpec(..)
  , Mode(..)
  , lookupSpec
  , generateValue
  , defaultValueFor
  ) where

import qualified Data.ByteString.Char8 as BSC
import Data.ByteString (ByteString)
import qualified Data.Text as T
import Data.Text (Text)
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
  "Double"   -> Just "0.0"
  "Bool"     -> Just "False"
  "Char"     -> Just "' '"
  "String"   -> Just "\"\""
  "[Char]"   -> Just "\"\""
  "[Int]"    -> Just "[]"
  "[Bool]"   -> Just "[]"
  "[String]" -> Just "[]"
  _          -> Nothing

lookupSpec :: Text -> Maybe ValueSpec
lookupSpec key = case T.unpack key of
  "Int"      -> Just intSpec
  "Integer"  -> Just integerSpec
  "Double"   -> Just doubleSpec
  "Bool"     -> Just boolSpec
  "Char"     -> Just charSpec
  "String"   -> Just stringSpec
  "[Char]"   -> Just stringSpec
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

intSpec        = genericSpec @Int        20
integerSpec    = genericSpec @Integer    20
doubleSpec     = genericSpec @Double     5
boolSpec       = genericSpec @Bool       0
charSpec       = printableCharSpec
stringSpec     = printableStringSpec
intListSpec    = genericSpec @[Int]      4
boolListSpec   = genericSpec @[Bool]     4
stringListSpec = genericSpec @[String]   3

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
