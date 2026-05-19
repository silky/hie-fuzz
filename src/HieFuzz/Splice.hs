module HieFuzz.Splice
  ( ByteRange(..)
  , spanToByteRange
  , splice
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.ByteString (ByteString)

import GHC.Types.SrcLoc
  ( RealSrcSpan
  , srcSpanStartLine, srcSpanStartCol
  , srcSpanEndLine, srcSpanEndCol
  )

data ByteRange = ByteRange { rStart, rEnd :: !Int } deriving (Show, Eq)

-- | Convert a RealSrcSpan into a [start, end) byte range against the original
-- source. Assumes ASCII (column == byte). For UTF-8 content, this would
-- need to count bytes-per-line; v1 sticks to ASCII inputs.
spanToByteRange :: ByteString -> RealSrcSpan -> ByteRange
spanToByteRange src sp =
  let ls = BSC.lines src
      lineStarts = scanl (\acc l -> acc + BS.length l + 1) 0 ls
      startLine = srcSpanStartLine sp - 1
      endLine   = srcSpanEndLine sp - 1
      startCol  = srcSpanStartCol sp - 1
      endCol    = srcSpanEndCol sp - 1
      sb = (lineStarts !! startLine) + startCol
      eb = (lineStarts !! endLine)   + endCol
  in ByteRange sb eb

splice :: ByteString -> ByteRange -> ByteString -> ByteString
splice src (ByteRange s e) repl =
  BS.take s src <> repl <> BS.drop e src
