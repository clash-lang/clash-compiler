-- | Clash shared multiplications and divisions of two case alternatives for its
-- own number types, but not for 'Word' and the sized 'Int' and 'Word' types.
module WordAndSizedInt where

import qualified Prelude as P

import Control.Monad (forM_, when)
import Data.Int (Int8)
import Data.List (isPrefixOf, tails)
import Data.Word (Word16, Word32)
import System.Environment (getArgs)
import System.FilePath ((</>))

import Clash.Prelude

topEntity ::
  Bool ->
  (Word32, Word32, Word32) ->
  (Int8, Int8, Int8) ->
  (Word, Word, Word) ->
  (Word16, Word16, Word16) ->
  Word32 ->
  (Word32, Int8, Word, (Word16, Word16), Word32)
topEntity b (x0, y0, z0) (x1, y1, z1) (x2, y2, z2) (x3, y3, z3) x4 =
  ( (if b then x0 else y0) * z0
  , (if b then x1 else y1) * z1
  , (if b then x2 else y2) `quot` z2
  , (if b then x3 else y3) `quotRem` z3
  -- Not shared, because this divides by powers of two
  , if b then x4 `quot` 4 else x4 `quot` 8
  )

-- | The number of times each operator should occur in the Verilog
expected :: [(String, Int)]
expected = [(" * ", 2), (" / ", 4), (" % ", 1)]

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  forM_ expected $ \(operator, count) -> do
    let actual = P.length (P.filter (operator `isPrefixOf`) (tails content))
    when (actual /= count) $
      P.error ("Expected " <> show count <> " times" <> operator <> "but found " <> show actual)
