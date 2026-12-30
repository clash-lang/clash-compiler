-- A function that Clash makes during normalization can have the same definition
-- as another top entity. Clash used that top entity instead, without recording
-- the dependency in the manifest.
module T3654_SharedWithTopEntity where

import qualified Prelude as P

import Clash.Prelude

import Control.Monad (when)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

subSaturating :: Unsigned 8 -> Unsigned 8 -> Unsigned 8
subSaturating a b = if a > b then a - b else 0
{-# OPAQUE subSaturating #-}

-- Same as the argument of 'map' in 'topEntity'
subTop :: Unsigned 8 -> Unsigned 8 -> Unsigned 8
subTop k x = subSaturating x k
{-# OPAQUE subTop #-}
{-# ANN subTop (defSyn "sub_top") #-}

-- Same as 'step' in 'topEntity'
macTop :: Unsigned 8 -> Unsigned 8 -> Unsigned 8 -> Unsigned 8
macTop k acc x = case boundedAdd acc (boundedMul k x) of
  r | r > 200   -> 100
    | x == 0    -> r - 1
    | otherwise -> r
{-# ANN macTop (defSyn "mac_top") #-}

topEntity ::
  Unsigned 8 ->
  Vec 4 (Unsigned 8) ->
  Vec 4 (Unsigned 8) ->
  (Vec 4 (Unsigned 8), Unsigned 8, Unsigned 8)
topEntity k xs ys =
  (map (\x -> subSaturating x k) xs, foldl step 0 xs, foldl step 1 ys)
 where
  step acc x = case boundedAdd acc (boundedMul k x) of
    r | r > 200   -> 100
      | x == 0    -> r - 1
      | otherwise -> r
{-# ANN topEntity (defSyn "topEntity") #-}

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- P.readFile (topDir </> show 'topEntity </> "topEntity.v")
  flip P.mapM_ ["sub_top", "mac_top"] $ \other ->
    when (other `isInfixOf` content) $
      P.error ("topEntity instantiates " <> other <> ":\n\n" <> content)
