{-|
  Copyright   :  (C) 2013-2016, University of Twente,
                     2016-2017, Myrtle Software Ltd,
                     2017-2022, Google Inc.,
                     2017-2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>
-}

{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Clash.GHC.Evaluator.Primitive
  ( ghcPrimStep
  , ghcPrimUnwind
  , isUndefinedPrimVal
  , isUndefinedXPrimVal
  ) where

import qualified Data.HashMap.Strict as HashMap
import           Data.Text.Extra     (showt)
import           GHC.Prim

import           Clash.Core.Evaluator.Types
import Clash.Core.HasType (applyTypeToArgs)
import           Clash.Core.Literal  (Literal (..))
import Clash.Core.Term (PrimInfo (..), Term (..))
import Clash.Core.Util (undefinedPrims, undefinedXPrims)

import qualified Clash.Normalize.Primitives as NP
import qualified Clash.Sized.Internal.BitVector as BitVector

import {-# SOURCE #-} Clash.GHC.Evaluator

import qualified Clash.Sized.Internal.BitVector
import qualified Clash.Sized.Internal.Index
import qualified Clash.Sized.Internal.Signed
import qualified Clash.Sized.Internal.Unsigned
import qualified Clash.Sized.Vector
import qualified GHC.Classes
import qualified GHC.CString

import Clash.GHC.Evaluator.Primitive.Util
import Clash.GHC.Evaluator.Primitives (ghcPrimStepImpls)

isUndefinedPrimVal :: Value -> Bool
isUndefinedPrimVal (PrimVal (PrimInfo{primName}) _ _) =
  primName `elem` undefinedPrims
isUndefinedPrimVal _ = False

isUndefinedXPrimVal :: Value -> Bool
isUndefinedXPrimVal (PrimVal (PrimInfo{primName}) _ _) =
  primName `elem` undefinedXPrims
isUndefinedXPrimVal _ = False

-- | Evaluation of primitive operations.
ghcPrimUnwind :: PrimUnwind
ghcPrimUnwind tcm p tys vs v [] m
  | primName p `elem` [ showt 'Clash.Sized.Internal.Index.fromInteger#
                       , showt 'GHC.CString.unpackCString#
                       , showt 'GHC.CString.unpackCStringUtf8#
                       , showt 'NP.removedArg
                       , showt ''MutableByteArray#
                       , showt 'NP.undefined
                       , showt 'NP.undefinedX
                       ]
              -- The above primitives are actually values, and not operations.
  = ghcUnwind (PrimVal p tys (vs ++ [v])) m tcm
  | primName p == showt 'Clash.Sized.Internal.BitVector.fromInteger#
  , [naturalLiteral -> Just n, mask] <- vs
  , Just i <- integerLiteral v
  = ghcUnwind (PrimVal p tys [Lit (NaturalLiteral n), mask, Lit (IntegerLiteral (wrapUnsigned n i))]) m tcm
  | primName p == showt 'Clash.Sized.Internal.BitVector.fromInteger##
  , [mask] <- vs
  , Just i <- integerLiteral v
  = ghcUnwind (PrimVal p tys [mask, Lit (IntegerLiteral (wrapUnsigned 1 i))]) m tcm
  | primName p == showt 'Clash.Sized.Internal.Signed.fromInteger#
  , [naturalLiteral -> Just n] <- vs
  , Just i <- integerLiteral v
  = ghcUnwind (PrimVal p tys [Lit (NaturalLiteral n), Lit (IntegerLiteral (wrapSigned n i))]) m tcm
  | primName p == showt 'Clash.Sized.Internal.Unsigned.fromInteger#
  , [naturalLiteral -> Just n] <- vs
  , Just i <- integerLiteral v
  = ghcUnwind (PrimVal p tys [Lit (NaturalLiteral n), Lit (IntegerLiteral (wrapUnsigned n i))]) m tcm
  | isUndefinedPrimVal v
  , not (canIgnoreArgument p (length vs))
  = let tyArgs = map Right tys
        tmArgs = map (Left . valToTerm) (vs ++ [v])
    in  Just $ flip setTerm m $ TyApp (Prim NP.undefined) $
          applyTypeToArgs (Prim p) tcm (primType p) (tyArgs ++ tmArgs)
  | isUndefinedXPrimVal v
  , not (canIgnoreArgument p (length vs))
  = let tyArgs = map Right tys
        tmArgs = map (Left . valToTerm) (vs ++ [v])
    in  Just $ flip setTerm m $ TyApp (Prim NP.undefinedX) $
          applyTypeToArgs (Prim p) tcm (primType p) (tyArgs ++ tmArgs)
  | otherwise
  = ghcPrimStep tcm (forcePrims m) p tys (vs ++ [v]) m

ghcPrimUnwind tcm p tys vs v [e] m0
  -- Note [Lazy primitives]
  -- ~~~~~~~~~~~~~~~~~~~~~~
  --
  -- Primitives are considered undefined when one of their arguments is. _Some_
  -- primitives can still yield a result even though one of their arguments is
  -- undefined. The primitives below are "lazy" in their last argument: their
  -- rules get it unevaluated. See 'canIgnoreArgument' for the other ones.
  | primName p `elem` [  showt 'Clash.Sized.Vector.lazyV
                       , showt 'Clash.Sized.Vector.replicate
                       , "Clash.Sized.Vector.replace_int"
                       , showt '(GHC.Classes.&&)
                       , showt '(GHC.Classes.||)
                       , showt 'BitVector.xToBV
                       , showt 'Clash.Sized.Vector.zipWith
                       , "Clash.Sized.Vector.imap_go"
                       ]
  = if isUndefinedPrimVal v then
      let tyArgs = map Right tys
          tmArgs = map (Left . valToTerm) (vs ++ [v]) ++ [Left e]
      in  Just $ flip setTerm m0 $ TyApp (Prim NP.undefined) $
            applyTypeToArgs (Prim p) tcm (primType p) (tyArgs ++ tmArgs)
    else
      let (m1,i) = newLetBinding tcm m0 e
      in  ghcPrimStep tcm (forcePrims m0) p tys (vs ++ [v,Suspend (Var i)]) m1

ghcPrimUnwind tcm p tys vs (collectValueTicks -> (v, ts)) (e:es) m
  | isUndefinedPrimVal v
  , not (canIgnoreArgument p (length vs))
  = let tyArgs = map Right tys
        tmArgs = map (Left . valToTerm) (vs ++ [v]) ++ map Left (e:es)
    in  Just $ flip setTerm m $ TyApp (Prim NP.undefined) $
          applyTypeToArgs (Prim p) tcm (primType p) (tyArgs ++ tmArgs)
  | otherwise
  = Just . setTerm e $ stackPush (PrimApply p tys (vs ++ [foldr TickValue v ts]) es) m

-- | Can the primitive still yield a result when its n-th argument, counted from
-- zero, is undefined? If so, its evaluation rule gets the undefined argument.
canIgnoreArgument :: PrimInfo -> Int -> Bool
canIgnoreArgument p n = (primName p, n) `elem`
  [ (showt '(Clash.Sized.Vector.++), 1)
  , (showt 'Clash.Sized.Vector.foldr, 1)
  , (showt 'Clash.Sized.Vector.iterateI, 2)
  ]

ghcPrimStep :: PrimStep
ghcPrimStep tcm isSubj pInfo tys args mach =
  case HashMap.lookup (primName pInfo) ghcPrimStepImpls of
    Just impl -> impl tcm isSubj pInfo tys args mach
    Nothing -> Nothing
