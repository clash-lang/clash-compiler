{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Apply the evaluator's rule for a primitive to literal arguments, without
  compiling a design.
-}

{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Test.Clash.GHC.Evaluator.Primitive
  ( -- * Applying a rule
    Argument
  , Result (..)
  , apply
  , (==>)
  , applyToArray
    -- * Arguments
  , int
  , boxedInt
  , int8
  , int16
  , int32
  , int64
  , word
  , word8
  , word16
  , word32
  , word64
  , double
  , integer
  , natural
  , string
  , undefinedOf
  , wordArray
  , mutableWordArray
  , realWorld
    -- * Types
  , boxedIntTy
  , unboxedTuple
  , statePrimTy
  ) where

import qualified Data.IntMap as IntMap
import Data.Maybe (fromMaybe)
import Data.Primitive.ByteArray
  ( byteArrayFromList, foldrByteArray, sizeofByteArray, thawByteArray
  , unsafeFreezeByteArray )
import qualified Data.Text as Text
import GHC.Exts (MutableByteArray#, State#, realWorld#)
import GHC.Float (castDoubleToWord64)
import qualified Language.Haskell.TH as TH
import Test.Tasty.HUnit (Assertion, (@?=))

import Clash.Core.DataCon (DataCon (..), DcStrictness (Lazy))
import Clash.Core.Evaluator.Types (Machine (..), Value (DC, Lit, PrimVal))
import Clash.Core.Literal (Literal (..))
import Clash.Core.Name (mkUnsafeSystemName)
import Clash.Core.Pretty (showPpr)
import Clash.Core.Term
  ( IsMultiPrim (SingleResult), PrimInfo (..), PrimUnfolding (NoUnfolding)
  , Term (Data, Literal, Prim, TyApp), WorkInfo (WorkNever), collectArgs )
import Clash.Core.TyCon (AlgTyConRhs (DataTyCon), TyCon (..), TyConMap)
import Clash.Core.Type (Type, mkFunTy, mkTyConApp)
import Clash.Core.TysPrim
  ( byteArrayPrimTy, doublePrimTy, int16PrimTy, int32PrimTy, int64PrimTy
  , int8PrimTy, intPrimTy, integerPrimTy, liftedTypeKind, naturalPrimTy
  , stringPrimTy, word16PrimTy, word32PrimTy, word64PrimTy, word8PrimTy
  , wordPrimTy )
import Clash.Core.Util (undefinedPrims)
import Clash.Core.VarEnv (emptyInScopeSet, emptyVarEnv, emptyVarSet)
import qualified Clash.Data.UniqMap as UniqMap
import qualified Clash.Normalize.Primitives as NP
import Clash.Unique (Unique)
import Clash.Util.Supply (newSupply)

import Clash.GHC.Evaluator.Primitive (ghcPrimStep, ghcPrimUnwind)

-- | An argument of a primitive.
data Argument = Argument
  { argumentType :: Type
  , argumentValue :: Value
  , argumentArray :: Maybe Term
  -- ^ The contents of a mutable array. The evaluator keeps those apart from
  -- the value, which only holds an address.
  }

-- | What a primitive evaluated to, in a form that is easy to compare.
data Result
  = NotEvaluated
  -- ^ The evaluator has no result for these arguments.
  | Value Literal
  | Constructor [Result]
  -- ^ The fields of a data constructor, for example of an unboxed tuple.
  | Undefined
  | State
  -- ^ The token that primitives with side effects take and return.
  | Other String
  -- ^ Any other term, pretty printed.
  deriving (Eq, Show)

-- | Apply the evaluator's rule for a primitive to arguments. The last argument
-- is the type of the result.
--
-- The primitive is given as a Template Haskell name, e.g. @'GHC.Exts.ctz#@.
apply :: TH.Name -> [Argument] -> Type -> IO Result
apply name arguments resultType = do
  supply <- newSupply
  let
    info = primitive name (foldr (mkFunTy . argumentType) resultType arguments)
    arrays = [array | Just array <- map argumentArray arguments]
    machine = Machine
      { mHeapPrim = (IntMap.fromList (zip [0 ..] arrays), length arrays)
      , mHeapGlobalBase = emptyVarEnv
      , mHeapGlobalOverlay = emptyVarEnv
      , mHeapGlobalDeleted = emptyVarSet
      , mHeapLocal = emptyVarEnv
      , mStack = []
      , mSupply = supply
      , mScopeNames = emptyInScopeSet
      , mTerm = Literal (IntLiteral 0)
      }
    -- Like the evaluator, hand the last argument to 'ghcPrimUnwind'.
    result = case reverse (map argumentValue arguments) of
      [] -> ghcPrimStep typeConstructors False info [] [] machine
      lastValue : others ->
        ghcPrimUnwind typeConstructors info [] (reverse others) lastValue []
          machine
  pure (maybe NotEvaluated (toResult . mTerm) result)

-- | Check that the action gives this result.
(==>) :: (Eq a, Show a) => IO a -> a -> Assertion
action ==> expected = action >>= (@?= expected)

-- | Like 'apply', but also gives the words that the mutable array among the
-- arguments holds afterwards.
applyToArray :: TH.Name -> [Argument] -> Type -> IO (Result, [Word])
applyToArray name arguments resultType = do
  supply <- newSupply
  arrays <-
    traverse copyArray [array | Just array <- map argumentArray arguments]
  let
    info = primitive name (foldr (mkFunTy . argumentType) resultType arguments)
    machine = Machine
      { mHeapPrim = (IntMap.fromList (zip [0 ..] arrays), length arrays)
      , mHeapGlobalBase = emptyVarEnv
      , mHeapGlobalOverlay = emptyVarEnv
      , mHeapGlobalDeleted = emptyVarSet
      , mHeapLocal = emptyVarEnv
      , mStack = []
      , mSupply = supply
      , mScopeNames = emptyInScopeSet
      , mTerm = Literal (IntLiteral 0)
      }
    result = case reverse (map argumentValue arguments) of
      [] -> ghcPrimStep typeConstructors False info [] [] machine
      lastValue : others ->
        ghcPrimUnwind typeConstructors info [] (reverse others) lastValue []
          machine
  pure
    ( maybe NotEvaluated (toResult . mTerm) result
    , arrayOf (fromMaybe machine result) )

toResult :: Term -> Result
toResult term = case collectArgs term of
  (Literal literal, []) -> Value literal
  (Data _, arguments) -> Constructor [toResult field | Left field <- arguments]
  (Prim info, []) | primName info == primName realWorldPrimitive -> State
  _ | TyApp (Prim info) _ <- term
    , primName info `elem` undefinedPrims -> Undefined
    | otherwise -> Other (showPpr term)

-- | The words of the mutable array that the machine holds, if any.
arrayOf :: Machine -> [Word]
arrayOf machine = case IntMap.lookup 0 (fst (mHeapPrim machine)) of
  Just (Literal (ByteArrayLiteral bytes)) -> foldrByteArray (:) [] bytes
  _ -> []

-- | A copy of an array. The evaluator writes to the array it is given, and a
-- test must not see what another test wrote.
copyArray :: Term -> IO Term
copyArray term = case term of
  Literal (ByteArrayLiteral bytes) -> do
    copy <- thawByteArray bytes 0 (sizeofByteArray bytes)
    Literal . ByteArrayLiteral <$> unsafeFreezeByteArray copy
  _ -> pure term

-- | A primitive with this name and type.
primitive :: TH.Name -> Type -> PrimInfo
primitive name ty = PrimInfo
  { primName = Text.pack (show name)
  , primType = ty
  , primWorkInfo = WorkNever
  , primMultiResult = SingleResult
  , primUnfolding = NoUnfolding
  }

literalArgument :: Type -> Literal -> Argument
literalArgument ty value = Argument ty (Lit value) Nothing

int, int8, int16, int32, int64 :: Integer -> Argument
int = literalArgument intPrimTy . IntLiteral
int8 = literalArgument int8PrimTy . Int8Literal
int16 = literalArgument int16PrimTy . Int16Literal
int32 = literalArgument int32PrimTy . Int32Literal
int64 = literalArgument int64PrimTy . Int64Literal

word, word8, word16, word32, word64 :: Integer -> Argument
word = literalArgument wordPrimTy . WordLiteral
word8 = literalArgument word8PrimTy . Word8Literal
word16 = literalArgument word16PrimTy . Word16Literal
word32 = literalArgument word32PrimTy . Word32Literal
word64 = literalArgument word64PrimTy . Word64Literal

-- | An 'Int': its constructor applied to a literal.
boxedInt :: Integer -> Argument
boxedInt i = Argument
  { argumentType = boxedIntTy
  , argumentValue = DC boxedIntConstructor [Left (Literal (IntLiteral i))]
  , argumentArray = Nothing
  }

double :: Double -> Argument
double = literalArgument doublePrimTy . DoubleLiteral . castDoubleToWord64

integer, natural :: Integer -> Argument
integer = literalArgument integerPrimTy . IntegerLiteral
natural = literalArgument naturalPrimTy . NaturalLiteral

-- | A string literal. The evaluator uses these for values of type @Addr#@.
string :: String -> Argument
string = literalArgument stringPrimTy . StringLiteral

-- | An undefined value of this type.
undefinedOf :: Type -> Argument
undefinedOf ty = Argument ty (PrimVal NP.undefined [ty] []) Nothing

-- | A byte array that holds these words.
wordArray :: [Word] -> Argument
wordArray =
  literalArgument byteArrayPrimTy . ByteArrayLiteral . byteArrayFromList

-- | A mutable byte array that holds these words. A primitive can take one such
-- argument: the array always gets address 0.
mutableWordArray :: [Word] -> Argument
mutableWordArray contents = Argument
  { argumentType = ty
  , argumentValue =
      PrimVal (primitive ''MutableByteArray# (mkFunTy intPrimTy ty)) []
        [Lit (IntLiteral 0)]
  , argumentArray =
      Just (Literal (ByteArrayLiteral (byteArrayFromList contents)))
  }
 where
  ty = standInTy 2000 ''MutableByteArray#

-- | The token that primitives with side effects take and return.
realWorld :: Argument
realWorld = Argument
  { argumentType = statePrimTy
  , argumentValue = PrimVal realWorldPrimitive [] []
  , argumentArray = Nothing
  }

realWorldPrimitive :: PrimInfo
realWorldPrimitive = primitive 'realWorld# statePrimTy

-- | The type of 'realWorld'.
statePrimTy :: Type
statePrimTy = standInTy 2001 ''State#

-- | A stand-in for a type the evaluator does not look into.
standInTy :: Unique -> TH.Name -> Type
standInTy unique name =
  mkTyConApp (mkUnsafeSystemName (Text.pack (show name)) unique) []

-- | The type of an unboxed tuple with fields of the given types.
--
-- Like the real one, it first takes a @RuntimeRep@ for each field. The
-- evaluator ignores those, so any type will do.
unboxedTuple :: [Type] -> Type
unboxedTuple fields =
  mkTyConApp (tyConName (unboxedTupleTyCon (length fields)))
    (map (const liftedTypeKind) fields <> fields)

-- | The type 'Int'.
boxedIntTy :: Type
boxedIntTy = mkTyConApp (tyConName boxedIntTyCon) []

-- | A stand-in for the type constructor of unboxed tuples with this many
-- fields. The evaluator only uses it to find the data constructor.
unboxedTupleTyCon :: Int -> TyCon
unboxedTupleTyCon size =
  fst (standInTyCon (fromIntegral (1000 + 10 * size)) "(#,#)" (2 * size) size)

-- | A stand-in for the type constructor of 'Int', and its data constructor.
boxedIntTyCon :: TyCon
boxedIntConstructor :: DataCon
(boxedIntTyCon, boxedIntConstructor) = standInTyCon 3000 "Int" 0 1

-- | A stand-in for a type constructor with one data constructor, with this
-- many type arguments and fields. The data constructor gets the next unique.
standInTyCon :: Unique -> Text.Text -> Int -> Int -> (TyCon, DataCon)
standInTyCon unique name arity fields = (tyCon, constructor)
 where
  tyCon = AlgTyCon
    { tyConUniq = unique
    , tyConName = mkUnsafeSystemName name unique
    , tyConKind = liftedTypeKind
    , tyConArity = arity
    , algTcRhs = DataTyCon [constructor]
    , isClassTc = False
    }
  constructor = MkData
    { dcName = mkUnsafeSystemName name (unique + 1)
    , dcUniq = unique + 1
    , dcTag = 1
    , dcType = mkTyConApp (tyConName tyCon) []
    , dcUnivTyVars = []
    , dcExtTyVars = []
    , dcArgTys = []
    , dcArgStrict = replicate fields Lazy
    , dcFieldLabels = []
    }

typeConstructors :: TyConMap
typeConstructors = UniqMap.fromList
  [ (tyConName tyCon, tyCon)
  | tyCon <- boxedIntTyCon : map unboxedTupleTyCon [2 .. 4] ]
