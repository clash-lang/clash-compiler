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
  , applyToArray
  , evaluate
  , (==>)
    -- * Arguments
  , int
  , boxedInt
  , boxedString
  , boxedStringUtf8
  , emptyString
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
  , boolTy
  , unboxedTuple
  , statePrimTy
  ) where

import qualified Data.IntMap as IntMap
import Data.Maybe (fromMaybe)
import Data.Primitive.ByteArray
  ( byteArrayFromList, foldrByteArray, sizeofByteArray, thawByteArray
  , unsafeFreezeByteArray )
import qualified Data.Text as Text
import GHC.Exts
  ( MutableByteArray#, State#, realWorld#, unpackCString#, unpackCStringUtf8# )
import GHC.Float (castDoubleToWord64)
import qualified Language.Haskell.TH as TH
import Test.Tasty.HUnit (Assertion, (@?=))

import Clash.Core.DataCon (DataCon (..), DcStrictness (Lazy))
import Clash.Core.Evaluator.Types
  (Machine (..), Value (DC, Lit, PrimVal), valToTerm, whnf)
import Clash.Core.Literal (Literal (..))
import Clash.Core.Name (mkUnsafeSystemName)
import Clash.Core.Pretty (showPpr)
import Clash.Core.Term
  ( IsMultiPrim (SingleResult), PrimInfo (..), PrimUnfolding (NoUnfolding)
  , Term (Data, Literal, Prim, TyApp), WorkInfo (WorkNever), collectArgs
  , mkApps )
import Clash.Core.TyCon
  (AlgTyConRhs (DataTyCon), TyCon (..), TyConMap, tyConDataCons)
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

import Clash.GHC.Evaluator (evaluator)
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
  | Boolean Bool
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
apply name arguments resultType =
  fst <$> applyToArray name arguments resultType

-- | Like 'apply', but also gives the words that the mutable array among the
-- arguments holds afterwards.
applyToArray :: TH.Name -> [Argument] -> Type -> IO (Result, [Word])
applyToArray name arguments resultType = do
  machine <- machineFor arguments
  let
    info = primitiveFor name arguments resultType
    -- Like the evaluator, hand the last argument to 'ghcPrimUnwind'.
    result = case reverse (map argumentValue arguments) of
      [] -> ghcPrimStep typeConstructors False info [] [] machine
      lastValue : others ->
        ghcPrimUnwind typeConstructors info [] (reverse others) lastValue []
          machine
  pure
    ( maybe NotEvaluated (toResult . mTerm) result
    , arrayOf (fromMaybe machine result) )

-- | Evaluate a primitive applied to arguments. Unlike 'apply' this starts
-- from the term, so the evaluator first has to evaluate the arguments.
evaluate :: TH.Name -> [Argument] -> Type -> IO Result
evaluate name arguments resultType = do
  machine <- machineFor arguments
  let
    term = mkApps (Prim (primitiveFor name arguments resultType))
      (map (Left . valToTerm . argumentValue) arguments)
  pure . toResult . mTerm $
    whnf evaluator typeConstructors False machine{mTerm = term}

-- | A machine that holds the arrays of these arguments, and nothing else.
machineFor :: [Argument] -> IO Machine
machineFor arguments = do
  supply <- newSupply
  arrays <-
    traverse copyArray [array | Just array <- map argumentArray arguments]
  pure Machine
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

-- | The primitive with this name that takes these arguments.
primitiveFor :: TH.Name -> [Argument] -> Type -> PrimInfo
primitiveFor name arguments resultType =
  primitive name (foldr (mkFunTy . argumentType) resultType arguments)

-- | Check that the action gives this result.
(==>) :: (Eq a, Show a) => IO a -> a -> Assertion
action ==> expected = action >>= (@?= expected)

toResult :: Term -> Result
toResult term = case collectArgs term of
  (Literal literal, []) -> Value literal
  (Data constructor, [])
    | constructor == constructorOf boolTyCon 1 -> Boolean False
    | constructor == constructorOf boolTyCon 2 -> Boolean True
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

-- | A 'String' that is a literal in the source code: GHC writes it as
-- @unpackCString#@ applied to that literal.
boxedString :: String -> Argument
boxedString = stringLiteral 'unpackCString#

-- | A 'String' literal with characters outside ASCII: GHC writes it as
-- @unpackCStringUtf8#@ applied to the UTF-8 bytes of the string. This takes
-- those bytes.
boxedStringUtf8 :: String -> Argument
boxedStringUtf8 = stringLiteral 'unpackCStringUtf8#

stringLiteral :: TH.Name -> String -> Argument
stringLiteral unpack bytes = Argument
  { argumentType = stringTy
  , argumentValue =
      PrimVal (primitive unpack (mkFunTy stringPrimTy stringTy)) []
        [Lit (StringLiteral bytes)]
  , argumentArray = Nothing
  }

-- | The 'String' @""@. GHC writes it as the empty list.
emptyString :: Argument
emptyString = Argument
  { argumentType = stringTy
  , argumentValue = DC (constructorOf listTyCon 1) [Right charTy]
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

-- | The type 'Bool'.
boolTy :: Type
boolTy = mkTyConApp (tyConName boolTyCon) []

-- | The type 'String'.
stringTy :: Type
stringTy = mkTyConApp (tyConName listTyCon) [charTy]

charTy :: Type
charTy = standInTy 2002 ''Char

-- | The type 'Int'.
boxedIntTy :: Type
boxedIntTy = mkTyConApp (tyConName boxedIntTyCon) []

-- | A stand-in for the type constructor of unboxed tuples with this many
-- fields. The evaluator only uses it to find the data constructor.
unboxedTupleTyCon :: Int -> TyCon
unboxedTupleTyCon size =
  standInTyCon (fromIntegral (1000 + 10 * size)) "(#,#)" (2 * size) [size]

-- | Stand-ins for the type constructors of 'Int', 'Bool' and lists.
boxedIntTyCon, boolTyCon, listTyCon :: TyCon
boxedIntTyCon = standInTyCon 3000 "Int" 0 [1]
boolTyCon = standInTyCon 4000 "Bool" 0 [0, 0]
listTyCon = standInTyCon 5000 "[]" 1 [0, 2]

boxedIntConstructor :: DataCon
boxedIntConstructor = constructorOf boxedIntTyCon 1

-- | The data constructor at this position in the definition of the type,
-- counting from 1.
constructorOf :: TyCon -> Int -> DataCon
constructorOf tyCon position = tyConDataCons tyCon !! (position - 1)

-- | A stand-in for a type constructor with this many type arguments. It gets
-- one data constructor for each number of fields in the list. The data
-- constructors get the uniques after the one of the type.
standInTyCon :: Unique -> Text.Text -> Int -> [Int] -> TyCon
standInTyCon unique name arity fieldCounts = tyCon
 where
  tyCon = AlgTyCon
    { tyConUniq = unique
    , tyConName = mkUnsafeSystemName name unique
    , tyConKind = liftedTypeKind
    , tyConArity = arity
    , algTcRhs = DataTyCon (zipWith constructor [1 ..] fieldCounts)
    , isClassTc = False
    , tyConTransparent = False
    , tyConFamilyInst = Nothing
    }
  constructor tag fields = MkData
    { dcName = mkUnsafeSystemName name (unique + fromIntegral tag)
    , dcUniq = unique + fromIntegral tag
    , dcTag = tag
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
  | tyCon <- boxedIntTyCon : boolTyCon : map unboxedTupleTyCon [2 .. 4] ]
