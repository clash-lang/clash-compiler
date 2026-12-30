{-# LANGUAGE CPP #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Clash.Util.Interpolate    as I

import           Control.Monad             (unless, forM_)
import           Clash.Annotations.Primitive (HDL(..))
import qualified Data.Text                 as Text
import           Data.Default              (def)
import           Data.List                 ((\\), intercalate, isPrefixOf, isSuffixOf)
import           Data.List.Extra           (trim)
import           Data.Maybe                (mapMaybe)
import           Data.Version              (versionBranch)
import           System.Directory
  ( findExecutable, getCurrentDirectory, doesDirectoryExist, makeAbsolute
  , setCurrentDirectory, listDirectory)
import           System.Environment
import           System.FilePath           ((</>))
import           System.Info
import           System.IO.Temp            (withSystemTempDirectory)
import           System.Process            (readProcess)
import           GHC.Conc                  (numCapabilities)
import           GHC.Stack
import           GHC.IO.Unsafe             (unsafePerformIO)
import           Text.Printf               (printf)

import           Test.Tasty
import           Test.Tasty.Common
import           Test.Tasty.Clash

import           Control.Retry        (RetryAction(ConsultPolicy, DontRetry), RetryPolicyM, RetryStatus)
import           Data.List            (isInfixOf)
import           Test.Tasty.Flaky     (flakyTestWithRetryAction, limitRetries)
import           Test.Tasty.Providers (Result)

import qualified Language.Haskell.TH.Syntax as TH
import qualified T3105

-- | GHC version as major.minor.patch1. For example: 8.10.2.
ghcVersion3 :: String
ghcVersion3 =
#ifdef __GLASGOW_HASKELL_PATCHLEVEL2__
  let ghc_p1 = __GLASGOW_HASKELL_PATCHLEVEL1__
      ghc_p2 = __GLASGOW_HASKELL_PATCHLEVEL2__ in
  case ghc_p2 of
    0 ->
      intercalate "." (map show (versionBranch compilerVersion <> [ghc_p1]))
    _ ->
      intercalate "." (map show (versionBranch compilerVersion <> [ghc_p1,ghc_p2]))
#else
  let ghc_p1 = __GLASGOW_HASKELL_PATCHLEVEL1__ in
  intercalate "." (map show (versionBranch compilerVersion <> [ghc_p1]))
#endif

-- Directory a clash-ghc binary (e.g. clash, clashi) is expected to live in
cabalClashBinDir :: String -> IO String
cabalClashBinDir exe = makeAbsolute rel_path
 where
  rel_path = printf templ platform ghcVersion3 (VERSION_clash_ghc :: String) exe exe
  platform :: String -- XXX: Hardcoded
  platform = case os of
     "mingw32" -> arch <> "-windows"
     _ -> arch <> "-" <> os
  templ = "dist-newstyle/build/%s/ghc-%s/clash-ghc-%s/x/%s/build/%s/" :: String

-- | Set GHC_PACKAGE_PATH for local Cabal install. Currently hardcoded for Unix;
-- override by setting @store_dir@ to point to local cabal installation.
setCabalPackagePaths :: IO ()
setCabalPackagePaths = do
  ch <- lookupEnv "store_dir"
  storeDir <- case ch of
    Just dir -> pure dir
    Nothing -> case os of
      "mingw32" -> pure "C:/cabal/store" -- default ghcup location
      _ ->  (<> "/.cabal/store") <$> getEnv "HOME"
  here <- getCurrentDirectory
  setEnv "GHC_PACKAGE_PATH" $
       storeDir <> "/ghc-" <> ghcVersion3 <> "/package.db"
    <> ":"
    <> here <> "/dist-newstyle/packagedb/ghc-" <> ghcVersion3
    <> ":"

-- | See 'compiledWith'
data RunWith
  = Stack
  | Cabal
  | Global
  deriving (Show, Eq)

-- | Detects Clash binary the testsuite should use (in order):
--
--     * If USE_GLOBAL_CLASH=1, use globally installed Clash
--     * If STACK_EXE is present, use Stack's Clash
--     * If dist-newstyle is present, use Cabal's Clash
--     * Use globally installed Clash
--
compiledWith :: RunWith
compiledWith = unsafePerformIO $ do
  clash_global <- lookupEnv "USE_GLOBAL_CLASH"
  stack_exe <- lookupEnv "STACK_EXE"
  distNewstyleExists <- doesDirectoryExist "dist-newstyle"

  pure $ case (clash_global, stack_exe, distNewstyleExists) of
    (Just "1", Just _, _   ) -> error "Can't use global clash with 'stack run'"
    (Just "1", _,      _   ) -> Global
    (_,        Just _, _   ) -> Stack
    (_,        _     , True) -> Cabal
    (_,        _     , _   ) -> Global
{-# NOINLINE compiledWith #-}

-- | Set environment variables that allow Clash to be executed by simply calling
-- 'clash' without extra arguments.
setClashEnvs :: HasCallStack => RunWith -> IO ()
setClashEnvs Global = setEnv "GHC_ENVIRONMENT" "-"
setClashEnvs Stack = pure ()
setClashEnvs Cabal = do
  binDirs <- mapM cabalClashBinDir ["clash", "clashi"]
  path <- getEnv "PATH"
  let seperator = case os of { "mingw32" -> ";"; _ -> ":" }
  setEnv "PATH" (intercalate seperator (binDirs <> [path]))
  setCabalPackagePaths

clashTestRoot
  :: [[TestName] -> TestTree]
  -> TestTree
clashTestRoot testTrees =
  clashTestGroup "." testTrees []

-- | Unit id of the private sublibrary @clash-testsuite:t3105-hidden@, which
-- Cabal registers as a hidden package. See T3105.
t3105UnitId :: String
t3105UnitId =
  $(maybe (fail "T3105.topEntity has no package") TH.lift
      (TH.namePackage 'T3105.topEntity))

-- | Extra environment variables for T3105. When run through Cabal, Clash picks
-- up the package environment file Cabal writes to the project root. That file
-- exposes all local components, including @t3105-hidden@, which would mask the
-- issue. We point @GHC_ENVIRONMENT@ at a copy that doesn't expose it.
mkT3105Env :: FilePath -> IO [(String, String)]
mkT3105Env tmpDir
  | compiledWith /= Cabal = pure []
  | otherwise = do
    root <- getCurrentDirectory
    envFiles <- filter isEnvFile <$> listDirectory root
    case envFiles of
      [envFile] -> do
        content <- readFile (root </> envFile)
        let newEnvFile = tmpDir </> envFile
        writeFile newEnvFile (unlines (mapMaybe (fixLine root) (lines content)))
        pure [("GHC_ENVIRONMENT", newEnvFile)]
      _ -> pure []
 where
  isEnvFile f =
    ".ghc.environment." `isPrefixOf` f && ("-" <> ghcVersion3) `isSuffixOf` f

  fixLine root l = case words l of
    ["package-id", unitId] | unitId == t3105UnitId -> Nothing
    -- Relative package databases are relative to the environment file
    ("package-db":_) -> Just ("package-db " <> (root </> drop 11 l))
    _ -> Just l

-- | `clashTestGroup` and `clashTestRoot` make sure that each test knows its
-- fully qualified test name at construction time. This is used to pass -i flags
-- to Clash as the test layout matches the layout in @shouldwork/@.
clashTestGroup
  :: TestName
  -> [[TestName] -> TestTree]
  -> ([TestName] -> TestTree)
clashTestGroup testName testTrees =
  \parentNames ->
    testGroup testName $
      zipWith ($) testTrees (repeat (testName : parentNames))

-- | Run the same test module more than once, e.g. with different Clash flags.
-- Unlike 'clashTestGroup', the name given here is only a test name: it does not
-- correspond to a directory, so the tests below it keep looking for their
-- module in the directory of the enclosing 'clashTestGroup'.
clashTestVariants
  :: TestName
  -> [[TestName] -> TestTree]
  -> ([TestName] -> TestTree)
clashTestVariants testName testTrees =
  \parentNames ->
    testGroup testName $
      zipWith ($) testTrees (repeat parentNames)

-- | Auto-retry failures caused by GHC bug #19421. See clash-compiler PR #2444.
workaroundMmapCrash :: TestTree -> TestTree
workaroundMmapCrash = flakyTestWithRetryAction retryAction retryPolicy
 where
  retryAction :: RetryStatus -> Result -> IO RetryAction
  retryAction _ result
    | "m32_allocator_init: Failed to map" `isInfixOf` show result = pure ConsultPolicy
    | otherwise = pure DontRetry

  retryPolicy :: RetryPolicyM IO
  retryPolicy = limitRetries 5

-- | Default timeout applied to each test, unless the user explicitly set one
-- with @--timeout@ or @TASTY_TIMEOUT@.
defaultTimeout :: Timeout -> Timeout
defaultTimeout NoTimeout = mkTimeout (5 * 60 * 1000000) -- 5 minutes
defaultTimeout userSet = userSet

runClashTest :: [(String, String)] -> IO ()
runClashTest t3105Env = defaultMain
  $ adjustOption defaultTimeout
  $ workaroundMmapCrash
  $ clashTestRoot
  [ clashTestGroup "examples"
    [ runTest "ALU" def{hdlSim=[]}
    , let _opts = def { hdlSim=[]
                      , hdlTargets=[VHDL]
                      , buildTargets=BuildSpecific ["blinker"]
                      }
       in runTest "Blinker" _opts
    , runTest "BlockRamTest" def{hdlSim=[]}
    , runTest "Calculator" def
    , runTest "CHIP8" def{hdlSim=[]}
    , runTest "CochleaPlus" def{hdlSim=[]}
    ,
      -- Vivado segfaults
      let _opts = def { clashFlags=["-fclash-component-prefix", "test"]
                      , buildTargets=BuildSpecific ["test_testBench"]
                      , hdlSim=hdlSim def \\ [Vivado]
                      }
       in runTest "FIR" _opts

    , runTest "Fifo" def{hdlSim=[]}
    , runTest "MAC" def
    , runTest "MatrixVect" def
    , runTest "Queens" def{hdlSim=[]}
    , runTest "Reducer" def{hdlSim=[]}
    , runTest "Sprockell" def{hdlSim=[]}
    , runTest "Windows" def{hdlSim=[]}
    , clashTestGroup "crc32"
        [ runTest "CRC32" def
        ]
    , clashTestGroup "i2c"
        [ let _opts = def { clashFlags=["-O2","-fclash-component-prefix","test"]
                        , buildTargets=BuildSpecific ["test_i2c"]
                        , hdlSim=[]
                        }
           in runTest "I2C" _opts
        ,
          -- TODO: this uses finish_and_return, with is Icarus Verilog only.
          -- see: https://github.com/clash-lang/clash-compiler/issues/2265
          let _opts = def { buildTargets = BuildSpecific ["system"]
                          , hdlTargets = [Verilog]
                          , hdlLoad = [IVerilog]
                          , hdlSim = [IVerilog]
                          , vvpStdoutNonEmptyFail = False
                          }
           in runTest "I2Ctest" _opts

        ]
    ]
  , clashTestGroup "tests"
    [ clashTestGroup "shouldfail"
      [ clashTestGroup "CommandLine"
        [ runTest "T3414" def{
            clashFlags=["fclash-clear"]
          , expectClashFail=Just (def, "is not a module name or a source file")
          }
        , -- 'T3105' lives in a hidden package. Clash should say so, instead of
          -- only reporting that it cannot find the module locally.
          runTest "T3105" def{
            hdlTargets=[VHDL]
          , clashEnv=t3105Env
          , expectClashFail=Just (def, "It is a member of the hidden package")
          }
        , runTest "T3105" def{
            hdlTargets=[VHDL]
          , clashEnv=t3105Env
          , expectClashFail=Just (def, "NOT:Tried to load it")
          }
        ]
      , clashTestGroup "LoadModules"
        [ -- GHC's source snippets are only shown if Clash reports GHC's errors
          -- as is.
          runTest "TypeError" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "6 | topEntity = ()")
          }
        , runTest "SyntaxError" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "1 | module SyntaxError here")
          }
        , runTest "Does.Not.Exist" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Could not find module")
          }
        , runTest "Does.Not.Exist" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "NOT:Tried to load it")
          }
        , runTest "DoesNotExist.hs" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Can't find DoesNotExist.hs")
          }
        , runTest "DoesNotExist.hs" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "NOT:Tried to load it")
          }
        , -- Plugins enabled in an OPTIONS_GHC pragma must run
          runTest "T3603" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Literal 3 is (potentially) out of bounds")
          }
        ]
      , clashTestGroup "BlackBox"
        [ runTest "WrongReference" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, Text.pack [I.i|
              Function WrongReference.myMultiply was annotated with an inline
              primitive for WrongReference.myMultiplyX. These names should be
              the same. |])
          }
        , runTest "WrongReference" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "WrongReference.hs:22:1: error:")
          }
        , -- Regression test for #2365: errors in a precompiled module must be
          -- reported as is. 'T2365' is compiled into the clash-testsuite
          -- library and has no source on the search path.
          runTest "T2365" def{
            hdlTargets=[VHDL]
          , clashFlags=["-package-id", testsuiteUnitId]
          , expectClashFail=Just (def, Text.pack [I.i|
              Function T2365.myId was annotated with an inline primitive for
              T2365.myIdX. These names should be the same. |])
          }
        , runTest "T2365" def{
            hdlTargets=[VHDL]
          , clashFlags=["-package-id", testsuiteUnitId]
          , expectClashFail=Just (def, "NOT:local sources")
          }
        , runTest "NamedSymbolsAndNumberedSymbols" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "~SYM[mySymbol] uses the same name as previously used in ~GENSYM")
          }
        , runTest "NamedSymbolsAndNumberedSymbols2" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "~GENSYM[mySymbol][1] would overwrite an earlier ~SYM[mySymbol]")
          }
        , runTest "T1945" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Template function for returned False")
          }
        ]
      , clashTestGroup "InvalidPrimitive"
        [ runTest "InvalidPrimitive" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "InvalidPrimitive.primitives")
          }
        ]
      , clashTestGroup "GADTs"
        [ runTest "T1311" def {
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, Text.pack [I.i|
            Can't translate data types with unconstrained existentials|])
          }
        ]
      , clashTestGroup "Issues"
        [ runTest "T3648_RecursionOtherConstructor" def{
            hdlTargets=[Verilog]
          , expectClashFail=Just (def, "Callgraph after normalization contains following recursive components:")
          }
        , runTest "T3649_RecursionImplicitParameter" def{
            hdlTargets=[Verilog]
          , expectClashFail=Just (def, "Callgraph after normalization contains following recursive components:")
          }
        ]
      , clashTestGroup "PrimitiveGuards"
        [ runTest "DontTranslate" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, Text.pack [I.i|
              Clash was forced to translate 'DontTranslate.primitive', but this
              value was marked with DontTranslate. Did you forget to include a
              blackbox for one of the constructs using this?
            |])
          }
        , runTest "HasBlackBox" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, Text.pack [I.i|
              No BlackBox definition for 'HasBlackBox.primitive' even though
              this value was annotated with 'HasBlackBox'.
            |])
          }
        ]
      , clashTestGroup "Signal"
        [ runTest "MAC" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Couldn't instantiate blackbox for Clash.Signal.Internal.register#")
          }
        ]
      , clashTestGroup "SimIO"
        [ runTest "CyclicVector" def{
            hdlTargets=[Verilog]
          , expectClashFail=Just (def, "Can't generate sequential HDL for variables that are defined in terms of")
          }
        , runTest "SelectRegister" def{
            hdlTargets=[Verilog]
          , expectClashFail=Just (def, "Can't select a register, or a value that contains one, at run time")
          }
        , runTest "SelectState" def{
            hdlTargets=[Verilog]
          , expectClashFail=Just (def, "Can't select a register, or a value that contains one, at run time")
          }
        , runTest "SelectSum" def{
            hdlTargets=[Verilog]
          , expectClashFail=Just (def, "Can't select a register, or a value that contains one, at run time")
          }
        ]
      , clashTestGroup "SynthesisAttributes"
        [ runTest "ProductInArgs" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Cannot use attribute annotations on product types of top entities")
          }
        , runTest "ProductInResult" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Cannot use attribute annotations on product types of top entities")
          }
        , runTest "ProductWithClock" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Cannot use attribute annotations on product types of top entities")
          }
        , runTest "ConflictingAttrTypes" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Synthesis attribute 'foo' was declared with conflicting types")
          }
        ]
      , clashTestGroup "Testbench"
        [ runTest "UnsafeOutputVerifier" def{
            expectClashFail=Just ( TestSpecificExitCode 0
                                 , "Clash.Explicit.Testbench.unsafeSimSynchronizer is not safely synthesizable!")
          }
        ]
      , clashTestGroup "TopEntity"
        [ runTest "FunctionArgument" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Clash cannot translate function arguments of top entities")
          }
        , runTest "T1033" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "PortProduct \"wrong\" []")
          }
        , runTest "T1063" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Saw a PortProduct in a Synthesize annotation")
          }
        ]
      , clashTestGroup "Verification"
        [ let n = 9 -- GHDL only has VERY basic PSL support
              _opts = def { hdlTargets=[VHDL]
                          , buildTargets=BuildSpecific ["fails" <> show i | i <- [(1::Int)..n]]
                          , hdlLoad=[GHDL]
                          , hdlSim=[GHDL]
                          , expectSimFail=Just (def, "psl assertion failed")
                          }
           in runTest "NonTemporalPSL" _opts
        , let n = 13
              _opts = def { hdlTargets=[SystemVerilog]
                          , buildTargets=BuildSpecific ["fails" <> show i | i <- [(1::Int)..n]]
                          -- Only QuestaSim supports simulating SVA/PSL, but ModelSim does check
                          -- for syntax errors.
                          , hdlLoad=[ModelSim]
                          , hdlSim=[]
                          }
           in runTest "NonTemporalPSL" _opts
        , let is = [(1::Int)..13] \\ [4, 6, 7, 8, 10, 11, 12] in
          runTest "NonTemporalSVA" def{
            hdlTargets=[SystemVerilog]
          , buildTargets=BuildSpecific ["fails" <> show i | i <- is]
          -- Only QuestaSim supports simulating SVA/PSL, but ModelSim does check
          -- for syntax errors.
          , hdlLoad=[ModelSim]
          , hdlSim=[]
          }
        , runTest "SymbiYosys" def{
            hdlTargets=[Verilog, SystemVerilog]
          , hdlLoad=[]
          , hdlSim=[]
          , verificationTool=Just SymbiYosys
          , expectVerificationFail=Just (def, "Unreached cover statement at topEntity: B")
          }
        ]
      , clashTestGroup "XException"
        [ runTest "IsX" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Clash was forced to translate 'Clash.XException.isX', but this value was marked with DontTranslate.")
          }
        ]
      , clashTestGroup "ZeroWidth"
        [ runTest "FailGracefully1" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Unexpected projection of zero-width type")
          }
        , runTest "FailGracefully2" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Unexpected projection of zero-width type")
          }
        , runTest "FailGracefully3" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (def, "Unexpected projection of zero-width type")
          }
        ]
      , runTest "LiftRecursiveGroup" def{
          hdlTargets=[VHDL]
        , expectClashFail=Just (def,"Callgraph after normalization contains following recursive components:")
        }
      , runTest "Poly" def{
          hdlTargets=[VHDL]
        , expectClashFail=Just (def, "Clash can only normalize monomorphic functions, but this is polymorphic:")
        }
      , runTest "Poly2" def{
          hdlTargets=[VHDL]
        , clashFlags=["-fclash-error-extra"]
        , expectClashFail=Just (def, "Even after applying type equality constraints it remained polymorphic:")
        }
      , runTest "RecursiveBoxed" def{
          hdlTargets=[VHDL]
        , expectClashFail=Just (def, " already inlined 20 times in: ")  -- (RecursiveBoxed\.)?topEntity
        }
      , runTest "RecursiveDatatype" def{
          hdlTargets=[VHDL]
        , expectClashFail=Just (def, "This binder has a non-representable return type and can't be normalized:")
        }
      , runTest "RecursiveSpecializations" def{
          hdlTargets=[VHDL]
        , expectClashFail=Just (def, "Callgraph after normalization contains following recursive components:")
        }
--        Disabled, due to it eating gigabytes of memory:
--      , runTest "RecursivePoly" def{
--          hdlTargets=[VHDL]
--        , expectClashFail=Just (def, "??")
--        }
      ]
    , clashTestGroup "shouldwork"
      [ clashTestGroup "AutoReg"
        [ outputTest "AutoReg" def
        , runTest "T1507" def{hdlSim=[]}
        , let _opts = def{hdlSim=[], hdlTargets=[VHDL]}
           in runTest "T1632" _opts
        , runTest "T3100" def{hdlSim=[]}
        ]
      , clashTestGroup "Basic"
        [ runTest "AES" def{hdlSim=[]}
        , runTest "BangData" def{hdlSim=[]}
        , runTest "CaseOfErr" def{hdlTargets=[VHDL],hdlSim=[]}
        , runTest "ConstantInDroppedBranch" def{hdlSim=[]}
        , runTest "Trace" def{hdlSim=[]}
        , runTest "DerivedEqNonRepresentable" def
        , runTest "DivMod" def{hdlSim=[]}
        , runTest "DivZero" def
        , runTest "LambdaDrop" def{hdlSim=[]}
        , runTest "LargeConstantArgument" def{hdlSim=[]}
        , runTest "IrrefError" def{hdlSim=[]}
        , outputTest "NameInlining" def
        , runTest "NameInstance" def{hdlSim=[]}
        , outputTest "NameInstance" def
        , outputTest "SetName" def{hdlTargets=[VHDL]}
        , outputTest "SimulationMagic2736" def{hdlTargets=[VHDL]}
        , runTest "PatError" def{hdlSim=[]}
        , runTest "ByteSwap32" def
        , runTest "CharTest" def
        , runTest "ClassOps" def
        , runTest "CountTrailingZeros" def
        , runTest "DeepseqX" def
        , runTest "LotOfStates" def
        , let _opts = def { buildTargets = BuildSpecific ["nameoverlap"]
                          , hdlSim = []
                          }
           in runTest "NameOverlap" _opts
        , runTest "MatchStringLiteral" def
        , runTest "NestedPrimitives" def{hdlSim=[]}
        , runTest "NestedPrimitives2" def{hdlSim=[]}
        , runTest "NORX" def
        , runTest "Parameters" def{hdlTargets=[VHDL]}
        , runTest "RecordSumOfProducts" def{hdlSim=[]}
        , runTest "RecursionRemovedByInlining" def
        , runTest "Replace" def
        , runTest "TestIndex" def{hdlSim=[]}
        , runTest "Time" def
        , runTest "Shift" def{hdlSim=[]}
        , runTest "SimOnly" def{hdlTargets=[VHDL],hdlSim=[]}
        , runTest "SimpleConstructor" def{hdlSim=[]}
        , runTest "SomeNatVal" def{
            hdlTargets=[VHDL]
          , hdlSim=[]
          , clashFlags=["-Werror=clash-unmatchable-constant"]
          }
        , runTest "TyEqConstraints" def{
            hdlSim=[]
          , buildTargets=BuildSpecific ["top1"]
          }
        , runTest "T1012" def{hdlSim=[]}
        , runTest "T1240" def{hdlSim=[]}
        , let _opts = def {hdlTargets = [VHDL], hdlSim = []}
           in runTest "T1297" _opts
        , runTest "T1254" def{hdlTargets=[VHDL,SystemVerilog],hdlSim=[]}
        , runTest "T1242" def{hdlSim=[]}
        , runTest "T1292" def{hdlTargets=[VHDL]}
        , let _opts = def { hdlTargets = [VHDL], hdlLoad = [], hdlSim=[] }
           in runTest "T1304" _opts
        , let _opts = def { hdlTargets=[VHDL]
                          , hdlSim=[]
                          , clashFlags=["-main-is", "plus"]
                          , buildTargets=BuildSpecific ["plus"]
                          }
           in runTest "T1305" _opts
        , let _opts = def {hdlTargets = [VHDL], hdlSim = []}
           in runTest "T1316" _opts
        , runTest "T1322" def{hdlTargets=[VHDL]}
        , let _opts = def {hdlTargets = [VHDL], hdlSim = []}
           in runTest "T1340" _opts
        , let _opts = def { hdlTargets = [VHDL], hdlSim = []}
           in runTest "T1354A" _opts
        , let _opts = def { hdlTargets = [VHDL], hdlSim = []}
           in runTest "T1354B" _opts
        , runTest "T1402" def{clashFlags=["-O"]}
        , runTest "T1402b" def{hdlTargets=[VHDL], hdlSim=[]}
        , runTest "T1556" def
        , runTest "T1591" def{hdlTargets=[VHDL], hdlSim=[]}
        , runTest "TagToEnum" def{hdlSim=[]}
        , runTest "CaseDataToTag" def
        , outputTest "CaseDataToTag" def{hdlTargets=[Verilog]}
        , runTest "TwoFunctions" def{hdlSim=[]}
        , runTest "XToError" def{hdlSim=[]}
        ]
      , clashTestGroup "BitVector"
        [ runTest "Box" def
        , runTest "BoxGrow" def
        , runTest "CLZ" def
        , runTest "MaybeUnpack" def
        , runTest "RePack" def{hdlSim=[]}
        , runTest "ReduceZero" def
        , runTest "ReduceOne" def
        , runTest "AppendZero" def
        , runTest "PopCountNoInteger"
            def{clashFlags=["-Werror=clash-dubious-primitive"]}
        , clashLibTest "SplitZeroWidth" def{hdlTargets=[Verilog]}
        , runTest "PackGHCNums" def
        , runTest "UnpackGHCNums" def
        , runTest "GenericBitPack" def{clashFlags=["-fconstraint-solver-iterations=15"]}
        , runTest "MaybeUnpackUndefined" def{hdlSim=[]}
        , runTest "UnpackUndefined" def{hdlSim=[]}
        ]
      , clashTestGroup "BlackBox"
        [ outputTest "TemplateFunction" def{hdlTargets=[VHDL]}
        , outputTest "BlackBoxFunction" def{hdlTargets=[VHDL]}
        , runTest "BlackBoxFunctionHO" def{hdlTargets=[VHDL]}
        , outputTest "ExternalPrimitive" def{hdlTargets=[VHDL]}
        , outputTest "ZeroWidth" def{hdlTargets=[VHDL]}
        , outputTest "MultiResult" def{hdlTargets=[VHDL]}
        , runTest "DSL" def
        , runTest "MultiResult" def
        , runTest "MultiResultPolymorphic" def
        , runTest "T919" def{hdlSim=[]}
        , runTest "T1524" def
        , runTest "T1786" def{
            hdlTargets=[VHDL]
          , buildTargets=BuildSpecific ["testEnableTB", "testBoolTB"]
          }
        , outputTest "LITrendering" def{hdlTargets=[Verilog]}
        , runTest "NegativeLiteralArguments" def{hdlTargets=[Verilog, SystemVerilog]}
        , runTest "T2117" def{
            clashFlags=["-fclash-aggressive-x-optimization-blackboxes"]
          , hdlTargets=[VHDL]
          , buildTargets=BuildSpecific [ "testBenchUndefBV"
                                       , "testBenchUndefTup"
                                       , "testBenchPartialDefTup"]}
        ]
      , clashTestGroup "BoxedFunctions"
        [ runTest "DeadRecursiveBoxed" def{hdlSim=[]}
        , runTest "MapWithClockTuple" def
        , runTest "OpaqueNewtypeOfFunction" def
        ]
      , clashTestGroup "CSignal"
        [ runTest "MAC" def{hdlSim=[]}
        , runTest "CBlockRamTest" def{hdlSim=[]}
        ]
      , clashTestGroup "Clashi"
        [ runTest "Counter" def{hdlSim=[], useClashi=True}
        ]
      , clashTestGroup "CustomReprs"
        [ clashTestGroup "RotateC"
          [ runTest "RotateC" def
          , runTest "ReprCompact" def
          , runTest "ReprCompactScrambled"   def
          , runTest "ReprLastBitConstructor" def
          , let _opts = def { hdlTargets = [VHDL, Verilog] }
             in runTest "ReprStrangeMasks" _opts
          , runTest "ReprWide" def
          , runTest "RotateCScrambled" def
          ]
        , clashTestGroup "RotateCNested"
          [ runTest "RotateCNested" def
          ]
        , clashTestGroup "Rotate"
          [ runTest "Rotate" def
          ]
        , clashTestGroup "Deriving"
          [ runTest "BitPackDerivation" def
          , runTest "MaybeUnpackDerivation" def{hdlTargets=[Verilog]}
          ]
        , clashTestGroup "Indexed"
          [ runTest "Indexed" def
          ]
        ]
      , clashTestGroup "CustomReprs"
        [ clashTestGroup "ZeroWidth"
          [ runTest "ZeroWidth" def{hdlSim=[]}
          ]
        , runTest "T694" def{hdlSim=[],hdlTargets=[VHDL]}
        ]
      , clashTestGroup "DEC"
        [ outputTest "ClockPerAlternative" def{hdlTargets=[Verilog]}
        , outputTest "PowerOfTwo" def{hdlTargets=[Verilog]}
        , outputTest "RecursiveLetOnce" def{hdlTargets=[Verilog]}
        , outputTest "SharedName" def{hdlTargets=[Verilog]}
        , outputTest "SubjectOutsideMap" def{hdlTargets=[Verilog]}
        , outputTest "WordAndSizedInt" def{hdlTargets=[Verilog]}
        ]
      , clashTestGroup "DDR"
        [
          -- Since the `XilinxDDR` test is more comprehensive than these tests,
          -- we skip these tests for Vivado and only run `XilinxDDR`.
          let _opts = def{ buildTargets = BuildSpecific [ "testBenchGA"
                                                        , "testBenchGS"
                                                        , "testBenchUA"
                                                        , "testBenchUS"
                                                        ]
                         , hdlLoad = hdlLoad def \\ [Vivado]
                         , hdlSim = hdlSim def \\ [Vivado]
                         }
          in runTest "DDRin" _opts

          -- XXX: `ddrOut` contains a number of (implicit) parallel, coinciding
          --      processes. Execution for these processes is left undefined in
          --      the Verilog spec, nor is there a mechanism to get consistent
          --      behavior (like in VHDL). Therefore, simulators are free to pick
          --      any execution order they'd like. ModelSim and Verilator pick
          --      differently, so when a test works in one, it doesn't in the
          --      other. As a quick "fix" we disable Verilator, though we might
          --      consider rewriting the test such that it doesn't depend or
          --      accounts for the raciness.
          --
          -- Since the `XilinxDDR` test is more comprehensive than these tests,
          -- we skip these tests for Vivado and only run `XilinxDDR`.
        , let _opts = def{ buildTargets = BuildSpecific [ "testBenchUA"
                                                        , "testBenchUS"
                                                        , "testBenchGA"
                                                        , "testBenchGS"
                                                        ]
                         , hdlLoad = hdlLoad def \\ [Vivado, Verilator]
                         , hdlSim = hdlSim def \\ [Vivado, Verilator]
                         }
          in runTest "DDRout" _opts
        , let _opts = def{ buildTargets = BuildSpecific ["testBenchAll"]
                         , hdlLoad = [Vivado]
                         , hdlSim = [Vivado]
                         , clashFlags=["-fclash-hdlsyn", "Vivado"]
                         }
          in runTest "XilinxDDR" _opts
        ]
      , clashTestGroup "DSignal"
        [ runTest "DelayedFold" def
        , runTest "DelayI" def
        , runTest "DelayN" def
        ]
      , clashTestGroup "Evaluator"
        [ runTest "EmptyCaseFreeTyVars" def{hdlTargets=[Verilog], hdlSim=[]}
        , runTest "FreeVarHeapBinding" def{hdlTargets=[Verilog], hdlSim=[]}
        , runTest "SplitAtFoldFreeTyVars" def{hdlTargets=[Verilog], hdlSim=[]}
        ]
      , clashTestGroup "Feedback"
        [ runTest "Fib" def
        , runTest "MutuallyRecursive" def
        ]
      , clashTestGroup "Fixed"
        [ runTest "Mixer" def
        , runTest "SFixedTest" def
        , runTest "SatWrap" def{hdlSim=[]}
        , runTest "ZeroInt" def
        ]
      , clashTestGroup "Floating"
        [ runTest "FloatPack" def{hdlSim=[], clashFlags=["-fclash-float-support"]}
        , runTest "FloatConstFolding" def{clashFlags=["-fclash-float-support"]}
        , runTest "T1803" def{clashFlags=["-fclash-float-support"]}
        ]
      , clashTestGroup "GADTs"
        [ runTest "Constrained" def
        , runTest "Head" def
        , runTest "HeadM" def
        , runTest "MonomorphicTopEntity" def
        , runTest "Record" def
        , runTest "SolvedTypeIndex" def
        , runTest "Tail" def
        , runTest "TailM" def
        , runTest "TailOfTail" def
        , runTest "T1310" def{hdlSim=[]}
        , runTest "T1536" def{hdlSim=[]}
        ]
      , clashTestGroup "HOPrim"
        [ runTest "HOIdx" def
        , runTest "HOImap" def
        , runTest "Map" def
        , runTest "Map2" def
        , runTest "TestMap" def
        , runTest "Transpose" def
        , runTest "VecFun" def
        , runTest "Constructors" def
        , runTest "CustomProductConstructor" def
      ]
      , clashTestGroup "Issues" $
        [ runTest "T359" def{hdlSim=[]}
        , clashLibTest "T508" def
        , let _opts = def { hdlSim = [], hdlTargets = [Verilog] }
           in runTest "T1187" _opts
        , clashLibTest "T1388" def{hdlTargets=[VHDL]}
        , outputTest "T1171" def
        , clashLibTest "T1439" def{hdlTargets=[VHDL]}
        , runTest "T1477" def{hdlSim=[]}
        , runTest "T1534" def{hdlSim = [], hdlLoad = []}
        , runTest "T1506A" def{hdlSim=[], clashFlags=["-fclash-aggressive-x-optimization-blackboxes"]}
        , outputTest "T1506B" def
            { clashFlags=["-fclash-aggressive-x-optimization-blackboxes"]
            , ghcFlags=["-itests/shouldwork/Issues"]
            }
        , runTest "T1615" def{hdlSim=[], hdlTargets=[Verilog]}
        , runTest "T1663" def{hdlTargets=[VHDL], hdlSim=[]}
        , runTest "T1669_DEC" def{hdlTargets=[VHDL]}
        , runTest "T1715" def
        , runTest "T1721" def{hdlSim=[]}
        , runTest "T1606A" def{hdlSim=[]}
        , runTest "T1606B" def{hdlSim=[]}
        , runTest "T1742" def{hdlSim=[], buildTargets=BuildSpecific ["shell"]}
        , runTest "T1756" def{hdlSim=[]}
        , outputTest "T431" def{hdlTargets=[VHDL]}
        , clashLibTest "T779" def{hdlTargets=[Verilog]}
        , outputTest "T1881" def{hdlSim=[]}
        , runTest "T1921" def{hdlTargets=[Verilog], hdlSim=[]}
        , runTest "T1933" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (NoTestExitCode, "NOT:WARNING")
          }
        , outputTest "T1996" def{hdlTargets=[VHDL]}
        , runTest "T2040" def{hdlTargets=[VHDL],clashFlags=["-fclash-compile-ultra"]}
        -- TODO I wanted to call this T2046A since there are multiple tests
        -- for T2046. However, doing so completely breaks HDL loading because
        -- it completely ignores the BuildSpecific...
        , runTest "T2046" def
            { hdlSim=[]
            , clashFlags=["-Werror"]
            , buildTargets=BuildSpecific["top_bit", "top_bitvector", "top_index", "top_signed", "top_unsigned"]
            }
        , runTest "T2046B" def{clashFlags=["-Werror"]}
        , runTest "T2046C" def{hdlSim=[],clashFlags=["-Werror"]}
        , runTest "T2097" def{hdlSim=[]}
        , runTest "T2154" def{hdlTargets=[VHDL], hdlSim=[]}
        , runTest "T2220_toEnumOOB" def{hdlTargets=[VHDL]}
        , runTest "T2272" def{hdlTargets=[VHDL], hdlSim=[]}
        , outputTest "T2334" def{hdlTargets=[VHDL]}
        , outputTest "T2325" def{hdlTargets=[VHDL]}
        , outputTest "T2325f" def{hdlTargets=[VHDL]}
        , runTest "T2342A" def{hdlSim=[]}
        , runTest "T2342B" def{hdlSim=[]}
        , runTest "T2360" def{hdlSim=[],clashFlags=["-fclash-force-undefined=0"]}
        , outputTest "T2502" def{hdlTargets=[VHDL]}
        , outputTest "T2508" def{hdlTargets=[VHDL]}
          -- Promotes the "primitive isn't marked OPAQUE" warning to an error,
          -- so the test does not depend on how warnings are formatted.
        , runTest "T2510" def{
            hdlTargets=[VHDL]
          , hdlSim=[]
          , clashFlags=["-Werror=clash-primitive-definition"]
          , expectClashFail=Just (def, "primitive T2510.bb isn't marked OPAQUE.")
          }
        , outputTest "T2510" def{hdlTargets=[VHDL], clashFlags=["-DNOINLINE=OPAQUE"]}
        , outputTest "T2542" def{hdlTargets=[VHDL]}
        , runTest "T2593" def{hdlSim=[]}
        , runTest "T2623CaseConFVs" def{hdlLoad=[],hdlSim=[],hdlTargets=[VHDL]}
        , runTest "T2628" def{hdlTargets=[VHDL], buildTargets=BuildSpecific ["TACacheServerStep"], hdlSim=[]}
        , runTest "T2724" def
        , runTest "T2724B" def
        , runTest "T2729" def
        , runTest "T2770" def{hdlLoad=[],hdlSim=[],hdlTargets=[VHDL]}
        , runTest "T2831" def{hdlLoad=[],hdlSim=[],hdlTargets=[VHDL]}
        , runTest "T2839" def{hdlLoad=[],hdlSim=[],hdlTargets=[VHDL]}
        , runTest "T2845" def{hdlSim=[],hdlTargets=[Verilog]}
        , runTest "T2904" def
        , runTest "T2966" def{hdlSim=[],hdlTargets=[Verilog]}
        , runTest "T2988" def{hdlSim=[]}
        , outputTest "T3008" def{hdlSim=[]}
        , outputTest "T3011" def{hdlSim=[]}
        , let _opts = def { hdlTargets = [VHDL], hdlLoad = [], hdlSim = []}
           in runTest "T3021" _opts
        , runTest "T3041" def{hdlSim=[], hdlLoad=[]}
        , runTest "T3044_Rec_NonRec_confusion" def{hdlSim=[]}
        , let _opts = def { hdlTargets = [VHDL], hdlLoad = [], hdlSim = []}
           in runTest "T3066" _opts
        , let _opts = def { hdlTargets = [VHDL], hdlLoad = [], hdlSim = []}
           in runTest "T3084" _opts
        , -- The top entity and its blackbox function live in a hidden package,
          -- exposed with -package-id.
          runTest "T3105" def
            { hdlSim=[]
            , hdlLoad=[]
            , clashFlags=["-package-id", t3105UnitId]
            , clashEnv=t3105Env
            }
        , runTest "T3141" def{hdlSim=[], hdlLoad=[], clashFlags=["-itests/shouldwork/Issues/T3141", "-itests/shouldwork/Issues/T3141"]}
        , runTest "T3142" def{hdlSim=[], hdlLoad=[], clashFlags=["-itests/shouldwork/Issues/T3141", "-itests/shouldwork/Issues/T3141/."]}
        , outputTest "T3147" def{hdlTargets=[Verilog], hdlSim=[]}
        , clashLibTest "T3157_IntegerNaturalInternals" def{hdlTargets=[Verilog]}
        , runTest "T3159" def{hdlSim=[], hdlLoad=[] }
        , runTest "T3185" def
        , runTest "T3204" def{hdlSim=[], hdlLoad=[], hdlTargets=[Verilog]}
        , runTest "T3218" def{hdlTargets=[VHDL], hdlSim=[]}
        , outputTest "T3232" def{hdlTargets=[Verilog], hdlSim=[]}
        , outputTest "T3224" def{hdlTargets=[VHDL], hdlSim=[], hdlLoad=[]}
        , outputTest "T3515_top_level_float" def{hdlTargets=[Verilog], hdlSim=[], hdlLoad=[]}
        , runTest "T3234" def
            { hdlTargets=[Verilog]
            , hdlLoad=[IVerilog]
            , hdlSim=[IVerilog]
            }
        , runTest "T3290" def{hdlSim=[], hdlLoad=[]}
        , runTest "T3291" def{hdlTargets=[Verilog]}
        , runTest "T3311" def{hdlSim=[]}
        , runTest "T3308" def
        , runTest "T3308b" def
        , runTest "T3348" def{hdlTargets=[Verilog], hdlSim=[]}
        , outputTest "T3359" def{hdlTargets=[SystemVerilog], hdlSim=[]}
        , runTest "T3407_deadCode_after_appProp" def{hdlTargets=[Verilog], hdlSim=[]}
        , runTest "T3439" def{hdlSim=[]}
        , runTest "T3461" def{hdlTargets=[VHDL], hdlSim=[], hdlLoad=[]}
        , runTest "T3460_void_projection" def
        , outputTest "T3517_inlineCleanup_oneAlt" def{hdlTargets=[Verilog], hdlSim=[]}
        , outputTest "T3056" def{hdlTargets=[Verilog]}
        , outputTest "T3516_isConstant_WorkInfo" def{hdlTargets=[Verilog]}
        , runTest "T3495_iterateI_arg_type" def{hdlTargets=[Verilog]}
        , runTest "T3521_nonrep_function_result" def{
            hdlTargets=[Verilog]
          , hdlSim=[]
          , expectClashFail=Just (def, "This binder has a non-representable return type and can't be normalized")
          }
        , runTest "T3477_readback_sharing" def
        , runTest "T3587" def{hdlSim=[]}
        , runTest "T3587b" def{hdlSim=[]}
        , runTest "T3612" def
        , runTest "T3613" def
        , runTest "T3613b" def
        , runTest "T3613c" def
        , outputTest "T3617_OppositeOrder" def{hdlTargets=[Verilog]}
        , runTest "T3622_IntegerBit" def
        , runTest "T3623_IndexExpression" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "T3624_OperationInWiderExpression" def
        , runTest "T3625_SignedMinBoundLiteral" def
        , runTest "T3626_NegateNegativeLiteral" def
        , runTest "T3627_ExpWidth" def
        , runTest "T3628_ResizeToSigned1" def
        , runTest "T3629_ReplaceDuplicatedValue" def
        , outputTest "T3629_ReplaceDuplicatedValue" def{hdlTargets=[Verilog]}
        , runTest "T3630_EqZeroWidthElements" def
        , runTest "T3631_IndexWithIndex1" def
        , runTest "T3632_NestedMapFreeVariables" def
        , runTest "T3633ReplaceSensitivityList" def{hdlTargets=[VHDL]}
        , runTest "T3634_NaturalComparison" def
        , runTest "T3635_SignedWithUnsignedOperand" def
        , runTest "T3635_SignedWithUnsignedOperand" def
            { hdlTargets=[Verilog, SystemVerilog]
            , clashFlags=["-fclash-force-undefined1"]
            }
        , runTest "T3636_EvaluatorShadowedLet" def
        , runTest "T3637_WorkInCaseAlternatives" def
        , outputTest "T3637_WorkInCaseAlternatives" def{hdlTargets=[Verilog]}
        , runTest "T3638_PrimitiveAsArgument" def
        , outputTest "T3638_PrimitiveAsArgument" def{hdlTargets=[Verilog]}
        , outputTest "T3640_HiddenStateRegister" def{hdlTargets=[Verilog], hdlSim=[]}
        , outputTest "T3640_HiddenStateRegisterChain" def{hdlTargets=[Verilog], hdlSim=[]}
        , outputTest "T3640_HiddenStateRegisterRankN" def{hdlTargets=[Verilog], hdlSim=[]}
        , runTest "T3641_ConstantChain" def{hdlSim=[]}
        , runTest "T3642_UnusedUndefinedArgument" def
        , runTest "T3643_CaseWithoutMatch" def
        , runTest "T3644_StrictNumberLiteral" def
        , runTest "T3645_VScanToNil" def
        , runTest "T3646_VSelectLast" def
        , runTest "T3647_ManyDefinedConstantSubject" def
            { clashFlags=["-fclash-aggressive-x-optimization"] }
        , runTest "T3650_PackUndefinedCall" def
        , outputTest "T3651_AnnotateRegSpecialize" def{hdlTargets=[Verilog]}
        , runTest "T3652_AnnotatedDataType" def
        , runTest "T3653_SumTypePort" def
        , outputTest "T3654_SharedWithTopEntity" def{hdlTargets=[Verilog]}
        , runTest "T3655_RecordFieldInFunctionArgument" def
        ] <>
        if compiledWith == Cabal then
          -- This tests fails without environment files present, which are only
          -- generated by Cabal. It complains it is trying to import "BasicTypes"
          -- which is a member of the hidden package 'ghc'. Passing
          -- '-package ghc' doesn't seem to help though. TODO: Investigate.
          [clashLibTest "T1568" def]
        else
          []
      , clashTestGroup "LoadModules"
        [ runTest "T1796" def{hdlSim=[]}
          -- Clash should not set '-dynamic-too' if '-dynamic' is already set
        , runTest "T3354" def
            { hdlTargets=[VHDL]
            , clashFlags=["-dynamic"]
            , expectClashFail=Just (TestSpecificExitCode 0, "NOT:-dynamic-too")
            }
        ]
      , clashTestGroup "Naming"
        [ runTest "T967a" def{hdlSim=[]}
        , runTest "T967b" def{hdlSim=[]}
        , runTest "T967c" def{hdlSim=[]}
        , clashLibTest "T1041" def
        , clashLibTest "NameHint" def{hdlTargets=[VHDL,Verilog]}
        , runTest "DerivedNames" def{hdlSim=[]}
        , outputTest "DerivedNames" def
        , runTest "StructFieldNames" def{hdlTargets=[SystemVerilog], hdlSim=[]}
        , outputTest "StructFieldNames" def{hdlTargets=[SystemVerilog]}
        , runTest "ConstructorComments" def{hdlSim=[]}
        , outputTest "ConstructorComments" def
        , runTest "LongComponentNames" def{hdlSim=[]}
        , outputTest "SpecializeLetPortNames" def{hdlTargets=[Verilog]}
        , outputTest "PrefixNameCaseOfCase" def{hdlTargets=[Verilog]}
        ]
      , clashTestGroup "Netlist"
          [ clashLibTest "Identity" def
          , clashLibTest "NoDeDup" def{hdlTargets=[VHDL]}
          , clashLibTest "T1766" def
          , clashLibTest "T1935" def
          , outputTest "HDLContainsLoc" def{hdlSim=[], clashFlags=["-g"]}
          , outputTest "HDLNotContainsLoc" def{hdlSim=[]}
          , runTest "ClockInTuple" def
          , outputTest "SeparatedProduct" def{hdlTargets=[Verilog], clashFlags=["-O0"]}
          ]
      , clashTestGroup "Numbers"
        [ runTest "BigConstantBits" def
        , runTest "BigConstantCompare" def
        , runTest "BitInteger" def
        , runTest "BitReverse" def
        , runTest "BitsTB" def { buildTargets = BuildSpecific [ "bitsTB1"
                                                              , "bitsTB2"
                                                              , "bitsTB3"
                                                              ]}
        , runTest "BitwiseNatural" def
        ,
          -- vivado segfaults
          runTest "Bounds" def { hdlSim=hdlSim def \\ [Vivado] }

        , runTest "DivideByZero" def
        , runTest "ExtendingNumZero" def{
            buildTargets=BuildSpecific
              [ "testBenchBitVector", "testBenchSigned", "testBenchUnsigned"
              , "testBenchIndex", "testBenchBothZero"
              ]
          }
        , let _opts = def { clashFlags=["-fconstraint-solver-iterations=15"] }
           in runTest "ExpWithGhcCF" _opts
        , let _opts = def { clashFlags=["-fconstraint-solver-iterations=15"] }
           in runTest "ExpWithClashCF" _opts
        , outputTest "ExpWithClashCF" def{ghcFlags=["-itests/shouldwork/Numbers"]}
        , let _opts = def { hdlTargets = [VHDL], hdlSim = [] }
           in runTest "HalfAsBlackboxArg" _opts
        ,
          -- see https://github.com/clash-lang/clash-compiler/issues/2262,
          -- Vivado's mod misbehaves on negative dividend
          runTest "IntegralTB" def{hdlSim=hdlSim def \\ [Vivado]}

        , runTest "NumConstantFoldingTB_1" def{clashFlags=["-itests/shouldwork/Numbers"]}
        , outputTest "NumConstantFolding_1" def
            { clashFlags=["-fconstraint-solver-iterations=15"]
            , ghcFlags=["-itests/shouldwork/Numbers"]
            }
        , let _opts = def { clashFlags=["-itests/shouldwork/Numbers"]
                          , hdlLoad = hdlLoad def \\ [Verilator]
                          , hdlSim = hdlSim def \\ [Verilator]
                          }
          in runTest "NumConstantFoldingTB_2" _opts
        , outputTest "NumConstantFolding_2" def
            { clashFlags=["-fconstraint-solver-iterations=15"]
            , ghcFlags=["-itests/shouldwork/Numbers"]
            }
        , outputTest "LogBaseOutOfDomain"
            def{hdlTargets=[Verilog], clashFlags=["-Werror=clash-non-synthesizable"]}
        , runTest "Naturals" def
        , runTest "NaturalToInteger" def{hdlSim=[]}
        , runTest "NegativeLits" def
        , runTest "Resize" def
        , runTest "Resize2" def
        , runTest "Resize3" def
        , runTest "SatMult" def{hdlSim=[]}
        , runTest "ShiftRotate" def
        , runTest "ShiftRotateNegative" def{hdlTargets=[VHDL]}
        , runTest "SignedProjectionTB" def
        , runTest "SignedZero" def
        , runTest "SignedZeroConstants" def
        , runTest "Signum" def
        ,
          -- vivado segfaults
          runTest "Strict" def{hdlSim=hdlSim def \\ [Vivado]}

        , runTest "T1019" def{hdlSim=[]}
        , runTest "T1351" def
        , runTest "T2149" def
        , runTest "T2995_Index_truncateB" def
        , runTest "T3573_integerToNatural" def
        , runTest "T3572_integerToNaturalClamp" def
          -- VHDL only matches 'X' against a '-' and Verilator has no X, so only
          -- four-state Verilog simulators can check the undefined result.
        , runTest "T3572_integerToNaturalThrow" def{ hdlTargets=[Verilog, SystemVerilog]
                                                   , hdlSim=[IVerilog, ModelSim] }
        , outputTest "UndefinedConstantFolding" def{ghcFlags=["-itests/shouldwork/Numbers"]}
        , runTest "UnsignedZero" def
        ]
      , clashTestGroup "Polymorphism"
        [ runTest "ExistentialBoxed" def{hdlSim=[]}
        , runTest "FunctionInstances" def
        , runTest "GADTExistential" def{hdlSim=[]}
        , runTest "LocalPoly" def{hdlSim=[]}
        , runTest "UnaryClass" def{hdlSim=[]}
        ]
      , clashTestGroup "PrimitiveGuards"
        [ runTest "WarnAlways" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (NoTestExitCode, "You shouldn't use 'primitive'!")
          }
        , runTest "MultipleGuards" def{
            hdlTargets=[VHDL]
          , expectClashFail=Just (NoTestExitCode, "You should know that ...")
          }
        ]
      , clashTestGroup "PrimitiveReductions"
        [ runTest "Lambda" def
        , runTest "RearrangeConstant" def
        , runTest "ReplaceInt" def
        ]
      , clashTestGroup "RTree"
        [ runTest "TZip" def{hdlSim=[]}
        , runTest "TFold" def{hdlSim=[]}
        , runTest "TRepeat" def
        , runTest "TRepeat2" def
        , runTest "TreeOfFunctions" def
        ]
      , clashTestGroup "Shadowing"
        [ runTest "T990" def
        ]
      , clashTestGroup "Signal"
        [ runTest "AlwaysHigh" def{hdlSim=[]}
        , runTest "BangPatterns" def
        ,
          -- TODO: we do not support memory files in Vivado
          --
          -- see: https://github.com/clash-lang/clash-compiler/issues/2269
          runTest "BlockRamFile" def{hdlSim=hdlSim def \\ [Vivado]}

        , runTest "BlockRam0" def
        , runTest "BlockRam1" def
        , clashTestGroup "BlockRam"
          [ runTest "Blob" def
          ]
        , runTest "AndEnable" def
        , runTest "ClockInTuple" def{hdlTargets=[VHDL]}
        , outputTest "ClockInTuple" def{hdlTargets=[Verilog]}
        , outputTest "ClocksResetSynchronizer" def{hdlTargets=[Verilog]}
        , runTest "Ram" def
        , clashTestGroup "Ram"
          [ runTest "RMultiTop" def
          , let _opts = def{ buildTargets=BuildSpecific [ "testBench35"
                                                        , "testBench53"]}
            in runTest "RWMultiTop" _opts
          ]
        , runTest "HoldResetAsync" def
        , runTest "HoldResetSync" def
        , runTest "ResetGen" def
        ,
          -- TODO: we do not support memory files in Vivado
          --
          -- see: https://github.com/clash-lang/clash-compiler/issues/2269
          runTest "RomFile" def{hdlSim=hdlSim def \\ [Vivado]}

        , outputTest "BlockRamLazy" def
        , runTest "BlockRamTest" def{hdlSim=[]}
        , runTest "Compression" def
        , runTest "DelayedReset" def
        , let _opts = def{ -- Vivado segfaults
                           hdlLoad=hdlLoad def \\ [Verilator, Vivado]
                         , hdlSim=hdlSim def \\ [Verilator, Vivado]
                         , buildTargets=BuildSpecific [ "testBenchAB"
                                                      , "testBenchBC"]
                         }
          in runTest "DualBlockRam" _opts
        , let _opts = def { buildTargets=BuildSpecific ["example"]
                          , hdlSim=[]
                          }
           in runTest "NoCPR" _opts
        , runTest "DynamicClocks" def
            { hdlTargets = [VHDL]
              -- Vivado often fails with "Iteration limit reached"
            , hdlLoad = hdlLoad def \\ [Verilator, Vivado]
            , hdlSim = hdlSim def \\ [Verilator, Vivado]
            , clashFlags = ["-fclash-timescale-precision", "1fs"]
            }
        , runTest "DynamicClocks" def
            { hdlTargets = [Verilog, SystemVerilog]
            , hdlLoad = hdlLoad def \\ [Verilator]
            , hdlSim = hdlSim def \\ [Verilator]
            , clashFlags = ["-fclash-timescale-precision", "1fs"]
            }
        , runTest "Oversample" def
            { hdlTargets = [VHDL]
              -- Vivado fails "exceptional condition"
            , hdlLoad = hdlLoad def \\ [Vivado]
            , hdlSim = hdlSim def \\ [Vivado]
            }
        , runTest "Oversample" def
            { hdlTargets = [Verilog, SystemVerilog] }
        , runTest "RegisterAR" def
        , runTest "RegisterSR" def
        , runTest "RegisterAE" def
        , runTest "RegisterSE" def
        , let _opts = def{ buildTargets=BuildSpecific [ "testBenchAsync"
                                                      , "testBenchSync"]}
          in runTest "ResetSynchronizer" _opts
        , runTest "ResetLow" def
        , runTest "Rom" def
        , runTest "RomNegative" def
        , clashTestGroup "ROM"
          [ runTest "Async" def
          , runTest "AsyncBlob" def
          , runTest "Blob" def
          ,
            -- TODO: When issue #2039 is fixed, it should be possible to drop
            -- compile-ultra.
            -- TODO: Vivado is disabled because it gives different results, see
            -- https://github.com/clash-lang/clash-compiler/issues/2268
            let _opts = def { clashFlags=["-fclash-compile-ultra"]
                            , hdlSim=hdlSim def \\ [Vivado]
                            }
            in runTest "BlobVec" _opts
          ]
        , runTest "SigP" def{hdlSim=[]}
        , outputTest "T1102A" def{hdlTargets=[VHDL]}
        , outputTest "T1102B" def{hdlTargets=[VHDL]}
        , runTest "T2069" def
        , runTest "T3432" def{hdlTargets=[Verilog], hdlSim=[]}
        , runTest "T3434" def
        , clashTestGroup "BiSignal"
          [ runTest "Counter" def
          , runTest "CounterHalfTuple" def
          , runTest "CounterHalfTupleRev" def
          , outputTest "T2472" def{hdlTargets=[VHDL]}
          ]
        , runTest "T1007" def{hdlSim=[]}
        ]
      , clashTestGroup "SimIO"
        [ let _opts = def { hdlTargets=[Verilog]
                          , vvpStdoutNonEmptyFail=False
                          , buildTargets=BuildSpecific ["topEntity"]
                          , hdlLoad = [IVerilog]
                          , hdlSim = [IVerilog]
                          }
           in runTest "Test00" _opts
        , runTest "HelperCalledTwice" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "NestedState" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "RegsInTuple" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "RegsInRecord" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "Fmap" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "PatternVariable" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "TupleArgument" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "CaseArgument" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "CaseResult" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "EtaReducedContinuation" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "ZeroWidthInput" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "PutChar" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        , runTest "DebugInfo" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog], clashFlags=["-g"]}
        , runTest "CustomRepr" def{hdlTargets=[Verilog, SystemVerilog], hdlSim=[IVerilog]}
        ]
      , clashTestGroup "SynthesisAttributes"
        [ outputTest "Annotate" def{hdlTargets=[VHDL]}
        , outputTest "AnnotateReg" def
        , outputTest "InstDeclAnnotations" def
        , outputTest "MultipleAnnotations" def
        , outputTest "Product" def
        , outputTest "Simple" def
        , outputTest "T1771" def
        , runTest "Product" def
        , outputTest "T3024" def{hdlTargets=[VHDL], hdlLoad = [], hdlSim = []}
        , outputTest "T3583" def{hdlSim=[]}
        , runTest "RecordField" def
        ]
      , clashTestGroup "Testbench"
        [ runTest "TB" def{clashFlags=["-fclash-inline-limit=0"]}
        , runTest "SyncTB" def
        ]
      , clashTestGroup "Types"
        [ runTest "TypeFamilyReduction" def{hdlSim=[]}
        , runTest "PolykindedDataFamily" def
        , runTest "NatExp" def{hdlSim=[]}
        , runTest "ZeroWidthNewtypeField" def
        ]
      , clashTestGroup "TopEntity"
        -- VHDL tests disabled for now: I can't figure out how to generate a static name whilst retaining the ability to actually test..
        [ outputTest "PortGeneration" def
        , outputTest "PortNamesWithSingletonVector" def{hdlTargets=[Verilog]}
        , runTest "TopEntHOArg" def{buildTargets=BuildSpecific ["f"], hdlSim=[]}
        , runTest "MapTopEntityLambda" def
        , runTest "MapTopEntityTypeEquality" def
        , runTest "T701" def {hdlSim=[]}
        , runTest "T1033" def {hdlSim=[],buildTargets=BuildSpecific ["top"]}
        , outputTest "T1033" def
        , outputTest "T1072" def
        , outputTest "T1074" def
        , outputTest "Multiple" def
            { hdlTargets = [SystemVerilog]
            , clashFlags = ["-main-is", "topEntity1"]
            }
        , outputTest "Multiple" def
            { hdlTargets = [VHDL]
            , clashFlags = ["-main-is", "topEntity3"]
            }
        , -- Regression test for #3297: with -main-is, a magically named
          -- 'testBench' living outside 'topEntity's closure must not be pruned
          -- before it is loaded. 'T3297a' is compiled into the clash-testsuite
          -- library, so (with no source on the search path) Clash loads it from
          -- its external interface file, exercising the pruning in
          -- 'loadExternalModule'. Gen-only: we only need loading to succeed.
          runTest "T3297a" def
            { hdlSim = []
            , hdlLoad = []
            , clashFlags = ["-package-id", testsuiteUnitId, "-main-is", "topEntity"]
            }
        , runTest "T1139" def{hdlSim=[]}
        , runTest "ZeroWidthPorts" def{hdlSim=[]}
        , runTest "GeneratedPortNames" def{hdlSim=[], buildTargets=BuildSpecific ["top"]}
        , runTest "UnnamedPorts" def{hdlSim=[], buildTargets=BuildSpecific ["top"]}
        , outputTest "UnnamedPorts" def{hdlTargets=[Verilog]}
        , let _opts = def { hdlTargets=[Verilog]
                          , buildTargets=BuildSpecific ["PortNames_testBench"]
                          }
           in runTest "PortNames" _opts
        , outputTest "PortNames" def{hdlTargets=[Verilog]}
        , let _opts = def { hdlTargets=[Verilog]
                          , buildTargets=BuildSpecific ["PortProducts_testBench"]
                          }
           in runTest "PortProducts" _opts
        , outputTest "PortProducts" def{hdlTargets=[Verilog]}
        , let _opts = def { hdlTargets=[Verilog]
                          , buildTargets=BuildSpecific ["PortProductsSum_testBench"]
                          }
           in runTest "PortProductsSum" _opts
        , outputTest "PortProductsSum" def{hdlTargets=[Verilog]}
        , let _opts = def { hdlTargets=[Verilog]
                          , buildTargets=BuildSpecific ["PortNamesWithUnit_testBench"]
                          }
           in runTest "PortNamesWithUnit" _opts
        , outputTest "PortNamesWithUnit" def{hdlTargets=[Verilog]}
        , let _opts = def { hdlTargets=[Verilog]
                          , buildTargets=BuildSpecific ["PortNamesWithVector_testBench"]
                          }
           in runTest "PortNamesWithVector" _opts
        , outputTest "PortNamesWithVector" def{hdlTargets=[Verilog]}
        , let _opts = def { hdlTargets=[Verilog]
                          , buildTargets=BuildSpecific ["PortNamesWithRTree_testBench"]
                          }
           in runTest "PortNamesWithRTree" _opts
        , outputTest "PortNamesWithRTree" def{hdlTargets=[Verilog]}
        , clashLibTest "T1182A" def
        , clashLibTest "T1182B" def
        , runTest "T3129" def{hdlSim=[], clashFlags=["-fclash-spec-limit=400"]}
        ]
      , clashTestGroup "Unit"
        [ runTest "Imap" def
        , runTest "ZipWithUnitVector" def
        , runTest "ZipWithTupleWithUnitLeft" def
        , runTest "ZipWithTupleWithUnitRight" def
        , runTest "ZipWithTripleWithUnitMiddle" def
        , runTest "ZipWithUnitSP" def
        , runTest "ZipWithUnitSP2" def
        ]
      , clashTestGroup "Vector"
        [ runTest "EnumTypes" def{hdlSim=[]}
        , runTest "HOCon" def{hdlSim=[]}
        , runTest "VMapAccum" def{hdlSim=[]}
        , runTest "VScan" def{hdlSim=[]}
        , runTest "VZip" def{hdlSim=[]}
        , runTest "VecConst" def{hdlSim=[]}
        ,
          -- vivado segfaults
          runTest "FirOddSize" def{hdlSim=hdlSim def \\ [Vivado]}

        , runTest "IndexInt" def
        ,
          -- Vivado segfaults
          runTest "IndexInt2" def {hdlSim=hdlSim def \\ [Vivado]}

        , outputTest "IndexInt2" def{hdlTargets=[Verilog]}
        , runTest "Concat" def
        , runTest "DFold" def{hdlTargets = [VHDL, Verilog]}
        ,
          -- With GHC 9.0 and 9.2 specifically, Vivado doesn't compile with
          -- error
          --     illegal context for assignment pattern
          -- and Verilator errors on the same line with
          --     Assignment pattern member not underneath a supported
          --     construct: NEQCASE
          -- GHC 8.10 and 9.4 through 9.10 work fine, though.
          -- https://github.com/clash-lang/clash-compiler/issues/2932
          let _opts = def { hdlTargets = [SystemVerilog]
                          , hdlLoad = hdlLoad def \\ [Verilator, Vivado]
                          , hdlSim = hdlSim def \\ [Verilator, Vivado]
                          }
          in runTest "DFold" _opts
        , runTest "DFold2" def
        , runTest "DTFold" def
        ,
          -- vivado segfaults
          runTest "FindIndex" def{hdlSim=hdlSim def \\ [Vivado]}

        , runTest "Fold" def
        , runTest "FoldlFuns" def{hdlSim=[]}
        , runTest "Foldr" def
        , runTest "FoldrClockReset" def
        , runTest "FoldrEmpty" def
        , runTest "FunctionsSignalIndex" def
        , runTest "HOClock" def{hdlSim=[]}
        , runTest "HOPrim" def{hdlSim=[]}
        , runTest "Indices" def
        , runTest "Iterate" def
        , outputTest "IterateCF" def{hdlTargets=[VHDL]}
        , runTest "Minimum" def
        , runTest "MovingAvg" def{hdlSim=[]}
        , runTest "PatHOCon" def{hdlSim=[]}
        , runTest "PolymorphicFunctions" def
        , runTest "RearrangeFunctions" def{clashFlags=["-fclash-inline-limit=1000"]}
        , runTest "Scatter" def
        , runTest "Split" def{hdlSim=[]}
        , runTest "ToList" def
        , runTest "Unconcat" def
#if !defined(darwin_HOST_OS)
        , clashLibTest "UnconcatBitVectorLiteral" def{hdlTargets=[Verilog]}
#endif
        , runTest "UnrollPastInlineLimit" def
        , clashTestVariants "InlineLimitPromoted"
          [ runTest "UnrollPastInlineLimit" def{
              hdlTargets=[VHDL]
            , clashFlags=["-fclash-inline-limit=1", "-Werror=clash-inline-limit"]
            , expectClashFail=Just (def, "[-Werror=clash-inline-limit]")
            }
          ]
        , runTest "VACC" def{hdlSim=[]}
        , runTest "VEmpty" def
        , runTest "VIndex" def{hdlSim=[]}
        , runTest "VIndicesI" def
        , runTest "VFold" def{hdlSim=hdlSim def \\ [Vivado]} -- vivado segfaults
        , runTest "VMerge" def
        , runTest "VReplace" def
        , runTest "VReverse" def
        , runTest "VRotate" def
        , runTest "VRotateConstant" def
        , runTest "VSelect" def
        , runTest "VecOfSum" def{hdlSim=[]}
        , runTest "T452" def{hdlSim=[]}
        , runTest "T478" def{hdlSim=[]}
        , let _opts = def {hdlSim = [], hdlTargets = [VHDL]}
           in runTest "T895" _opts
        , let _opts = def {hdlSim = [], hdlTargets = [VHDL]}
           in runTest "T1360" _opts
        ] -- end vector
      , clashTestGroup "Verification" [
          runTest "SymbiYosys" def{
            hdlTargets=[Verilog, SystemVerilog]
          , buildTargets=BuildSpecific ["topEntity"]
          , hdlLoad=[]
          , hdlSim=[]
          , verificationTool=Just SymbiYosys
          }
        ]
      , clashTestGroup "Warnings"
        -- One module instantiating a non-synthesizable primitive, compiled
        -- with different combinations of warning flags.
        [ clashTestVariants "Promoted"
          [ runTest "NonSynthesizable" def{
              hdlTargets=[VHDL]
            , clashFlags=["-Werror=clash-non-synthesizable"]
            , expectClashFail=Just (def, "Clash.Explicit.Testbench.unsafeSimSynchronizer is not safely synthesizable!")
            }
          ]
        , clashTestVariants "Demoted"
          [ runTest "NonSynthesizable" def{
              hdlTargets=[VHDL]
            , clashFlags=["-Werror=clash-non-synthesizable", "-Wwarn=clash-non-synthesizable"]
            , expectClashFail=Just ( TestSpecificExitCode 0
                                   , "[-Wclash-non-synthesizable]")
            }
          ]
        , clashTestVariants "Suppressed"
          [ runTest "NonSynthesizable" def{
              hdlTargets=[VHDL]
            , hdlLoad=[]
            , hdlSim=[]
            , clashFlags=["-Werror=clash-non-synthesizable", "-Wno-clash-non-synthesizable"]
            }
          ]
        ]
      , clashTestGroup "Xilinx"
        [ let _opts = def{ hdlLoad=[Vivado]
                         , hdlSim=[Vivado]
                         }
          in runTest "ClockWizard" _opts
        ]
      , clashTestGroup "XOptimization"
        [ outputTest "Conjunction" def
        , outputTest "Disjunction" def
        , clashLibTest "OneDefinedDataPat" def
        , clashLibTest "OneDefinedLitPat" def
        , clashLibTest "OneDefinedDefaultPat" def
        , clashLibTest "ManyDefined" def
        ]
--    , clashTestGroup "PartialEvaluation"
--      [ clashLibTest "EtaExpansion" def
--      , clashLibTest "KnownCase" def
--      , clashLibTest "CaseOfCase" def
--      , clashLibTest "LazyEvaluation" def
--      , clashLibTest "MutualRecursion" def
--      ]
      ] -- end shouldwork
    ] -- end tests
  ] -- end .

-- | Mapping from tasty flag to executables that must be on @PATH@ for that
-- backend to be considered available.
autoDetectTools :: [(String, [String])]
autoDetectTools =
  [ ("--no-modelsim",   ["vsim"])
  , ("--no-vivado",     ["vivado"])
  , ("--no-verilator",  case os of {"mingw32" -> ["verilator_bin"]; _ -> ["verilator"]})
  , ("--no-ghdl",       ["ghdl"])
  , ("--no-symbiyosys", ["sby"])
  , ("--no-iverilog",   ["iverilog"])
  ]

-- | Replace @--auto-detect-tools@ in the argument list with @--no-*@ flags for
-- backends whose executables are not found on @PATH@.
expandAutoDetectTools :: [String] -> IO [String]
expandAutoDetectTools args
  | autoFlag `elem` args = do
    let rest = filter (/= autoFlag) args
    missing <- mapM detectMissing autoDetectTools
    let injected = [flag | (flag, Nothing) <- zip (map fst autoDetectTools) missing]
    unless (null injected) $ do
      putStrLn $ "Ignoring one or more tool due to " <> autoFlag <> ". Running with implicit flags: "
      forM_ injected $ \i -> do
        putStrLn $ "  " <> i
    pure (injected <> rest)
  | otherwise = pure args
 where
  autoFlag = "--auto-detect-tools"
  detectMissing (_, exes) = findFirst exes
  findFirst [] = pure Nothing
  findFirst (e:es) = findExecutable e >>= maybe (findFirst es) (pure . Just)

main :: IO ()
main = do
  args <- getArgs >>= expandAutoDetectTools
  projectRoot <- trim <$> readProcess "git" ["rev-parse", "--show-toplevel"] ""
  setCurrentDirectory projectRoot
  setEnv "TASTY_NUM_THREADS" (show numCapabilities)
  setClashEnvs compiledWith
  withSystemTempDirectory "clash-testsuite" $ \tmpDir -> do
    t3105Env <- mkT3105Env tmpDir
    withArgs args (runClashTest t3105Env)
