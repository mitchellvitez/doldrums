{-# LANGUAGE RecordWildCards #-}

module Lib
 ( execute
 , executeFull
 , typecheckOnly
 , DebugFlag(..)
 , CompileFlag(..)
 )
where

import Language
import Graphviz
import Parse (parseProgram)
import Typecheck
import FixAst (fixAst)
import Interpret (interpret, methodEnvFromInstances)
import STG (compileStg)
import LLVM (compileLLVM, runLLVM)
import Data.Text (Text, pack, unpack)
import qualified Data.Text as Text
import Control.Monad (when, unless)
import qualified Data.Map as Map
import Text.Megaparsec (parse, errorBundlePretty)
import System.Directory ()
import System.Exit (exitFailure)

putTextLn :: Text -> IO ()
putTextLn = putStrLn . unpack

debug :: DebugFlag -> Text -> IO () -> IO ()
debug debugFlag label action = when (debugFlag == IncludeDebugInfo) $ do
  putTextLn $ "\n----- " <> label <> " -----"
  action

-- | Flag for whether to print out additional information, including the input source code, 'Program' AST, graphviz AST representation, typechecking substitutions and instantiations, STG and LLVM (if compiled). If 'NoDebugInfo', only the program's final output will be printed
data DebugFlag = IncludeDebugInfo | NoDebugInfo
  deriving (Eq, Show)

-- | Flag for whether to run in compiled mode (generate STG and LLVM) or interpreted mode (evaluate the AST directly)
data CompileFlag = Compiled | Interpreted
  deriving (Eq, Show)

-- | Given source code @Text@, runs a Doldrums program with the given flags, with the standard Prelude definitions loaded
execute :: Text -> DebugFlag -> CompileFlag -> IO Text
execute programText debugFlag compileFlag = do
  preludeFile <- readFile "src/Prelude.dol"
  executeFull (pack preludeFile <> programText) debugFlag compileFlag

-- | Given source code @Text@, runs a Doldrums program with the given flags, without any Prelude definitions loaded
executeFull :: Text -> DebugFlag -> CompileFlag -> IO Text
executeFull programText debugFlag compileFlag = do
  debug debugFlag "INPUT" . mapM_ putTextLn $ Text.lines programText

  case parse parseProgram "" programText of
    Left e -> error $ errorBundlePretty e
    Right unnormalizedBadAritiesProgram -> do
      let program = fixAst unnormalizedBadAritiesProgram

      debug debugFlag "AST" . print $ const () <$> program
      debug debugFlag "GRAPHVIZ" . putTextLn . toGraphviz $ const () <$> program

      (types, state) <- typeInference program programText
      debug debugFlag "TYPE" $ do
        let toText (Right x) = pack $ show x
            toText (Left x) = x
        putTextLn $ "main : " <> toText types
        putStrLn $ show (typeInstantiationSupply state) <> " type variables used"
        putStrLn $ "Final substitution list: " <> show (Map.toList $ typeInstantiationSubstitution state)

      let holes = typedHoles state
      unless (null holes) $ do
        reportHoles programText (typeInstantiationSubstitution state) holes
        exitFailure

      let progUnit = fmap (const ()) program
          progWithInstanceMethods = addInstanceMethodsAsFunctions progUnit
          stgExpr = compileStg progWithInstanceMethods
      debug debugFlag "STG" $ do
        let stgExprStr = show stgExpr
            charLimit = 1000
            bigger = length stgExprStr > charLimit
        when bigger $
          putStrLn "[Showing first 1000 characters only]"
        putStrLn $ take charLimit stgExprStr
        when bigger $
          putStrLn $ "[...plus " <> show (length stgExprStr - charLimit) <> " more characters]"

      case compileFlag of
        Compiled -> do
          let llvmText = compileLLVM stgExpr $ dataDeclarations program
          debug debugFlag "LLVM" $ putTextLn llvmText
          debug debugFlag "OUTPUT" $ pure ()
          runLLVM llvmText

        Interpreted -> do
          let
              toLambdaBinding Function{..} = (name, foldr (patternToLambda ()) body args)
              prog = fmap (const ()) program
              topLevelBindings = map toLambdaBinding $ functions prog
              mainExpr = ExprVariable "main"
              typeMap = Map.fromList
                [ (tag, Name $ unDataType dt)
                | dtDecl <- dataDeclarations prog
                , let dt = dataType dtDecl
                , (tag, _) <- declarations dtDecl
                ]
              methodEnv = methodEnvFromInstances (instanceDeclarations prog) typeMap
          debug debugFlag "OUTPUT" $ pure ()
          interpret topLevelBindings methodEnv typeMap mainExpr

addInstanceMethodsAsFunctions :: Program () -> Program ()
addInstanceMethodsAsFunctions prog@Program{..} =
  prog { functions = functions <> instanceMethodFunctions <> dispatchFunctions }
  where
    typeCtorTags = buildDataTypeCtorTags dataDeclarations
    methodInstances = Map.fromListWith (<>)
      [ (unName methodName, [(mangleName methodName ty, typeIdForHint ty, ty)])
      | InstanceDeclaration{..} <- instanceDeclarations
      , (methodName, _) <- instanceMethods
      , unName methodName `notElem` primitiveMethods
      , ty <- instanceTypes
      ]
    instanceMethodFunctions =
      [ Function () (mangleName methodName ty) (map PatternVar argNames) body
      | InstanceDeclaration{..} <- instanceDeclarations
      , (methodName, bodyExpr) <- instanceMethods
      , unName methodName `notElem` primitiveMethods
      , ty <- instanceTypes
      , let (argNames, body) = collectMethodArgs bodyExpr
      ]
    dispatchFunctions =
      [ genDispatch methodName entries
      | (methodName, entries) <- Map.toList methodInstances
      ]

    typeIdForHint :: TypeHint -> Integer
    typeIdForHint TypeHintInt = 0
    typeIdForHint TypeHintString = 1
    typeIdForHint TypeHintDouble = 2
    typeIdForHint (TypeHintConstructor dt) =
      let typeName = unDataType dt
          tags = case Map.lookup typeName typeCtorTags of
                   Just ts -> ts
                   Nothing -> error $ "Unknown data type: " <> unpack typeName
      in 100 + toInteger (minimum tags)
    typeIdForHint (TypeHintApp (TypeHintConstructor dt) _) =
      let typeName = unDataType dt
          tags = case Map.lookup typeName typeCtorTags of
                   Just ts -> ts
                   Nothing -> error $ "Unknown data type: " <> unpack typeName
      in 100 + toInteger (minimum tags)
    typeIdForHint _ = error "Unknown type hint for method dispatch"

genDispatch :: Text -> [(Name, Integer, TypeHint)] -> Function ()
genDispatch _methodName entries =
  let argName = Name "__arg__"
  in Function () (Name _methodName) [PatternVar argName] (buildDispatch entries (AnnExprVariable () argName))

buildDispatch :: [(Name, Integer, TypeHint)] -> Expr -> Expr
buildDispatch [] _ = error "buildDispatch: empty entries list"
buildDispatch [(mangledName, _typeId, _hint)] arg =
  AnnExprApplication () (AnnExprVariable () mangledName) arg
buildDispatch ((mangledName, typeId, _hint):rest) arg =
  let checkExpr = AnnExprApplication ()
                    (AnnExprApplication () (AnnExprVariable () (Name "=="))
                      (AnnExprApplication () (AnnExprVariable () (Name "__type_id__")) arg))
                    (AnnExprLiteral () (LiteralInt typeId))
  in AnnExprCase () checkExpr
       [ Alternative (PatternConstructor (Tag "True") [])
                     (AnnExprApplication () (AnnExprVariable () mangledName) arg)
       , Alternative (PatternVar (Name "_"))
                     (buildDispatch rest arg)
       ]

buildDataTypeCtorTags :: [DataDeclaration] -> Map.Map Text [Int]
buildDataTypeCtorTags decls =
  Map.fromListWith (<>)
    [ (unDataType (dataType dd), [globalIdx])
    | (globalIdx, (dd, _)) <- zip [0..] [(dd, c) | dd <- decls, c <- declarations dd]
    ]

collectMethodArgs :: Expr -> ([Name], Expr)
collectMethodArgs (ExprLambda n e) = let (ns, b) = collectMethodArgs e in (n:ns, b)
collectMethodArgs e = ([], e)

mangleName :: Name -> TypeHint -> Name
mangleName (Name n) hint = Name (n <> "_" <> typeTagFromHint hint)

typeTagFromHint :: TypeHint -> Text
typeTagFromHint TypeHintInt = "Int"
typeTagFromHint TypeHintDouble = "Double"
typeTagFromHint TypeHintString = "String"
typeTagFromHint (TypeHintConstructor dt) = unDataType dt
typeTagFromHint (TypeHintApp (TypeHintConstructor dt) _) = unDataType dt
typeTagFromHint (TypeHintVar _) = "var"
typeTagFromHint _ = "unknown"

primitiveMethods :: [Text]
primitiveMethods =
  [ "show"
  , "<>"
  , "=="
  , "/="
  , "compare"
  , "+"
  , "-"
  , "*"
  , "/"
  , "print"
  , "putStrLn"
  , "lines"
  , "words"
  , "floor"
  , "ceiling"
  , "unlines"
  , "unwords"
  , "round"
  , "pure"
  ]

-- | Given source code @Text@, typechecks a Doldrums program, but doesn't actually execute it
typecheckOnly :: Text -> DebugFlag -> IO (Either Text Type)
typecheckOnly programText debugFlag = do
  debug debugFlag "INPUT" . mapM_ putTextLn $ Text.lines programText

  case parse parseProgram "" programText of
    Left e -> error $ errorBundlePretty e
    Right unnormalizedBadAritiesProgram -> do
      let program = fixAst unnormalizedBadAritiesProgram

      debug debugFlag "AST" . print $ const () <$> program
      debug debugFlag "GRAPHVIZ" . putTextLn . toGraphviz $ const () <$> program

      (types, state) <- typeInferenceWithoutIO program programText
      debug debugFlag "TYPE" $ do
        let toText (Right x) = pack $ show x
            toText (Left x) = x
        putTextLn $ "main : " <> toText types

      let holes = typedHoles state
      unless (null holes) $ do
        reportHoles programText (typeInstantiationSubstitution state) holes
        exitFailure

      pure types
