{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE DerivingStrategies #-}

module Interpret
  ( interpret
  , methodEnvFromInstances
  )
where

import Language

import Data.List (find)
import Data.Maybe (fromMaybe)
import Control.Exception
import Control.Monad (forM, when)
import Control.Monad.State
import qualified Data.Text as T
import Data.Text (Text, pack, unpack)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap

-- | variable names map to thunks
type Env = Map Name ThunkId

-- method dispatch environment: method name -> (type tag -> instance body)
-- runtime type-based dispatch of typeclass methods.
-- type tags are "Int", "Double", "String", or DataType names (e.g. "Bool", "Maybe")
type MethodEnv = Map Name (Map Name Expr)

-- | map from constructor tags to their data type names
type DataTypeMap = Map Tag Name

-- | Tracks which typeclass methods should be dispatched, given a full list of instances and the types those methods are attached to
--
-- 'MethodEnv' is a two-step map:
--
-- @method name  ->  type tag  ->  instance body@
--
-- For example, when we call the @==@ method on the @Int@ type, we should get the primitive instance body for equality on @Int@s
methodEnvFromInstances :: [InstanceDeclaration ()] -> DataTypeMap -> MethodEnv
methodEnvFromInstances instances typeMap =
  Map.fromListWith Map.union
    [ (methodName, Map.singleton typeTag body)
    | InstanceDeclaration _ _ instTypes meths <- instances
    , (methodName, body) <- meths
    , ty <- instTypes
    , typeTag <- typeHintToTags ty typeMap
    ]

-- | convert a TypeHint to the type tags used for dispatch
typeHintToTags :: TypeHint -> DataTypeMap -> [Name]
typeHintToTags TypeHintInt _ = [Name "Int"]
typeHintToTags TypeHintDouble _ = [Name "Double"]
typeHintToTags TypeHintString _ = [Name "String"]
typeHintToTags (TypeHintApp (TypeHintConstructor dt) _) _ = [Name $ unDataType dt]
typeHintToTags (TypeHintApp (TypeHintVar _) _) _ = []
typeHintToTags (TypeHintConstructor dt) _ = [Name $ unDataType dt]
typeHintToTags (TypeHintVar _) _ = []
typeHintToTags _ _ = []

-- | get the type name tag from an evaluated value for method dispatch
valueTypeTag :: Value -> DataTypeMap -> Name
valueTypeTag (ValLiteral (LiteralInt _)) _ = Name "Int"
valueTypeTag (ValLiteral (LiteralDouble _)) _ = Name "Double"
valueTypeTag (ValLiteral (LiteralString _)) _ = Name "String"
valueTypeTag (ValConstructor tag _) typeMap =
  case Map.lookup tag typeMap of
    Just n -> n
    Nothing -> Name $ unTag tag
valueTypeTag (ValApply v _) typeMap = valueTypeTag v typeMap
valueTypeTag _ _ = Name "<unknown>"

-- | track the heap of all thunks by id, and the next available id, alongside current env
data EvalState = EvalState
  { heap :: IntMap ThunkInfo
  , nextId :: ThunkId
  , env :: Env
  , methodEnv :: MethodEnv
  , typeMap :: DataTypeMap
  , outputLines :: [Text]
  }

-- | evaluated form of Expr
data Value
  = ValLiteral Literal
  -- | data constructor, partially applied unless Arity is 0
  | ValConstructor Tag Arity
  -- | function closure (i.e. a lambda), Name is the bound argument, Expr is the body
  | ValClosure Name Expr Env
  -- | partially applied constructor or function, Value is function/constructor being applied, ThunkId is the argument
  | ValApply Value ThunkId
  -- | pick the right typeclass method from method name and type name
  | ValMethodDispatch Name (Map Name Expr)

-- | a thunk is tracked by id
newtype ThunkId = ThunkId { unThunkId :: Int }
  deriving newtype (Show, Enum)

data ThunkInfo
  -- | unevaluated expression with the env it was created in
  = Thunk Env Expr
  -- | evaluation in progress, hitting this during eval means a cycle
  | BlackHole
  -- | evaluated, cached value
  | Done Value

data RuntimeException = RuntimeException Text
  deriving (Eq, Show)
instance Exception RuntimeException

tshow :: Show a => a -> Text
tshow = T.pack . show

instance Show Value where
  show (ValLiteral l) = show l
  show (ValConstructor tag _) = show tag
  show (ValClosure arg _ _) = "<function arg=" <> T.unpack (unName arg) <> ">"
  show (ValApply _ t) = "<thunk id=" <> show t <> ">"
  show (ValMethodDispatch name _) = "<method name=" <> T.unpack (unName name) <> ">"

{- | Evaluates a 'Program', producing a @Text@ result representing the 'Program'\'s runtime @IO@ output

Uses 'Thunk's to do non-strict evaluation of expressions

Takes top-level bindings, method dispatch environment, datatype map, and the @main@ 'Expr'

Keeps track of a 'heap' of allocations in 'EvalState'
-}
interpret :: [(Name, Expr)] -> MethodEnv -> DataTypeMap -> Expr -> IO Text
interpret bindings methodEnv typeMap mainExpr = do
  (valText, finalState) <- runStateT action initialState
  let output = fromMaybe "" $ T.stripSuffix "\n" $ T.unlines (reverse (outputLines finalState))
  pure $ if T.null output then valText else output
 where
  action = do
    val <- withEnv topLevelEnv $ whnf mainExpr
    unpackValue val
  -- allocate a ThunkId for every top-level binding before evaluating
  -- so all names are in scope for all bindings (mutual recursion)
  tids = map ThunkId [0 .. length bindings - 1]
  topLevelEnv = Map.fromList $ zip (map fst bindings) tids
  initialState =
    EvalState
      { heap =
          IntMap.fromList
            [ (unThunkId tid, Thunk topLevelEnv expr)
            | (tid, (_, expr)) <- zip tids bindings
            ]
      , nextId = ThunkId $ length bindings
      , env = Map.empty
      , methodEnv = methodEnv
      , typeMap = typeMap
      , outputLines = []
      }

type Eval a = StateT EvalState IO a

-- | allocate a thunk capturing the current env
newThunkInCurrentEnv :: Expr -> Eval ThunkId
newThunkInCurrentEnv expr = do
  s <- get
  let tid = nextId s
  put s
    { heap = IntMap.insert (unThunkId tid) (Thunk (env s) expr) (heap s)
    , nextId = ThunkId $ unThunkId tid + 1
    }
  pure tid

-- | allocate a thunk with an explicit env
newThunkWithEnv :: Env -> Expr -> Eval ThunkId
newThunkWithEnv e expr = do
  s <- get
  let tid = nextId s
  put s
    { heap = IntMap.insert (unThunkId tid) (Thunk e expr) (heap s)
    , nextId = ThunkId $ unThunkId tid + 1
    }
  pure tid

force :: ThunkId -> Eval Value
force tid = do
  curState <- get
  case IntMap.lookup (unThunkId tid) (heap curState) of
    Nothing -> throw $ RuntimeException $ "Unknown thunk, id = " <> tshow tid
    Just (Done v) -> pure v
    Just BlackHole -> throw $ RuntimeException "Infinite loop detected"
    Just (Thunk savedEnv expr) -> do
      -- mark as BlackHole
      modify $ \s -> s { heap = IntMap.insert (unThunkId tid) BlackHole (heap s) }
      -- evaluate with the env that was captured when the thunk was created
      val <- withEnv savedEnv $ whnf expr
      -- then mark as Done
      modify $ \s -> s { heap = IntMap.insert (unThunkId tid) (Done val) (heap s) }
      pure val

-- | run an action with a temporary env, restoring the original afterward
withEnv :: Env -> Eval a -> Eval a
withEnv newEnv action = do
  oldEnv <- gets env
  modify $ \s -> s { env = newEnv }
  result <- action
  modify $ \s -> s { env = oldEnv }
  pure result

binaryOps :: Map Text (Expr -> Expr -> Eval Value)
binaryOps = Map.fromList
  [ ("<>", strBinOp)
  , ("+", numBinOp (+) (+))
  , ("-", numBinOp (-) (-))
  , ("*", numBinOp (*) (*))
  , ("/", numBinOp (div) (/))
  , ("==", eqNeqFallback "==")
  , ("/=", eqNeqFallback "/=")
  , ("compare", compareFallback)
  , ("writeFile", writeFileOp)
  ]

unaryOps :: Map Text (Expr -> Eval Value)
unaryOps = Map.fromList
  [ ("words", wordsPrim)
  , ("lines", linesPrim)
  , ("unwords", unwordsPrim)
  , ("unlines", unlinesPrim)
  , ("floor", floorPrim)
  , ("ceiling", ceilingPrim)
  , ("round", roundPrim)
  , ("print", printOp)
  , ("putStrLn", putStrLnOp)
  , ("readFile", readFileOp)
  , ("pure", pureOp)
  ]

-- | Evaluate an Expr to weak head normal form. this is as far as `force` goes
whnf :: Expr -> Eval Value
whnf (ExprLiteral l) = pure $ ValLiteral l
whnf (ExprConstructor tag arity) = pure $ ValConstructor tag arity
whnf (ExprLambda name body) = do
  currentEnv <- gets env
  pure $ ValClosure name body currentEnv
whnf (ExprVariable name)
  | name == Name "getLine" = do
      s <- liftIO getLine
      pure $ ValLiteral (LiteralString (pack s))
  | otherwise = lookupVariable name
whnf (ExprLet bindings body) = do
  s <- get
  let names = map fst bindings
      exprs = map snd bindings
      baseTid = unThunkId $ nextId s
      tids = map ThunkId [baseTid .. baseTid + length bindings - 1]
      recEnv = foldr (\(n, tid) env' -> Map.insert n tid env') (env s) $ zip names tids
      newHeap = foldr
        (\(tid, expr) h -> IntMap.insert (unThunkId tid) (Thunk recEnv expr) h)
        (heap s)
        (zip tids exprs)
  put s
    { heap = newHeap
    , nextId = ThunkId $ baseTid + length bindings
    , env = recEnv
    }
  whnf body
whnf (ExprApplication (ExprApplication (ExprVariable (Name op)) a) b) =
  case Map.lookup op binaryOps of
    Just prim -> prim a b
    Nothing   -> doMethodBinaryOp op a b
whnf (ExprApplication (ExprVariable (Name op)) arg)
  | op == "show" = methodUnaryOp "show" arg showPrim
  | otherwise = case Map.lookup op unaryOps of
      Just prim -> prim arg
      Nothing -> do
        funcVal <- lookupVariable (Name op)
        applyValue funcVal arg
whnf (ExprApplication func arg) = do
  funcVal <- whnf func
  applyValue funcVal arg
whnf (ExprCase scrutinee alts) = do
  scrutVal <- whnf scrutinee
  case unApply scrutVal [] of
    Right (tag, arity, argThunks) -> matchConstructor tag arity argThunks scrutinee alts
    Left _ -> matchValue scrutVal scrutinee alts
whnf x = error $ "Failed pattern match exhaustiveness: " <> show x

lookupVariable :: Name -> Eval Value
lookupVariable name = do
  currentEnv <- gets env
  case Map.lookup name currentEnv of
    Just tid -> force tid
    Nothing  -> do
      mMethod <- gets (Map.lookup name . methodEnv)
      case mMethod of
        Just dispatchTable -> pure $ ValMethodDispatch name dispatchTable
        Nothing  -> throw $ RuntimeException $ "Unbound variable: " <> tshow name

matchConstructor :: Tag -> Arity -> [ThunkId] -> Expr -> [CaseAlternative ()] -> Eval Value
matchConstructor tag arity argThunks scrutinee alts = do
  let matchingAlt = find isMatchingAlt alts
      isMatchingAlt (Alternative pat _) = case pat of
        PatternConstructor altTag _ -> altTag == tag
        PatternVar _ -> True
        PatternWildcard -> True
        _ -> False
      altList = [unTag t | Alternative (PatternConstructor t _) _ <- alts]
  case matchingAlt of
    Just (Alternative (PatternConstructor _ argPats) altBody) -> do
      when (length argThunks /= unArity arity) $
        throw $ RuntimeException $ "Constructor not fully applied: " <> unTag tag
      when (length argPats /= length argThunks) $
        throw $ RuntimeException $ "Pattern arity mismatch for constructor: " <> unTag tag
      let pairs = [(n, t) | (pat, t) <- zip argPats argThunks, n <- patternNames pat]
      currentEnv <- gets env
      let patternEnv = foldr (\(n, t) env' -> Map.insert n t env') currentEnv pairs
      withEnv patternEnv $ whnf altBody
    Just (Alternative (PatternVar n) altBody) -> do
      currentEnv <- gets env
      tid <- newThunkInCurrentEnv scrutinee
      let patternEnv = Map.insert n tid currentEnv
      withEnv patternEnv $ whnf altBody
    Just (Alternative PatternWildcard altBody) ->
      whnf altBody
    Nothing ->
      throw $ RuntimeException $ T.concat ["Non-exhaustive patterns for tag: ", unTag tag, " (available: ", T.intercalate ", " altList, ")"]
    _ -> throw $ RuntimeException "Unexpected pattern type"

matchValue :: Value -> Expr -> [CaseAlternative ()] -> Eval Value
matchValue scrutVal scrutinee alts = do
  let matchingAlt = find isMatchingAlt alts
      isMatchingAlt (Alternative pat _) = case pat of
        PatternConstructor t _ -> case scrutVal of
          ValConstructor ct _ -> t == ct
          _ -> False
        PatternLiteral patLit -> case scrutVal of
          ValLiteral valLit -> patLit == valLit
          _ -> False
        PatternVar _ -> True
        PatternWildcard -> True
        _ -> False
  case matchingAlt of
    Nothing -> do
      currentEnv <- gets env
      throw $ RuntimeException $ T.concat
        [ "Non-exhaustive patterns for value: ", T.pack (show scrutVal)
        , " in case with alternatives: ", T.pack (show alts)
        , " (env keys: ", T.pack (show $ Map.keys currentEnv)
        , ")"]
    Just (Alternative pat altBody) -> do
      currentEnv <- gets env
      patternEnv <- case pat of
        PatternVar n -> do
          tid <- newThunkInCurrentEnv scrutinee
          pure $ Map.insert n tid currentEnv
        _ -> pure currentEnv
      withEnv patternEnv $ whnf altBody

-- primitive equality for Int/Double/String, otherwise instance method
eqNeqFallback :: Text -> Expr -> Expr -> Eval Value
eqNeqFallback op a b = do
  valA <- whnf a
  valB <- whnf b
  let boolResult v = pure $ ValConstructor (if v then Tag "True" else Tag "False") (Arity 0)
  case (valA, valB) of
      (ValLiteral (LiteralInt n), ValLiteral (LiteralInt m)) ->
        boolResult $ case op of "==" -> n == m; _ -> n /= m
      (ValLiteral (LiteralDouble x), ValLiteral (LiteralDouble y)) ->
        boolResult $ case op of "==" -> x == y; _ -> x /= y
      (ValLiteral (LiteralString s), ValLiteral (LiteralString t)) ->
        boolResult $ case op of "==" -> s == t; _ -> s /= t
      _ -> doMethodBinaryOp op a b

-- primitive compare for Int/Double/String, otherwise instance method
compareFallback :: Expr -> Expr -> Eval Value
compareFallback a b = do
  valA <- whnf a
  valB <- whnf b
  case (valA, valB) of
    (ValLiteral (LiteralInt rawA), ValLiteral (LiteralInt rawB)) -> do
      let result = compare rawA rawB
      pure $ ValConstructor (Tag $ tshow result) (Arity 0)
    (ValLiteral (LiteralDouble rawA), ValLiteral (LiteralDouble rawB)) -> do
      let result = compare rawA rawB
      pure $ ValConstructor (Tag $ tshow result) (Arity 0)
    (ValLiteral (LiteralString rawA), ValLiteral (LiteralString rawB)) -> do
      let result = compare rawA rawB
      pure $ ValConstructor (Tag $ tshow result) (Arity 0)
    _ -> doMethodBinaryOp "compare" a b

doMethodBinaryOp :: Text -> Expr -> Expr -> Eval Value
doMethodBinaryOp op a b = do
  currentEnv <- gets env
  case Map.lookup (Name op) currentEnv of
    Just tid -> do
      funcVal <- force tid
      afterA <- applyValue funcVal a
      applyValue afterA b
    Nothing -> do
      mMethod <- gets (Map.lookup (Name op) . methodEnv)
      case mMethod of
        Just dispatchTable -> do
          afterA <- applyValue (ValMethodDispatch (Name op) dispatchTable) a
          applyValue afterA b
        Nothing -> throw $ RuntimeException $ "Unknown operation: " <> op

methodUnaryOp :: Text -> Expr -> (Expr -> Eval Value) -> Eval Value
methodUnaryOp op arg fallback = do
  mMethod <- gets (Map.lookup (Name op) . methodEnv)
  case mMethod of
    Just dispatchTable -> do
      argVal <- whnf arg
      tmap <- gets typeMap
      let tag = valueTypeTag argVal tmap
      case Map.lookup tag dispatchTable of
        Just _  -> applyValue (ValMethodDispatch (Name op) dispatchTable) arg
        Nothing -> fallback arg
    Nothing -> fallback arg

-- applies a Value to a single Expr argument (always single due to currying)
applyValue :: Value -> Expr -> Eval Value
applyValue (ValClosure name body closureEnv) arg = do
  -- allocate the arg thunk in the current env (where arg is evaluated)
  currentEnv <- gets env
  argThunk <- newThunkWithEnv currentEnv arg
  -- evaluate the body in the closure's captured env, extended with the new arg binding
  let bodyEnv = Map.insert name argThunk closureEnv
  withEnv bodyEnv $ whnf body
applyValue (ValConstructor tag arity) arg = do
  currentEnv <- gets env
  argThunk <- newThunkWithEnv currentEnv arg
  pure $ ValApply (ValConstructor tag arity) argThunk
applyValue (ValApply v t) arg = do
  currentEnv <- gets env
  argThunk <- newThunkWithEnv currentEnv arg
  pure $ ValApply (ValApply v t) argThunk
applyValue (ValMethodDispatch name dispatchTable) arg = do
  argVal <- whnf arg
  tmap <- gets typeMap
  let tag = valueTypeTag argVal tmap
  case Map.lookup tag dispatchTable of
    Just body -> do
      bodyVal <- whnf body
      s <- get
      let dispatchName = Name "__dispatch_arg__"
          tid = nextId s
          newHeap = IntMap.insert (unThunkId tid) (Done argVal) (heap s)
          newEnv = Map.insert dispatchName tid (env s)
      put s { heap = newHeap, nextId = ThunkId (unThunkId tid + 1), env = newEnv }
      applyValue bodyVal (ExprVariable dispatchName)
    Nothing  -> do
      throw $ RuntimeException $
        "No matching instance for method " <> unName name
        <> " for type " <> unName tag
applyValue v _ = throw $ RuntimeException $ "Tried to apply something that isn't a function: " <> tshow v

unApply :: Value -> [ThunkId] -> Either Text (Tag, Arity, [ThunkId])
unApply (ValConstructor tag arity) acc = Right (tag, arity, acc)
unApply (ValApply val tid) acc = unApply val (tid:acc)
unApply _ _ = Left "Not a constructor"

numBinOp :: (Integer -> Integer -> Integer) -> (Double -> Double -> Double) -> Expr -> Expr -> Eval Value
numBinOp intOp doubleOp a b = do
  valA <- whnf a
  case valA of
    ValLiteral (LiteralInt rawA) -> do
      valB <- whnf b
      case valB of
        ValLiteral (LiteralInt rawB) -> pure . ValLiteral . LiteralInt $ intOp rawA rawB
        _ -> throw $ RuntimeException "Type error in numeric operation"
    ValLiteral (LiteralDouble rawA) -> do
      valB <- whnf b
      case valB of
        ValLiteral (LiteralDouble rawB) -> pure . ValLiteral . LiteralDouble $ doubleOp rawA rawB
        _ -> throw $ RuntimeException "Type error in numeric operation"
    _ -> throw $ RuntimeException "Type error in numeric operation"

strBinOp :: Expr -> Expr -> Eval Value
strBinOp a b = do
  valA <- whnf a
  valB <- whnf b
  case (valA, valB) of
    (ValLiteral (LiteralString rawA), ValLiteral (LiteralString rawB)) ->
      pure . ValLiteral . LiteralString $ rawA <> rawB
    _ -> throw $ RuntimeException "Type error in string concatenation"

showPrim :: Expr -> Eval Value
showPrim a = do
  val <- whnf a
  str <- unpackValue val
  pure . ValLiteral $ LiteralString str

buildStringListExpr :: [Text] -> Expr
buildStringListExpr = foldr (\s acc ->
  ExprApplication
    (ExprApplication
      (ExprConstructor (Tag "Cons") (Arity 2))
      (ExprLiteral (LiteralString s)))
    acc
  ) (ExprConstructor (Tag "Nil") (Arity 0))

extractStringList :: Value -> Eval [Text]
extractStringList v = case unApply v [] of
  Right (Tag "Nil", _, []) -> pure []
  Right (Tag "Cons", _, [h, t]) -> do
    headVal <- force h
    headStr <- case headVal of
      ValLiteral (LiteralString s) -> pure s
      _ -> throw $ RuntimeException "Expected String in list"
    tailVal <- force t
    tailStrs <- extractStringList tailVal
    pure (headStr : tailStrs)
  _ -> throw $ RuntimeException "Expected a list of strings"

wordsPrim :: Expr -> Eval Value
wordsPrim a = do
  val <- whnf a
  case val of
    ValLiteral (LiteralString s) -> whnf $ buildStringListExpr (T.words s)
    _ -> throw $ RuntimeException "words expects a String"

linesPrim :: Expr -> Eval Value
linesPrim a = do
  val <- whnf a
  case val of
    ValLiteral (LiteralString s) -> whnf $ buildStringListExpr (T.lines s)
    _ -> throw $ RuntimeException "lines expects a String"

unwordsPrim :: Expr -> Eval Value
unwordsPrim a = do
  val <- whnf a
  strs <- extractStringList val
  pure . ValLiteral . LiteralString $ T.unwords strs

unlinesPrim :: Expr -> Eval Value
unlinesPrim a = do
  val <- whnf a
  strs <- extractStringList val
  pure . ValLiteral . LiteralString $ T.unlines strs

floorPrim :: Expr -> Eval Value
floorPrim a = do
  val <- whnf a
  case val of
    ValLiteral (LiteralDouble d) -> pure . ValLiteral . LiteralInt $ floor d
    _ -> throw $ RuntimeException "floor expects a Double"

ceilingPrim :: Expr -> Eval Value
ceilingPrim a = do
  val <- whnf a
  case val of
    ValLiteral (LiteralDouble d) -> pure . ValLiteral . LiteralInt $ ceiling d
    _ -> throw $ RuntimeException "ceiling expects a Double"

roundPrim :: Expr -> Eval Value
roundPrim a = do
  val <- whnf a
  case val of
    ValLiteral (LiteralDouble d) -> pure . ValLiteral . LiteralInt $ round d
    _ -> throw $ RuntimeException "round expects a Double"

wrapInIO :: Value -> Eval Value
wrapInIO val = do
  s <- get
  let tid = nextId s
      newHeap = IntMap.insert (unThunkId tid) (Done val) (heap s)
  put s { heap = newHeap, nextId = ThunkId (unThunkId tid + 1) }
  pure $ ValApply (ValConstructor (Tag "IO") (Arity 1)) tid

writeFileOp :: Expr -> Expr -> Eval Value
writeFileOp path contents = do
  valPath <- whnf path
  valContents <- whnf contents
  case (valPath, valContents) of
    (ValLiteral (LiteralString p), ValLiteral (LiteralString c)) -> do
      liftIO $ writeFile (unpack p) (unpack c)
      wrapInIO $ ValConstructor (Tag "Unit") (Arity 0)
    _ -> throw $ RuntimeException "writeFile requires two strings"

printOp :: Expr -> Eval Value
printOp arg = do
  val <- whnf arg
  str <- unpackValue val
  modify $ \s -> s { outputLines = str : outputLines s }
  wrapInIO $ ValConstructor (Tag "Unit") (Arity 0)

putStrLnOp :: Expr -> Eval Value
putStrLnOp arg = do
  val <- whnf arg
  case val of
    ValLiteral (LiteralString str) -> do
      modify $ \st -> st { outputLines = str : outputLines st }
      wrapInIO $ ValConstructor (Tag "Unit") (Arity 0)
    _ -> throw $ RuntimeException "putStrLn requires a String"

readFileOp :: Expr -> Eval Value
readFileOp arg = do
  val <- whnf arg
  case val of
    ValLiteral (LiteralString path) -> do
      contents <- liftIO $ readFile (unpack path)
      wrapInIO $ ValLiteral (LiteralString (pack contents))
    _ -> throw $ RuntimeException "readFile requires a String"

pureOp :: Expr -> Eval Value
pureOp arg = do
  val <- whnf arg
  wrapInIO val

collectListElements :: Value -> Eval [Text]
collectListElements v = case unApply v [] of
  Right (tag, _, args)
    | unTag tag == "Nil" -> pure []
    | unTag tag == "Cons", [h, t] <- args -> do
        hVal <- force h
        hText <- unpackValue hVal
        tVal <- force t
        tTexts <- collectListElements tVal
        pure (hText : tTexts)
    | otherwise -> throw $ RuntimeException "Not a list"
  Left _ -> throw $ RuntimeException "Not a list"

unpackValue :: Value -> Eval Text
unpackValue (ValLiteral (LiteralInt n)) = pure $ tshow n
unpackValue (ValLiteral (LiteralString s)) = pure $ tshow s
unpackValue (ValLiteral (LiteralDouble f)) = pure $ tshow f
unpackValue (ValConstructor tag (Arity 0))
  | unTag tag == "Nil" = pure "[]"
  | otherwise = pure $ unTag tag
unpackValue (ValConstructor tag _) = pure $ "<partially applied " <> unTag tag <> ">"
unpackValue (ValClosure _ _ _) = pure "<function>"
unpackValue v = case unApply v [] of
  Right (tag, _, args)
    | unTag tag == "Cons" -> do
        elements <- collectListElements v
        pure $ "[" <> T.intercalate "," elements <> "]"
    | unTag tag == "Nil" -> pure "[]"
    | "Tuple" `T.isPrefixOf` unTag tag -> do
        argsText <- forM args $ \tid -> force tid >>= unpackValue
        pure $ "(" <> T.intercalate ", " argsText <> ")"
    | otherwise -> do
        argsText <- forM args $ \tid -> do
          val <- force tid
          innerText <- unpackValue val
          pure $ if T.any (== ' ') innerText then "(" <> innerText <> ")" else innerText
        pure $ T.unwords (unTag tag : argsText)
  Left _ -> pure $ "Incomplete evaluation: " <> tshow v
