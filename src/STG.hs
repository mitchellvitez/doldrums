module STG where

import Language
import FixAst (singleExprForm)
import Control.Monad.State
import Data.List (partition)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Set (Set)
import qualified Data.Set as Set

type StgName = Text

data StgLiteral
  = StgLitInt Integer
  | StgLitString Text
  | StgLitDouble Double
  deriving (Show)

data StgAtom
  = StgAtomVar StgName
  | StgAtomLit StgLiteral
  deriving (Show)

-- | Lowered representation of 'Expr' for the spineless tagless G-machine
data StgExpr
  = StgAtom StgAtom -- ^ a variable or literal value
  | StgApp StgName [StgAtom] -- ^ function application of a variable to zero or more arguments
  | StgLet [StgBinding] StgExpr -- ^ @let@ with many bindings defined in the body of some final 'StgExpr'
  | StgCase StgAtom [StgAlt] -- ^ @case@ matching on a variable or literal, and producing one of many alternatives
  deriving (Show)

data StgBinding = StgBinding
  { stgName :: StgName
  , stgFreeVars :: [StgName]
  , stgArgs :: [StgName]
  , stgBody :: StgExpr
  } deriving (Show)

data StgAlt = StgAlt (Maybe Tag) [StgBinding] StgExpr
  deriving (Show)

-- | Lower a 'Program' to STG (spineless tagless G-machine) representation. This is an intermediate step between 'Expr' and LLVM IR
compileStg :: Program a -> StgExpr
compileStg program =
  let prog = fmap (const ()) program
      expr = singleExprForm prog
      stg = evalState (toStg expr) 0
      stgFvs = annotateFreeVars Set.empty stg
  in stgFvs

toStg :: Expr -> State Int StgExpr
toStg e = case e of
  ExprLiteral (LiteralInt n) -> pure . StgAtom . StgAtomLit $ StgLitInt n
  ExprLiteral (LiteralString s) -> pure . StgAtom . StgAtomLit $ StgLitString s
  ExprLiteral (LiteralDouble d) -> pure . StgAtom . StgAtomLit $ StgLitDouble d
  ExprVariable v -> pure . StgAtom . StgAtomVar $ unName v
  ExprConstructor tag _ -> pure . StgAtom . StgAtomVar $ unTag tag
  ExprLet bindings body -> do
    stgBody <- toStg body
    stgBindings <- mapM (\(name, bind) -> case bind of
      lam@(ExprLambda {}) -> do
        let (args, body') = collectLambdas lam
        stgBody' <- toStg body'
        pure $ StgBinding (unName name) [] (map unName args) stgBody'
      _ -> do
        stgBind <- toStg bind
        pure $ StgBinding (unName name) [] [] stgBind) bindings
    pure $ StgLet stgBindings stgBody
  lam@(ExprLambda _ _) -> do
    let (args, body) = collectLambdas lam
    name <- freshName
    stgBody <- toStg body
    pure $ StgLet [StgBinding name [] (map unName args) stgBody]
                  (StgAtom (StgAtomVar name))
  ExprCase scrutinee alts
    | any isLitAlt alts -> toStg $ buildLiteralCase scrutinee litAlts otherAlts
    | otherwise -> do
        (scrutAtom, scrutBinds) <- atomize scrutinee
        stgAlts <- mapM toStgAlt alts
        pure . StgLet scrutBinds $ StgCase scrutAtom stgAlts
    where
      isLitAlt (Alternative (PatternLiteral _) _) = True
      isLitAlt _ = False
      (litAlts, otherAlts) = partition isLitAlt alts

      buildLiteralCase :: Expr -> [CaseAlternative ()] -> [CaseAlternative ()] -> Expr
      buildLiteralCase scrut [] other = ExprCase scrut other
      buildLiteralCase scrut ((Alternative (PatternLiteral lit) body) : rest) other =
        let eqExpr = ExprApplication (ExprApplication (ExprVariable (Name "==")) scrut) (ExprLiteral lit)
        in ExprCase eqExpr
             [ Alternative (PatternConstructor (Tag "True") []) body
             , Alternative (PatternVar (Name "_")) (buildLiteralCase scrut rest other)
             ]
      buildLiteralCase _ _ _ = error "buildLiteralCase: unexpected alternative"
  ExprApplication f a -> do
    (fAtom, fBinds) <- atomize f
    (aAtom, aBinds) <- atomize a
    case fAtom of
      StgAtomVar name ->
        pure . StgLet (fBinds <> aBinds) $ StgApp name [aAtom]
      _ -> error "toStg: function position must be a variable after atomization"
  _ -> error "missing pattern match in toStg"

toStgAlt :: CaseAlternative () -> State Int StgAlt
toStgAlt (Alternative pat body) = do
  stgBody <- toStg body
  let allFieldNames = case pat of
        PatternConstructor _ ps ->
          [ case p of
              PatternVar n -> n
              _ -> Name $ Text.pack "__wild_" <> Text.pack (show i)
          | (i, p) <- zip [(0 :: Int)..] ps
          ]
        _ -> patternNames pat
      bindings = [StgBinding (unName v) [] [] (StgAtom . StgAtomVar $ unName v) | v <- allFieldNames]
      tag = case pat of
        PatternConstructor t _ -> Just t
        _ -> Nothing
  pure $ StgAlt tag bindings stgBody

atomize :: Expr -> State Int (StgAtom, [StgBinding])
atomize = \case
  ExprVariable v -> pure (StgAtomVar (unName v), [])
  ExprLiteral (LiteralInt n) -> pure (StgAtomLit (StgLitInt n), [])
  ExprLiteral (LiteralString s) -> pure (StgAtomLit (StgLitString s), [])
  ExprLiteral (LiteralDouble d) -> pure (StgAtomLit (StgLitDouble d), [])
  ExprConstructor tag _ -> pure (StgAtomVar (unTag tag), [])
  e -> do
    name <- freshName
    stgBody <- toStg e
    pure (StgAtomVar name, [StgBinding name [] [] stgBody])

collectLambdas :: Expr -> ([Name], Expr)
collectLambdas = \case
  ExprLambda x expr ->
    let (xs, body) = collectLambdas expr
    in (x:xs, body)
  e -> ([], e)

annotateFreeVars :: Set StgName -> StgExpr -> StgExpr
annotateFreeVars bound = \case
  StgLet bindings body ->
    let newBound = Set.union bound . Set.fromList $ map stgName bindings
        annotatedBindings = map annotateBinding bindings
    in StgLet annotatedBindings $ annotateFreeVars newBound body
  StgCase atom alts ->
    StgCase atom $ map annotateAlt alts
  other -> other
  where
    annotateBinding binding =
      let localBound = Set.union bound . Set.fromList $ stgArgs binding
          freeVars = Set.toList $ Set.difference (freeVarsExpr localBound $ stgBody binding) bound
      in binding { stgFreeVars = freeVars }

    annotateAlt (StgAlt tag bindings body) =
      let altBound = Set.union bound . Set.fromList $ map stgName bindings
      in StgAlt tag bindings $ annotateFreeVars altBound body

freeVarsExpr :: Set StgName -> StgExpr -> Set StgName
freeVarsExpr bound = \case
  StgAtom atom -> freeVarsAtom atom `Set.difference` bound
  StgApp name args ->
    Set.insert name (foldMap freeVarsAtom args) `Set.difference` bound
  StgLet bindings body ->
    let letBound = Set.fromList (map stgName bindings)
        fvBindings = foldMap
          (\b -> freeVarsExpr (Set.union bound . Set.fromList $ stgArgs b)
                              (stgBody b))
          bindings
        fvBody = freeVarsExpr (Set.union bound letBound) body
    in (fvBindings <> fvBody) `Set.difference` letBound
  StgCase atom alts ->
    freeVarsAtom atom `Set.difference` bound
      <> foldMap f alts
    where
      f (StgAlt _ bindings body) =
        freeVarsExpr (Set.union bound . Set.fromList $ map stgName bindings) body

freeVarsAtom :: StgAtom -> Set StgName
freeVarsAtom = \case
  StgAtomVar name -> Set.singleton name
  StgAtomLit _ -> Set.empty

freshName :: State Int StgName
freshName = do
  n <- get
  put $ n + 1
  pure $ "stg_" <> Text.pack (show n)
