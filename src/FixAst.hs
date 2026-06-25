{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}

module FixAst
  ( fixAst
  , singleExprForm
  )
where

import Language
import Derive (deriveInstances)
import Desugar (desugarProgram)
import Data.List
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as T

{- | This is the initial step when preparing a 'Program'\'s syntax tree

1. Pull out all record accessors from data declarations into top-level functions

2. Generate code from @deriving@ clauses

3. Combine top-level definitions (with multiple pattern matches) by name

4. Ensure all function and data constructor 'Name's are unique

5. Desugar

6. Filter out code that is not reachable from @main@
-}
fixAst :: Program a -> Program a
fixAst =
  filterReachable .
  fixArities .
  desugarProgram .
  checkUniqueness .
  combineFunctions .
  deriveProgram .
  generateRecordAccessors

generateRecordAccessors :: Program a -> Program a
generateRecordAccessors program@Program{..} =
  let accessors = map (fmap (const (error "accessor"))) $ concatMap genAccessorsForDataDecl dataDeclarations
  in program { functions = functions <> accessors }

genAccessorsForDataDecl :: DataDeclaration -> [Function ()]
genAccessorsForDataDecl dd =
  [ let body = AnnExprVariable () (xArg tag fieldIdx)
        numArgs = length $ constructorArgTypes args
        patArgs = [PatternVar (xArg tag i) | i <- [0..numArgs-1]]
        patternArg = PatternConstructor tag patArgs
    in Function () fieldName [patternArg] body
  | (tag, args) <- declarations dd
  , isRecordConstructor args
  , (fieldIdx, fieldName) <- zip [0..] (recordFieldNames args)
  ]
  where
    xArg :: Tag -> Int -> Name
    xArg (Tag t) i = Name $ "x_" <> t <> "_" <> T.pack (show i)

-- generate instance declaration code from `deriving` clauses
deriveProgram :: Program a -> Program a
deriveProgram program@Program{..} =
  let derived = map adjustAnnotation $ concatMap deriveInstances dataDeclarations
      adjustAnnotation instanceDeclaration@InstanceDeclaration{..} =
        instanceDeclaration { instanceMethods = [(name, fmap (const (error "derive")) method) | (name, method) <- instanceMethods] }
  in program { instanceDeclarations = instanceDeclarations <> derived }

-- group functions by name and combine pattern-matching clauses into one
combineFunctions :: Program a -> Program a
combineFunctions program@Program{..} =
  program { functions = concatMap combineGroup $ groupByName functions }

-- allow for multiple definitions (i.e. multiple pattern matches with same function name)
groupByName :: [Function a] -> [[Function a]]
groupByName = Map.elems . Map.fromListWith (flip (<>)) . map (\f -> (name f, [f]))

combineGroup :: [Function a] -> [Function a]
combineGroup [f] = [f]
combineGroup fs@(Function{..} : _) =
  let arity = length args
      varNames = [Name $ "x" <> T.pack (show i) | i <- [1..arity]]
      varPats = map PatternVar varNames
      clauses = [(patArgs, patBody) | Function _ _ patArgs patBody <- fs]
  in [Function annot name varPats (buildClauses annot varNames clauses)]
combineGroup _ = error "invalid input to combineGroup"

buildClauses :: a -> [Name] -> [([Pattern], AnnotatedExpr a)] -> AnnotatedExpr a
buildClauses _ [var] alts =
  AnnExprCase ann (AnnExprVariable ann var)
    [Alternative pat body | ([pat], body) <- flatAlts]
  where
    ann = annotation . snd $ fromMaybe (error "empty case expression") (listToMaybe alts)
    grouped = Map.elems $ Map.fromListWith (<>)
      [ (patternGroupKey p, [([p], body)])
      | ([p], body) <- alts
      ]
    (catchalls, specifics) = partition firstPatIsCatchAll grouped
    flatAlts = concatMap flattenGroup (specifics <> catchalls)
    firstPatIsCatchAll :: [([Pattern], AnnotatedExpr a)] -> Bool
    firstPatIsCatchAll (((pat:_), _):_) = isCatchAllPattern pat
    firstPatIsCatchAll _                = False
    flattenGroup altGroup@(([firstPat], _):_)
      = case firstPat of
          PatternConstructor tag _ ->
            if any (\(pats, _) -> any hasNestedConstructor pats) altGroup
            then
              let PatternConstructor _ innerPats = firstPat
                  numInner = length innerPats
                  freshVars = [Name $ "ufv" <> T.pack (show i) | i <- [0..numInner - 1]]
                  freshPat = [PatternConstructor tag [PatternVar v | v <- freshVars]]
                  innerBodies = [(innerPats', body') | ([PatternConstructor _ innerPats'], body') <- altGroup]
                  innerBody = buildClauses ann freshVars innerBodies
              in [(freshPat, innerBody)]
            else altGroup
          _ -> altGroup
    flattenGroup altGroup = altGroup

buildClauses annot (var:vars) alts =
  AnnExprCase annot (AnnExprVariable annot var)
    [Alternative pat (buildClauses annot vars subAlts) | (pat, subAlts) <- specifics <> catchalls]
  where
    grouped = Map.elems $ Map.fromListWith
      (\(p1, s1) (p2, s2) -> (chooseRepresentative p1 p2, s1 <> s2))
      [ (patternGroupKey p, (p, [(pats, body)])) | (p:pats, body) <- alts]
    (catchalls, specifics) = partition (isCatchAllPattern . fst) grouped

buildClauses _ _ _ = error "unhandled build clauses"

patternGroupKey :: Pattern -> PatternGroupKey
patternGroupKey PatternWildcard = CatchAllKey
patternGroupKey (PatternVar _) = CatchAllKey
patternGroupKey (PatternLiteral l) = LiteralKey (T.pack $ show l)
patternGroupKey (PatternConstructor t _) = ConstructorKey t
patternGroupKey (PatternRecord t _) = ConstructorKey t
patternGroupKey (PatternRecordWildcard t) = ConstructorKey t

isCatchAllPattern :: Pattern -> Bool
isCatchAllPattern PatternWildcard = True
isCatchAllPattern (PatternVar _) = True
isCatchAllPattern _ = False

hasNestedConstructor :: Pattern -> Bool
hasNestedConstructor (PatternConstructor _ inner) = any isConstructor inner
  where isConstructor (PatternConstructor _ _) = True
        isConstructor _ = False
hasNestedConstructor _ = False

chooseRepresentative :: Pattern -> Pattern -> Pattern
chooseRepresentative p1 p2 = case (p1, p2) of
  (PatternVar _, _) -> p1
  (_, PatternVar _) -> p2
  _ -> p1

data PatternGroupKey = CatchAllKey | LiteralKey Text | ConstructorKey Tag
  deriving (Eq, Ord)

{- | Convert a 'Program' to a single 'Expr'

The single-expression form is created by letting all other top-level functions exist as definitions in the body of @main@:

@
let topLevelFunction1 = x1
    topLevelFunction2 = x2
    ...
in main
@
-}
singleExprForm :: Program a -> AnnotatedExpr a
singleExprForm program =
  case partition (\f -> name f == Name "main") (functions program) of
    ([], _) -> error "Couldn't find `main` function"
    ([main], otherFunctions) -> foldl' toSingle (body main) otherFunctions
    _ -> error "two or more `main` functions exist"

toSingle :: AnnotatedExpr a -> Function a -> AnnotatedExpr a
toSingle expr func@Function{..} = AnnExprLet (annotation expr) [(name, toNestedLambdas func)] expr

toNestedLambdas :: Function a -> AnnotatedExpr a
toNestedLambdas Function{..} =
  foldr (patternToLambda annot) body args

-- FIX ARITIES --

fixArities :: Program a -> Program a
fixArities program@Program{..} = program
  { functions = map (fixFunctionArities dataDeclarations) functions
  , instanceDeclarations = map (fixInstanceArities dataDeclarations) instanceDeclarations
  }

fixInstanceArities :: [DataDeclaration] -> InstanceDeclaration a -> InstanceDeclaration a
fixInstanceArities datas inst@InstanceDeclaration{..} =
  inst { instanceMethods = [(n, fixExprArities datas m) | (n, m) <- instanceMethods] }

fixFunctionArities :: [DataDeclaration] -> Function a -> Function a
fixFunctionArities datas func@Function{..} =
  func { body = fixExprArities datas body }

fixExprArities :: [DataDeclaration] -> AnnotatedExpr a -> AnnotatedExpr a
fixExprArities _ e@(AnnExprVariable _ _) = e
fixExprArities _ e@(AnnExprLiteral _ _) = e
fixExprArities datas (AnnExprApplication a f x) = AnnExprApplication a (fixExprArities datas f) (fixExprArities datas x)
fixExprArities datas (AnnExprLet a bindings body) =
  AnnExprLet a [(name, fixExprArities datas binding) | (name, binding) <- bindings] (fixExprArities datas body)
fixExprArities datas (AnnExprConstructor a tag _) = AnnExprConstructor a tag $ lookupTag datas tag
fixExprArities datas (AnnExprLambda a name expr) = AnnExprLambda a name (fixExprArities datas expr)
fixExprArities datas (AnnExprCase a expr alters) = AnnExprCase a (fixExprArities datas expr) $ map fixAlt alters
  where fixAlt (Alternative pat body) = Alternative pat $ fixExprArities datas body


-- UNIQUENESS --

checkUniqueness :: Program a -> Program a
checkUniqueness = checkUniqueConstructors . checkUniqueFunctions

checkUniqueFunctions :: Program a -> Program a
checkUniqueFunctions program@Program{..} =
  case findDuplicate Set.empty $ map name functions of
    Nothing -> program
    Just (Name name) -> error $ "Duplicate function: " <> T.unpack name

checkUniqueConstructors :: Program a -> Program a
checkUniqueConstructors program@Program{..} =
  case findDuplicate Set.empty . map fst $ concatMap declarations dataDeclarations of
    Nothing -> program
    Just (Tag tag) -> error $ "Duplicate constructor: " <> T.unpack tag

findDuplicate :: Ord a => Set a -> [a] -> Maybe a
findDuplicate _ [] = Nothing
findDuplicate seen (x:xs) =
  if x `Set.member` seen
  then Just x
  else findDuplicate (Set.insert x seen) xs

-- REACHABILITY --

filterReachable :: Program a -> Program a
filterReachable program@Program{..}
  | Name "main" `Set.notMember` functionNames = program
  | otherwise = program
      { functions = filter ((`Set.member` live) . name) functions
      , typeSignatures = filter (\(name, _) -> name `Set.member` live) typeSignatures
      }
  where
    functionNames = Set.fromList $ map name functions
    live = until (\s -> step s == s) step $ Set.singleton (Name "main")
    step s = s `Set.union` Set.unions (map (refs Set.empty . body) $ filter ((`Set.member` s) . name) functions)
    refs :: Set Name -> AnnotatedExpr a -> Set Name
    refs bound (AnnExprVariable _ name)
      | name `Set.member` functionNames && name `Set.notMember` bound = Set.singleton name
      | otherwise = Set.empty
    refs bound (AnnExprApplication _ f x) = refs bound f `Set.union` refs bound x
    refs bound (AnnExprLet _ bindings body) =
      let bnd = Set.union bound (Set.fromList (map fst bindings))
      in Set.unions (map (refs bnd . snd) bindings) `Set.union` refs bnd body
    refs bound (AnnExprLambda _ n expr) = refs (Set.insert n bound) expr
    refs bound (AnnExprCase _ scrutinee alts) =
      refs bound scrutinee `Set.union`
        Set.unions [refs (Set.union bound (Set.fromList (patternNames pat))) body
                   | Alternative pat body <- alts]
    refs _ _ = Set.empty

