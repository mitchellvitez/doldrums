{-# LANGUAGE MultilineStrings #-}

module LLVM
  ( runLLVM
  , compileLLVM
  )
where

import STG
import Language
import Control.Monad (when)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (createDirectoryIfMissing, doesFileExist, getModificationTime)
import System.Exit (ExitCode(..))
import System.IO.Temp (createTempDirectory)
import System.Process (readProcessWithExitCode)

-- | take LLVM IR, assemble, link against the Rust runtime,
-- run the binary, and return the program's output
runLLVM :: Text -> IO Text
runLLVM llvmModuleText = do
  let topLevelBuildDir = "doldrums-build"
  createDirectoryIfMissing True topLevelBuildDir
  buildDir <- createTempDirectory topLevelBuildDir "build"
  let llPath  = buildDir <> "/program.ll"
      objPath = buildDir <> "/program.o"
      binPath = buildDir <> "/program"
      rtObj   = topLevelBuildDir <> "/libruntime.a"

  TIO.writeFile llPath llvmModuleText

  (exitCode1, output1, error1) <- readProcessWithExitCode "clang"
    ["-c", llPath, "-o", objPath, "-Wno-override-module"] ""
  when (exitCode1 /= ExitSuccess) $
    error $ "LLVM assembly failed:\n" <> error1 <> "\n" <> output1

  runtimeObjStale <- shouldRebuild "runtime.rs" rtObj
  when runtimeObjStale $ do
    (exitCode2, _, error2) <- readProcessWithExitCode "rustc"
      ["runtime.rs", "--crate-type", "staticlib", "-o", rtObj, "-O"] ""
    when (exitCode2 /= ExitSuccess) $
      error $ "Runtime compilation failed: " <> error2

  (exitCode3, _, error3) <- readProcessWithExitCode "clang"
    [objPath, rtObj, "-o", binPath] ""
  when (exitCode3 /= ExitSuccess) $
    error $ "Linking failed:\n" <> error3

  (exitCode4, output, error4) <- readProcessWithExitCode binPath [] ""
  when (exitCode4 /= ExitSuccess) $
    error $ "Runtime error:\n" <> error4 <> "\n\noutput was:\n"

  pure $ T.pack output

shouldRebuild :: FilePath -> FilePath -> IO Bool
shouldRebuild src dst = do
  srcExists <- doesFileExist src
  dstExists <- doesFileExist dst
  if not srcExists then pure False
  else if not dstExists then pure True
  else do
    srcTime <- getModificationTime src
    dstTime <- getModificationTime dst
    pure (srcTime > dstTime)

-- | compile STG to LLVM IR, as plain Text
compileLLVM :: StgExpr -> [DataDeclaration] -> Text
compileLLVM stg dataDecls =
  let
    consMap = buildConstructorMap dataDecls
    strings = collectStrings stg <> collectConstructorNames consMap
    strTable = buildStringTable strings
    allBnds = collectAllBindings stg
    extraNames = collectExtraNames stg
    noThunkNames = extraNames
    bodyExpr = stripLets stg
    bnds = dedupByName $ filterReachable bodyExpr allBnds
    nameMap = buildNameMap bnds extraNames
    bindingArities = Map.fromList
      [ (stgName b, length (stgArgs b))
      | b <- bnds
      , not (null (stgArgs b))
      ]
    thunkBodyMap  = Map.fromList
      [ (stgName b, stgBody b)
      | b <- bnds
      , null (stgArgs b)
      ]
  in T.unlines $ concat
    [ [header]
    , [externDecls]
    , map (genStrConst strTable) $ Set.toList strings
    , [""]
    , map (\b -> compileBinding b strTable nameMap consMap extraNames thunkBodyMap) bnds
    , [compileBodyFunc bodyExpr strTable nameMap consMap thunkBodyMap bnds]
    , [entryPoint nameMap bindingArities noThunkNames bnds]
    , [mainFunc]
    ]

type StringTable = Map Text Text

type NameMap = Map Text Text

type ConstructorMap = Map Text (Int, Arity, Int)

collectConstructorNames :: ConstructorMap -> Set Text
collectConstructorNames = Map.keysSet

dedupByName :: [StgBinding] -> [StgBinding]
dedupByName = Map.elems . Map.fromList . map (\b -> (stgName b, b)) . reverse

filterReachable :: StgExpr -> [StgBinding] -> [StgBinding]
filterReachable body allBnds =
  filter (\b -> stgName b `Set.member` live) allBnds
  where
    names = Set.fromList (map stgName allBnds)
    start = usedNames names body
    step s = s `Set.union` Set.unions
      [ usedNames names (stgBody b)
      | b <- allBnds
      , stgName b `Set.member` s
      ]
    live = until (\s -> step s == s) step start

    usedNames ns = \case
      StgAtom a -> usedNamesAtom ns a
      StgApp n as -> Set.insert n $ foldMap (usedNamesAtom ns) as
      StgLet bs b' -> foldMap (usedNames ns . stgBody) bs <> usedNames ns b'
      StgCase a alts -> usedNamesAtom ns a <> foldMap f alts
      where
        f (StgAlt _ bs b') = foldMap (usedNames ns . stgBody) bs <> usedNames ns b'
    usedNamesAtom ns = \case
      StgAtomVar n -> if n `Set.member` ns then Set.singleton n else Set.empty
      _            -> Set.empty

header :: Text
header = T.pack """
; ModuleID = 'doldrums'
target triple = "arm64-apple-macosx15.0.0"
%Value = type { i64, i64, i64, i64 }
"""

externDecls :: Text
externDecls = T.pack """
; construct Doldrums `Value`s on the heap
declare %Value* @doldrums_int(i64)
declare %Value* @doldrums_double(i64)
declare %Value* @doldrums_string(i8*, i64)
declare %Value* @doldrums_unit()
declare %Value* @doldrums_constructor(i64, i64, i64, i8*)
declare %Value* @doldrums_thunk(%Value* (%Value**)*, i64, %Value**)
declare %Value* @doldrums_function(%Value* (%Value**)*, i64, i64, %Value**)

; env management
declare %Value** @allocate_environment(i64)
declare %Value** @extend_environment(%Value**, i64, %Value*)

; typeclass dispatch
declare %Value* @type_id(%Value*)

; evaluation
declare %Value* @force(%Value*)
declare %Value* @apply(%Value*, %Value*)

; primitives
declare %Value* @primitive_add_num(%Value*)
declare %Value* @primitive_subtract_num(%Value*)
declare %Value* @primitive_multiply_num(%Value*)
declare %Value* @primitive_divide_num(%Value*)
declare %Value* @primitive_eq_num(%Value*)
declare %Value* @primitive_neq_num(%Value*)
declare %Value* @primitive_compare_num(%Value*)
declare %Value* @primitive_putStrLn(%Value*)
declare %Value* @primitive_print(%Value*)
declare %Value* @primitive_show(%Value*)
declare %Value* @primitive_append_string(%Value*)
declare %Value* @primitive_lines(%Value*)
declare %Value* @primitive_words(%Value*)
declare %Value* @primitive_floor(%Value*)
declare %Value* @primitive_ceiling(%Value*)
declare %Value* @primitive_pure_io(%Value*)
declare %Value* @primitive_unlines(%Value*)
declare %Value* @primitive_unwords(%Value*)
declare %Value* @primitive_round(%Value*)

"""

buildConstructorMap :: [DataDeclaration] -> ConstructorMap
buildConstructorMap decls =
  Map.fromList
    [ (unTag tag, (fromIntegral idx, arity, 100 + typeIdx))
    | (typeIdx, dd) <- zip [(0 :: Int) ..] decls
    , ((tag, args), idx) <- zip (declarations dd) [(0 :: Int) ..]
    , let arity = Arity (length (constructorArgTypes args))
    ]

buildStringTable :: Set Text -> StringTable
buildStringTable strs = Map.fromList
  [ (s, ".str_" <> T.pack (show (i :: Int)))
  | (i, s) <- zip [(0 :: Int)..] (Set.toList strs)
  ]

{- e.g.
.str_0 = private unnamed_addr constant [6 x i8] c"hello\00"
-}
genStrConst :: StringTable -> Text -> Text
genStrConst table s =
  "@" <> label <> " = private unnamed_addr constant [" <> T.pack (show len) <> " x i8] c\"" <> escapeLLVM s <> "\\00\""
  where
    label = table Map.! s
    len = T.length s + 1

escapeLLVM :: Text -> Text
escapeLLVM = T.concatMap escapeChar

escapeChar :: Char -> Text
escapeChar '\\' = "\\\\"
escapeChar '"'  = "\\22"
escapeChar '\n' = "\\0A"
escapeChar '\r' = "\\0D"
escapeChar '\t' = "\\09"
escapeChar c
  | fromEnum c < 32 || fromEnum c > 126 = "\\" <> T.pack (show $ fromEnum c)
  | otherwise = T.singleton c

collectStrings :: StgExpr -> Set Text
collectStrings = \case
  StgAtom a -> collectStringsAtom a
  StgApp _ as -> foldMap collectStringsAtom as
  StgLet bs b -> foldMap (collectStrings . stgBody) bs <> collectStrings b
  StgCase a alts -> collectStringsAtom a <> foldMap f alts
  where
    f (StgAlt _ bs b) = foldMap (collectStrings . stgBody) bs <> collectStrings b

collectStringsAtom :: StgAtom -> Set Text
collectStringsAtom = \case
  StgAtomLit (StgLitString s) -> Set.singleton s
  _ -> Set.empty

stripLets :: StgExpr -> StgExpr
stripLets (StgLet _ b) = stripLets b
stripLets other = other

collectAllBindings :: StgExpr -> [StgBinding]
collectAllBindings = \case
  StgLet bs b -> bs <> foldMap (collectAllBindings . stgBody) bs <> collectAllBindings b
  StgCase _ alts -> foldMap (\(StgAlt _ _ b) -> collectAllBindings b) alts
  _ -> []

collectExtraNames :: StgExpr -> Set Text
collectExtraNames = \case
  StgLet bs b ->
       Set.fromList (concatMap stgArgs bs)
    <> foldMap (collectExtraNames . stgBody) bs
    <> collectExtraNames b
  StgCase _ alts ->
       Set.fromList (concatMap (\case StgAlt _ bs _ -> map stgName bs) alts)
    <> foldMap (\(StgAlt _ _ b) -> collectExtraNames b) alts
  StgAtom _ -> Set.empty
  StgApp _ _ -> Set.empty

buildNameMap :: [StgBinding] -> Set Text -> NameMap
buildNameMap bnds extraNames =
  Map.fromList (bindingNames <> extraEntries)
  where
    bindingNames = [(stgName b, "\"doldrums_val_" <> stgName b <> "\"") | b <- bnds]
    extraEntries = [(n, "\"doldrums_val_" <> n <> "\"") | n <- Set.toList extraNames]

sanitize :: Text -> Text
sanitize = T.map $ \c -> if c == '\'' then 'p' else if c /= '_' && not (isAlphaNum c) then '_' else c
  where
    isAlphaNum c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')

{- e.g.
define %Value* @stg_body_foo(%Value** %env) {
entry:
  %arg_val_0 = load %Value*, %Value** %arg_ptr_0
  %forced_arg_0 = call %Value* @force(%Value* %arg_val_0)
  ...
  ret %Value* %result
-}
compileBinding :: StgBinding -> StringTable -> NameMap -> ConstructorMap -> Set Text -> Map Text StgExpr -> Text
compileBinding bnd strTable nameMap consMap _extraNames thunkBodyMap =
  T.unlines
    [ "define %Value* @" <> funcLabel <> "(%Value** %env) {"
    , "entry:"
    , preamble
    , bodyWithRestores
    , "}"
    , ""
    ]
  where
    name = stgName bnd
    sname = sanitize name
    funcLabel = "\"stg_body_" <> sname <> "\""
    args = stgArgs bnd
    isThunk = null args
    argGlobs = Set.fromList [ nameMap Map.! arg | arg <- args ]
    allClosureVars = if not isThunk then Set.empty else freeVarsExpr Set.empty $ stgBody bnd
    closureVarList = [ v | v <- Set.toList allClosureVars, v `Map.member` nameMap ]
    loadFreeVars =
      if not isThunk then ""
      else T.unlines $ concat
        [ [ "  %fv_ptr_" <> T.pack (show i) <> " = getelementptr inbounds %Value*, %Value** %env, i64 " <> T.pack (show i)
          , "  %fv_val_" <> T.pack (show i) <> " = load %Value*, %Value** %fv_ptr_" <> T.pack (show i)
          , "  store %Value* %fv_val_" <> T.pack (show i) <> ", %Value** @" <> nameMap Map.! fv
          ]
        | (i, fv) <- zip [(0 :: Int)..] closureVarList
        ]
    argGlobList = Set.toList argGlobs
    globalRegName g = "%old_" <> T.filter (/= '"') g
    oldSaves = if isThunk || null argGlobList
      then ""
      else T.unlines
        [ "  " <> globalRegName g <> " = load %Value*, %Value** @" <> g
        | g <- argGlobList
        ]
    oldRestoresText = ""
    argLoads =
      if isThunk then []
      else concat
        [ [ "  %arg_ptr_" <> T.pack (show i) <> " = getelementptr inbounds %Value*, %Value** %env, i64 " <> T.pack (show i)
          , "  %arg_val_" <> T.pack (show i) <> " = load %Value*, %Value** %arg_ptr_" <> T.pack (show i)
          ]
        | (i, _) <- zip [(0 :: Int) ..] args
        ]
    argForces =
      if isThunk then []
      else concat
        [ let
            priorArgGlobs = Set.fromList [ nameMap Map.! a | a <- take i args ]
            priorArgGlobList = Set.toList priorArgGlobs
            curGlobal = nameMap Map.! argName
          in
            if null priorArgGlobList
            then
              [ "  %forced_arg_" <> T.pack (show i) <> " = call %Value* @force(%Value* %arg_val_" <> T.pack (show i) <> ")"
              , "  store %Value* %forced_arg_" <> T.pack (show i) <> ", %Value** @" <> curGlobal
              ]
            else
              let sfx = T.pack (show i)
                  curRegs = [ "%cur_" <> sfx <> "_" <> T.pack (show j) | j <- [0..length priorArgGlobList - 1] ]
                  curSaves = T.unlines
                    [ "  " <> reg <> " = load %Value*, %Value** @" <> g
                    | (reg, g) <- zip curRegs priorArgGlobList
                    ]
                  tempRestores = T.unlines
                    [ "  store %Value* " <> globalRegName g <> ", %Value** @" <> g
                    | g <- priorArgGlobList
                    ]
                  curRestores = T.unlines
                    [ "  store %Value* " <> reg <> ", %Value** @" <> g
                    | (reg, g) <- zip curRegs priorArgGlobList
                    ]
              in
                [ curSaves
                , tempRestores
                , "  %forced_arg_" <> T.pack (show i) <> " = call %Value* @force(%Value* %arg_val_" <> T.pack (show i) <> ")"
                , "  store %Value* %forced_arg_" <> T.pack (show i) <> ", %Value** @" <> curGlobal
                , curRestores
                ]
        | (i, argName) <- zip [(0 :: Int) ..] args
        ]
    loadArgs = if isThunk then "" else T.unlines (argLoads <> argForces)
    bodyText = compileBody (stgBody bnd) strTable nameMap consMap "" argGlobs thunkBodyMap
    bodyWithRestores =
      if isThunk || null argGlobList then bodyText
      else
        let
          (beforeInclRet, afterRet) = T.breakOnEnd "ret " bodyText
          (beforeOnly, retLine) = T.breakOnEnd "\n" (T.stripEnd beforeInclRet)
        in beforeOnly <> oldRestoresText <> "\n" <> retLine <> " " <> afterRet
    preamble = if isThunk then loadFreeVars else oldSaves <> "\n" <> loadArgs

{- e.g.
define %Value* @stg_body__entry(%Value** %env) {
entry:
  %env_reset_foo = call %Value** @allocate_environment(i64 1)
  %t_reset_foo = call %Value* @doldrums_thunk(%Value* (%Value**)* @"stg_body_foo", i64 1, %Value** %env_reset_foo)
  store %Value* %t_reset_foo, %Value** @"doldrums_val_foo"
  %result = call %Value* @stg_body__entry(%Value** %env)
  ret %Value* %result
}
-}
compileBodyFunc :: StgExpr -> StringTable -> NameMap -> ConstructorMap -> Map Text StgExpr -> [StgBinding] -> Text
compileBodyFunc bodyExpr strTable nameMap consMap _thunkBodyMap bnds =
  let thunkBnds = [b | b <- bnds, null (stgArgs b)]
      thunkResets = T.unlines $ concat
        [ let sname = sanitize (stgName b)
              fvSet = freeVarsExpr Set.empty (stgBody b)
              allVars = [v | v <- Set.toList fvSet, v `Map.member` nameMap]
              totalFvs = length allVars
              hasFvs = totalFvs > 0
              envAlloc = if hasFvs
                then [ "  %env_reset_" <> sname <> " = call %Value** @allocate_environment(i64 " <> T.pack (show totalFvs) <> ")" ]
                else []
              envStores = concat
                [ [ "  %env_reset_ptr_" <> sname <> "_" <> T.pack (show i) <> " = getelementptr inbounds %Value*, %Value** %env_reset_" <> sname <> ", i64 " <> T.pack (show i)
                  , "  %fv_reset_load_" <> sname <> "_" <> T.pack (show i) <> " = load %Value*, %Value** @" <> nameMap Map.! fv
                  , "  store %Value* %fv_reset_load_" <> sname <> "_" <> T.pack (show i) <> ", %Value** %env_reset_ptr_" <> sname <> "_" <> T.pack (show i)
                  ]
                | (i, fv) <- zip [(0 :: Int) ..] allVars
                ]
              envArg = if hasFvs then "%env_reset_" <> sname else "%env"
          in envAlloc ++ envStores ++
             [ "  %t_reset_" <> sname <> " = call %Value* @doldrums_thunk(%Value* (%Value**)* @\"stg_body_" <> sname <> "\", i64 " <> T.pack (show totalFvs) <> ", %Value** " <> envArg <> ")"
             , "  store %Value* %t_reset_" <> sname <> ", %Value** @" <> nameMap Map.! stgName b
             ]
        | b <- thunkBnds
        ]
  in T.unlines
    [ "define %Value* @stg_body__entry(%Value** %env) {"
    , "entry:"
    , thunkResets
    , compileBody bodyExpr strTable nameMap consMap "" Set.empty Map.empty
    , "}"
    , ""
    ]

compileBody :: StgExpr -> StringTable -> NameMap -> ConstructorMap -> Text -> Set Text -> Map Text StgExpr -> Text
compileBody expr strTable nameMap consMap suffix localGlobs thunkBodyMap = case expr of
  StgAtom atom ->
    compileAtom ("result" <> suffix) atom strTable nameMap consMap
    <> "\n  ret %Value* %result" <> suffix
  StgApp fnName atoms
    | Just rtName <- Map.lookup fnName primitives ->
        compilePrimApp rtName atoms strTable nameMap consMap suffix
    | fnName `Map.member` nameMap ->
        compileStgApp fnName atoms strTable nameMap consMap suffix localGlobs thunkBodyMap
    | fnName `Map.member` consMap ->
        compileConsApp fnName atoms strTable nameMap consMap suffix localGlobs thunkBodyMap
    | otherwise ->
        error $ "Unknown function referenced in STG: " <> T.unpack fnName
  StgLet bindings body ->
    let
      thunkBnds = [b | b <- bindings, null (stgArgs b)]
      funcBnds  = [b | b <- bindings, not (null (stgArgs b))]
      letNames = Set.fromList (map stgName thunkBnds)

      orderedClosureVars bodyExpr =
        let freeVarNames = Set.toList (freeVarsExpr Set.empty bodyExpr)
            allVars = [ v | v <- freeVarNames, v `Map.member` nameMap ]
            siblingIndices = [i | (i, v) <- zip [(0 :: Int) ..] allVars, v `Set.member` letNames]
        in (allVars, siblingIndices)

      genThunkInit b =
        let sname = sanitize (stgName b)
            (allVars, siblingIndices) = orderedClosureVars (stgBody b)
            totalFvs = length allVars
            hasFvs = totalFvs > 0
            siblingSet = Set.fromList siblingIndices

            envAlloc = if hasFvs
              then [ "  %env_" <> sname <> " = call %Value** @allocate_environment(i64 " <> T.pack (show totalFvs) <> ")" ]
              else []

            envStores = concat
              [ [ "  %env_ptr_" <> sname <> "_" <> T.pack (show i) <> " = getelementptr inbounds %Value*, %Value** %env_" <> sname <> ", i64 " <> T.pack (show i)
                , "  %fv_load_" <> sname <> "_" <> T.pack (show i) <> " = load %Value*, %Value** @" <> nameMap Map.! fv
                , "  store %Value* %fv_load_" <> sname <> "_" <> T.pack (show i) <> ", %Value** %env_ptr_" <> sname <> "_" <> T.pack (show i)
                ]
              | (i, fv) <- zip [(0 :: Int) ..] allVars
              , i `Set.notMember` siblingSet
              ]

            envArg = if hasFvs
              then "%env_" <> sname
              else "null"
            thunkCreate =
              [ "  %t_" <> sname <> " = call %Value* @doldrums_thunk(%Value* (%Value**)* @\"stg_body_" <> sname <> "\", i64 " <> T.pack (show totalFvs) <> ", %Value** " <> envArg <> ")"
              , "  store %Value* %t_" <> sname <> ", %Value** @" <> nameMap Map.! stgName b
              ]

            fixups = concat
              [ [ "  %fix_ptr_" <> sname <> "_" <> T.pack (show i) <> " = getelementptr inbounds %Value*, %Value** %env_" <> sname <> ", i64 " <> T.pack (show i)
                , "  %fix_load_" <> sname <> "_" <> T.pack (show i) <> " = load %Value*, %Value** @" <> nameMap Map.! fv
                , "  store %Value* %fix_load_" <> sname <> "_" <> T.pack (show i) <> ", %Value** %fix_ptr_" <> sname <> "_" <> T.pack (show i)
                ]
              | (i, fv) <- zip [(0 :: Int) ..] allVars
              , i `Set.member` siblingSet
              ]

        in (envAlloc, envStores, thunkCreate, fixups)

      thunkPhaseData = map genThunkInit thunkBnds
      allEnvAlloc    = concatMap (\(a,_,_,_) -> a) thunkPhaseData
      allEnvStores   = concatMap (\(_,b,_,_) -> b) thunkPhaseData
      allThunkCreate = concatMap (\(_,_,c,_) -> c) thunkPhaseData
      allFixups      = concatMap (\(_,_,_,d) -> d) thunkPhaseData
      thunkInit = concat [allEnvAlloc, allEnvStores, allThunkCreate, allFixups]

      funcInit = concat
        [ [ "  %t_" <> sname <> " = call %Value* @doldrums_function(%Value* (%Value**)* @\"stg_body_" <> sname <> "\", i64 " <> T.pack (show (length (stgArgs b))) <> ", i64 0, %Value** null)"
          , "  store %Value* %t_" <> sname <> ", %Value** @" <> nameMap Map.! stgName b
          ]
        | b <- funcBnds
        , let sname = sanitize (stgName b)
        ]
      newGlobs = Set.fromList [ nameMap Map.! stgName b | b <- bindings, stgName b `Map.member` nameMap ]
      extendedGlobs = localGlobs `Set.union` newGlobs
      letComment = if null thunkInit && null funcInit then "" else "; Let bindings\n"
    in T.unlines (letComment : (thunkInit ++ funcInit))
       <> "\n" <> compileBody body strTable nameMap consMap suffix extendedGlobs thunkBodyMap
  StgCase scrutAtom alts ->
    compileCase scrutAtom alts strTable nameMap consMap suffix localGlobs thunkBodyMap

primitives :: Map Text Text
primitives = Map.fromList
  [ ("+", "primitive_add_num")
  , ("-", "primitive_subtract_num")
  , ("*", "primitive_multiply_num")
  , ("/", "primitive_divide_num")
  , ("==", "primitive_eq_num")
  , ("/=", "primitive_neq_num")
  , ("compare", "primitive_compare_num")
  , ("putStrLn", "primitive_putStrLn")
  , ("print", "primitive_print")
  , ("show", "primitive_show")
  , ("<>", "primitive_append_string")
  , ("lines", "primitive_lines")
  , ("words", "primitive_words")
  , ("floor", "primitive_floor")
  , ("ceiling", "primitive_ceiling")
  , ("pure", "primitive_pure_io")
  , ("unlines", "primitive_unlines")
  , ("unwords", "primitive_unwords")
  , ("round", "primitive_round")
  , ("__type_id__", "type_id")
  ]

{- e.g.
%arg0 = load %Value*, %Value** @"doldrums_val_x"
%result0 = call %Value* @primitive_add_num(%Value* %arg0)
ret %Value* %result0
-}
compilePrimApp :: Text -> [StgAtom] -> StringTable -> NameMap -> ConstructorMap -> Text -> Text
compilePrimApp rtName atoms strTable nameMap consMap suffix = case atoms of
  [a] ->
    T.unlines
      [ compileAtom ("arg" <> suffix) a strTable nameMap consMap
      , "  %result" <> suffix <> " = call %Value* @" <> rtName <> "(%Value* %arg" <> suffix <> ")"
      , "  ret %Value* %result" <> suffix
      ]
  _ -> error $ "Primitive expects 1 argument, got " <> show (length atoms)

wrapWithSaveRestore :: Text -> Set Text -> Text -> Text
wrapWithSaveRestore suffix localGlobs body =
  let globList = Set.toList localGlobs
  in if null globList
     then body
     else
       let savedRegs = [ "%saved_" <> suffix <> "_" <> T.pack (show i) | i <- [0..length globList - 1] ]
           saves = T.unlines
             [ "  " <> reg <> " = load %Value*, %Value** @" <> g
             | (reg, g) <- zip savedRegs globList
             ]
           restores = T.unlines
             [ "  store %Value* " <> reg <> ", %Value** @" <> g
             | (reg, g) <- zip savedRegs globList
             ]
           (beforeInclRet, afterRet) = T.breakOnEnd "ret " body
           (beforeOnly, retLine) = T.breakOnEnd "\n" (T.stripEnd beforeInclRet)
        in saves <> "\n" <> beforeOnly <> restores <> "\n" <> retLine <> " " <> afterRet

{- e.g.
%fn0 = load %Value*, %Value** @"doldrums_val_f"
%result0 = call %Value* @force(%Value* %fn0)
ret %Value* %result0
-}
compileStgApp :: Text -> [StgAtom] -> StringTable -> NameMap -> ConstructorMap -> Text -> Set Text -> Map Text StgExpr -> Text
compileStgApp fnName atoms strTable nameMap consMap suffix localGlobs _thunkBodyMap = case atoms of
  [] ->
    wrapWithSaveRestore suffix localGlobs $ T.unlines
      [ "  %fn" <> suffix <> " = load %Value*, %Value** @" <> global
      , "  %result" <> suffix <> " = call %Value* @force(%Value* %fn" <> suffix <> ")"
      , "  ret %Value* %result" <> suffix
      ]
  [a] ->
    wrapWithSaveRestore suffix localGlobs $ T.unlines
      [ compileAtom ("arg" <> suffix) a strTable nameMap consMap
      , "  %fn" <> suffix <> " = load %Value*, %Value** @" <> global
      , "  %result" <> suffix <> " = call %Value* @apply(%Value* %fn" <> suffix <> ", %Value* %arg" <> suffix <> ")"
      , "  ret %Value* %result" <> suffix
      ]
  _ -> error "Multi-arg StgApp not yet supported"
  where
    global = nameMap Map.! fnName

{- e.g.
%cons0 = call %Value* @doldrums_constructor(i64 1, i64 2, i64 100, i8* getelementptr inbounds ([4 x i8], [4 x i8]* @.str_0, i64 0, i64 0))
%result0 = call %Value* @apply(%Value* %cons0, %Value* %arg0)
ret %Value* %result0
-}
compileConsApp :: Text -> [StgAtom] -> StringTable -> NameMap -> ConstructorMap -> Text -> Set Text -> Map Text StgExpr -> Text
compileConsApp fnName atoms strTable nameMap consMap suffix localGlobs _thunkBodyMap =
  let (consTag, Arity arity, typeTag) = consMap Map.! fnName
      label = strTable Map.! fnName
      len = T.length fnName
      mkCons = "  %cons" <> suffix <> " = call %Value* @doldrums_constructor(i64 " <> T.pack (show consTag) <> ", i64 " <> T.pack (show arity) <> ", i64 " <> T.pack (show typeTag) <> ", i8* getelementptr inbounds ([" <> T.pack (show (len+1)) <> " x i8], [" <> T.pack (show (len+1)) <> " x i8]* @" <> label <> ", i64 0, i64 0))"
  in case atoms of
    [] -> T.unlines
      [ mkCons
      , "  ret %Value* %cons" <> suffix
      ]
    [a] ->
      wrapWithSaveRestore suffix localGlobs $ T.unlines
        [ compileAtom ("arg" <> suffix) a strTable nameMap consMap
        , mkCons
        , "  %result" <> suffix <> " = call %Value* @apply(%Value* %cons" <> suffix <> ", %Value* %arg" <> suffix <> ")"
        , "  ret %Value* %result" <> suffix
        ]
    _ -> error "Multi-arg constructor application not yet supported"

{- e.g.
%scrut0 = load %Value*, %Value** @"doldrums_val_x"
%scrut_f0 = call %Value* @force(%Value* %scrut0)
%scrut_val0 = load %Value, %Value* %scrut_f0
%scrut_tag_raw0 = extractvalue %Value %scrut_val0, 1
switch i64 %scrut_tag0, label %else0 [i64 1, label %alt_Just0]
-}
compileCase :: StgAtom -> [StgAlt] -> StringTable -> NameMap -> ConstructorMap -> Text -> Set Text -> Map Text StgExpr -> Text
compileCase scrutAlts alts strTable nameMap consMap suffix localGlobs thunkBodyMap =
  let globList = Set.toList localGlobs
      (saves, restores) = if null globList
        then ([], [])
        else
          let savedRegs = [ "%saved_case_" <> suffix <> "_" <> T.pack (show i) | i <- [0..length globList - 1] ]
          in ( [ "  " <> reg <> " = load %Value*, %Value** @" <> g | (reg, g) <- zip savedRegs globList ]
             , [ "  store %Value* " <> reg <> ", %Value** @" <> g | (reg, g) <- zip savedRegs globList ]
             )
  in T.unlines $ concat
    [ [ "; Case expression" ]
    , T.lines (compileAtom ("scrut" <> suffix) scrutAlts strTable nameMap consMap)
    , saves
    , [ "  %scrut_f" <> suffix <> " = call %Value* @force(%Value* %scrut" <> suffix <> ")"
      ]
    , restores
    , [ "  %scrut_val" <> suffix <> " = load %Value, %Value* %scrut_f" <> suffix
      , "  %scrut_tag_raw" <> suffix <> " = extractvalue %Value %scrut_val" <> suffix <> ", 1"
      , "  %scrut_tag" <> suffix <> " = and i64 %scrut_tag_raw" <> suffix <> ", 4294967295"
      ]
    , caseAlts
    ]

  where
    constructorAlts = [(tag, bs, body) | StgAlt (Just tag) bs body <- alts]
    defaultAlts     = [(bs, body) | StgAlt Nothing bs body <- alts]

    caseAlts = case defaultAlts of
      []          -> genSwitch constructorAlts
      (def:_)     -> genSwitchWithDefault constructorAlts def

    genSwitch :: [(Tag, [StgBinding], StgExpr)] -> [Text]
    genSwitch alts' =
      let entries = mapMaybe (\(tag, _, _) ->
                case Map.lookup (unTag tag) consMap of
                  Just (n, _, _) -> Just ("    i64 " <> T.pack (show n) <> ", label %alt_" <> unTag tag <> suffix)
                  Nothing     -> Nothing
                ) alts'
          bodies = concatMap (\(tag, bs, body) -> genAltBody tag bs body) alts'
      in if null entries
         then [ "  unreachable" ]
         else [ "  switch i64 %scrut_tag" <> suffix <> ", label %else" <> suffix <> " [" ]
           <> entries
           <> [ "  ]" ]
           <> [ "else" <> suffix <> ":" ]
           <> [ "  unreachable" ]
           <> bodies

    genSwitchWithDefault :: [(Tag, [StgBinding], StgExpr)] -> ([StgBinding], StgExpr) -> [Text]
    genSwitchWithDefault constrAlts (defBs, defBody) =
      let entries = mapMaybe (\(tag, _, _) ->
                case Map.lookup (unTag tag) consMap of
                  Just (n, _, _) -> Just ("    i64 " <> T.pack (show n) <> ", label %alt_" <> unTag tag <> suffix)
                  Nothing     -> Nothing
                ) constrAlts
          bodies = concatMap (\(tag, bs, body) -> genAltBody tag bs body) constrAlts
          scrutVar = "%scrut_f" <> suffix
          defNewGlobs = Set.fromList [ nameMap Map.! stgName b | b <- defBs, stgName b `Map.member` nameMap ]
          defGlobs = localGlobs `Set.union` defNewGlobs
      in [ "  switch i64 %scrut_tag" <> suffix <> ", label %def_alt" <> suffix <> " [" ]
        <> entries
        <> [ "  ]" ]
        <> [ "def_alt" <> suffix <> ":" ]
        <> [ "  store %Value* " <> scrutVar <> ", %Value** @" <> nameMap Map.! stgName b
           | b <- defBs
           , stgName b `Map.member` nameMap
           ]
         <> T.lines (compileBody defBody strTable nameMap consMap (suffix <> "_def") defGlobs thunkBodyMap)
        <> bodies

    genAltBody :: Tag -> [StgBinding] -> StgExpr -> [Text]
    genAltBody tag bs body =
      let tagSuffix = unTag tag
          nestedSuffix = suffix <> "_" <> tagSuffix
          altNewGlobs = Set.fromList [ nameMap Map.! stgName b | b <- bs, stgName b `Map.member` nameMap ]
          altGlobs = localGlobs `Set.union` altNewGlobs
      in [ "alt_" <> tagSuffix <> suffix <> ":" ]
      <> [ "  %alt_args" <> suffix <> " = extractvalue %Value %scrut_val" <> suffix <> ", 3"
         | not (null bs)
         ] <> [ "  %aa_base" <> suffix <> " = inttoptr i64 %alt_args" <> suffix <> " to %Value**"
              | not (null bs)
              ]              <> concat
         [ [ "  %aa_ptr_" <> T.pack (show i) <> "_" <> tagSuffix <> suffix <> " = getelementptr inbounds %Value*, %Value** %aa_base" <> suffix <> ", i64 " <> T.pack (show (i + 1))
           , "  %aa_val_" <> T.pack (show i) <> "_" <> tagSuffix <> suffix <> " = load %Value*, %Value** %aa_ptr_" <> T.pack (show i) <> "_" <> tagSuffix <> suffix
           , "  store %Value* %aa_val_" <> T.pack (show i) <> "_" <> tagSuffix <> suffix <> ", %Value** @" <> nameMap Map.! stgName b
           ]
         | (i, b) <- zip [(0 :: Int)..] bs
         , stgName b `Map.member` nameMap
         ]
       <> T.lines (compileBody body strTable nameMap consMap nestedSuffix altGlobs thunkBodyMap)

{- e.g.
%x0 = call %Value* @doldrums_int(i64 42)
; or
%x1 = load %Value*, %Value** @"doldrums_val_foo"
-}
compileAtom :: Text -> StgAtom -> StringTable -> NameMap -> ConstructorMap -> Text
compileAtom reg atom strTable nameMap consMap = case atom of
  StgAtomLit (StgLitInt n) ->
    "  %" <> reg <> " = call %Value* @doldrums_int(i64 " <> T.pack (show n) <> ")"
  StgAtomLit (StgLitDouble d) ->
    "  %" <> reg <> " = call %Value* @doldrums_double(i64 bitcast (double " <> T.pack (show d) <> " to i64))"
  StgAtomLit (StgLitString s) ->
    let label = strTable Map.! s
        len   = T.length s
    in "  %" <> reg <> " = call %Value* @doldrums_string(i8* getelementptr inbounds ([" <> T.pack (show (len+1)) <> " x i8], [" <> T.pack (show (len+1)) <> " x i8]* @" <> label <> ", i64 0, i64 0), i64 " <> T.pack (show len) <> ")"
  StgAtomVar varName
    | Just (consTag, Arity arity, typeTag) <- Map.lookup varName consMap ->
        let label = strTable Map.! varName
            len   = T.length varName
        in "  %" <> reg <> " = call %Value* @doldrums_constructor(i64 " <> T.pack (show consTag) <> ", i64 " <> T.pack (show arity) <> ", i64 " <> T.pack (show typeTag) <> ", i8* getelementptr inbounds ([" <> T.pack (show (len+1)) <> " x i8], [" <> T.pack (show (len+1)) <> " x i8]* @" <> label <> ", i64 0, i64 0))"
    | Just g <- Map.lookup varName nameMap ->
        "  %" <> reg <> " = load %Value*, %Value** @" <> g
    | otherwise ->
        error $ "Unknown variable: " <> T.unpack varName

{- e.g.
define %Value* @doldrums_entry() {
  %t_foo = call %Value* @doldrums_function(%Value* (%Value**)* @"stg_body_foo", i64 1, i64 0, %Value** %null_env_ptr)
  store %Value* %t_foo, %Value** @"doldrums_val_foo"
  %result = call %Value* @stg_body__entry(%Value** %null_env_ptr)
  ret %Value* %result
}
globals: @"doldrums_val_foo" = global %Value* null
-}
entryPoint :: NameMap -> Map Text Int -> Set Text -> [StgBinding] -> Text
entryPoint nameMap bindingArities _noThunkNames bnds =
  let nameToGlobal name = nameMap Map.! name
      thunkInits = T.unlines $ concat
        [ case Map.lookup (stgName b) bindingArities of
            Just arity ->
              let sname = sanitize (stgName b)
                  g = nameToGlobal (stgName b)
              in [ "  %t_" <> sname <> " = call %Value* @doldrums_function(%Value* (%Value**)* @\"stg_body_" <> sname <> "\", i64 " <> T.pack (show arity) <> ", i64 0, %Value** %null_env_ptr)"
                 , "  store %Value* %t_" <> sname <> ", %Value** @" <> g
                 ]
            Nothing ->
              let sname = sanitize (stgName b)
                  g = nameToGlobal (stgName b)
                  fvSet = freeVarsExpr Set.empty (stgBody b)
                  allVars = [v | v <- Set.toList fvSet, v `Map.member` nameMap]
                  totalFvs = length allVars
                  hasFvs = totalFvs > 0
                  envAlloc = if hasFvs
                    then [ "  %env_init_" <> sname <> " = call %Value** @allocate_environment(i64 " <> T.pack (show totalFvs) <> ")" ]
                    else []
                  envStores = concat
                    [ [ "  %env_init_ptr_" <> sname <> "_" <> T.pack (show i) <> " = getelementptr inbounds %Value*, %Value** %env_init_" <> sname <> ", i64 " <> T.pack (show i)
                      , "  %fv_init_load_" <> sname <> "_" <> T.pack (show i) <> " = load %Value*, %Value** @" <> nameMap Map.! fv
                      , "  store %Value* %fv_init_load_" <> sname <> "_" <> T.pack (show i) <> ", %Value** %env_init_ptr_" <> sname <> "_" <> T.pack (show i)
                      ]
                    | (i, fv) <- zip [(0 :: Int) ..] allVars
                    ]
                  envArg = if hasFvs then "%env_init_" <> sname else "%null_env_ptr"
              in envAlloc ++ envStores ++
                 [ "  %t_" <> sname <> " = call %Value* @doldrums_thunk(%Value* (%Value**)* @\"stg_body_" <> sname <> "\", i64 " <> T.pack (show totalFvs) <> ", %Value** " <> envArg <> ")"
                 , "  store %Value* %t_" <> sname <> ", %Value** @" <> g
                 ]
        | b <- bnds
        ]
      globals = T.unlines
        [ "@" <> g <> " = global %Value* null" | g <- Map.elems nameMap ]
  in T.unlines $ concat
       [ [ "define %Value* @doldrums_entry() {"
          , "  %null_env = alloca [0 x %Value*], align 8"
          , "  %null_env_ptr = getelementptr inbounds [0 x %Value*], [0 x %Value*]* %null_env, i64 0, i64 0"
          ]
       , T.lines thunkInits
       , [ "  %result = call %Value* @stg_body__entry(%Value** %null_env_ptr)"
         , "  %result_f = call %Value* @force(%Value* %result)"
         , "  ret %Value* %result_f"
         , "}"
         , ""
         ]
       , T.lines globals
       ]

mainFunc :: Text
mainFunc = T.pack """
define i32 @main(i32 %argc, i8** %argv) {
  %_ = call %Value* @doldrums_entry()
  ret i32 0
}
"""
