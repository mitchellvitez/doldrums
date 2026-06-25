{-# LANGUAGE RecordWildCards #-}

module Parse where

import Language

import Control.Monad.Combinators.Expr
import Control.Monad (void, when)
import Data.Maybe (fromMaybe)
import Data.Either (partitionEithers)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Data.Set as Set
import Data.Set (Set)
import qualified Text.Megaparsec.Char.Lexer as L

type Parser = Parsec Void Text

spaceConsumerNewline :: Parser ()
spaceConsumerNewline =
  L.space space1 (L.skipLineComment "--") (L.skipBlockComment "{-" "-}")

spaceConsumer :: Parser ()
spaceConsumer =
  L.space (Control.Monad.void $ oneOf (" \t" :: String)) (L.skipLineComment "--") (L.skipBlockComment "{-" "-}")

lexeme :: Parser a -> Parser a
lexeme = L.lexeme spaceConsumer

lexemeNewline :: Parser a -> Parser a
lexemeNewline = L.lexeme spaceConsumerNewline

data DoStmt
  = DoBind Pattern Expr
  | DoLet Name Expr
  | DoExpr Expr

data TopLevel a
  = Decl DataDeclaration
  | Func (Function a)
  | TypeSignature (Name, TypeHint)
  | ClassDecl TypeclassDeclaration
  | InstanceDecl (InstanceDeclaration a)

parseProgram :: Parser (Program SourcePos)
parseProgram = topLevelToProgram <$> some parseTopLevel

-- partition a bunch of top-level declarations into a Program
topLevelToProgram :: [TopLevel SourcePos] -> Program SourcePos
topLevelToProgram topLevelDecls = Program
  { functions = [f | Func f <- topLevelDecls]
  , dataDeclarations = [d | Decl d <- topLevelDecls]
  , typeSignatures = [s | TypeSignature s <- topLevelDecls]
  , typeclassDeclarations = [c | ClassDecl c <- topLevelDecls]
  , instanceDeclarations = [i | InstanceDecl i <- topLevelDecls]
  }

parseTopLevel :: Parser (TopLevel SourcePos)
parseTopLevel =
  L.nonIndented spaceConsumerNewline parseEitherTopLevel <* spaceConsumerNewline

parseEitherTopLevel :: Parser (TopLevel SourcePos)
parseEitherTopLevel =
  try (TypeSignature <$> parseSignature) <|>
  try (Decl <$> parseDataDeclaration) <|>
  try (ClassDecl <$> parseClassDeclaration) <|>
  try (InstanceDecl <$> parseInstanceDeclaration) <|>
      (Func <$> parseFunction)

parseClassDeclaration :: Parser TypeclassDeclaration
parseClassDeclaration = do
  lexeme $ string "class"
  superclass <- try parseContext <|> pure []
  name <- Name . unTag <$> parseTag
  param <- parseName
  lexeme $ string "where"
  methods <- try (manyIndented parseSignature) <|> fmap pure parseSignature
  pure $ TypeclassDeclaration name param superclass methods

parseInstanceDeclaration :: Parser (InstanceDeclaration SourcePos)
parseInstanceDeclaration = do
  lexeme $ string "instance"
  context <- try parseContext <|> pure []
  className <- Name . unTag <$> parseTag
  instTypes <- many parseTypeHintSingle
  defs <- try (lexeme $ string "where" *> (try (manyIndented parseMethodDef) <|> fmap pure parseMethodDef <|> pure [])) <|> pure []
  pure $ InstanceDeclaration context className instTypes defs

parseContext :: Parser [(Name, TypeHint)]
parseContext = do
  constraints <- fmap (:[]) parseSingleConstraint <|> parseMultipleConstraints
  lexeme $ string "=>"
  pure constraints

parseSingleConstraint :: Parser (Name, TypeHint)
parseSingleConstraint = do
  name <- Name . unTag <$> parseTag
  typeVar <- parseName
  pure (name, TypeHintVar typeVar)

parseMultipleConstraints :: Parser [(Name, TypeHint)]
parseMultipleConstraints = do
  lexeme $ char '('
  constraints <- parseSingleConstraint `sepBy` lexeme (char ',')
  lexeme $ char ')'
  pure constraints

parseMethodDef :: Parser (Name, AnnotatedExpr SourcePos)
parseMethodDef = do
  methodName <- parseSignatureName
  args <- many parsePattern
  lexeme $ string "="
  body <- parseAnnotatedExpr
  let ann = annotation body
  pure (methodName, foldr (patternToLambda ann) body args)

parseFunction :: Parser (Function SourcePos)
parseFunction = do
  name <- parseSignatureName
  args <- many parsePattern
  body <- try parseGuardedBody <|> parseUnguardedBody
  sourcePos <- getSourcePos
  body' <- parseWhereClause sourcePos body
  pure $ Function sourcePos name args body'

parseGuardedBody :: Parser (AnnotatedExpr SourcePos)
parseGuardedBody = do
  spaceConsumerNewline
  char '|'
  spaceConsumerNewline
  let guardSep = try $ spaceConsumerNewline *> char '|' <* spaceConsumerNewline
  clauses <- parseGuardClause `sepBy1` guardSep
  pure $ desugarGuards clauses

parseUnguardedBody :: Parser (AnnotatedExpr SourcePos)
parseUnguardedBody = do
  L.symbol' spaceConsumerNewline "="
  parseAnnotatedExpr

parseGuardClause :: Parser (AnnotatedExpr SourcePos, AnnotatedExpr SourcePos)
parseGuardClause = do
  guardExpr <- parseAnnotatedExpr
  L.symbol' spaceConsumerNewline "="
  bodyExpr <- parseAnnotatedExpr
  pure (guardExpr, bodyExpr)

{- -- desugars from
f x
  | guardExpr = e1
  | otherwise = e2
-- to
f x = case guardExpr of
  True -> e1
  False -> case otherwise of  -- otherwise == True
    True -> e2
-}
desugarGuards :: [(AnnotatedExpr a, AnnotatedExpr a)] -> AnnotatedExpr a
desugarGuards [(guard, body)] =
  AnnExprCase (annotation guard) guard
    [Alternative (PatternConstructor (Tag "True") []) body]
desugarGuards ((guard, body) : rest) =
  AnnExprCase (annotation guard) guard
    [ Alternative (PatternConstructor (Tag "True") []) body
    , Alternative (PatternConstructor (Tag "False") []) $ desugarGuards rest
    ]
desugarGuards _ = error "desugarGuards: empty guards"

parseWhereClause :: SourcePos -> AnnotatedExpr SourcePos -> Parser (AnnotatedExpr SourcePos)
parseWhereClause funcPos body = do
  mWhere <- optional $ try $ do
    spaceConsumerNewline
    lexeme $ string "where"
    definitions <- try (manyIndented parseMethodDef) <|> fmap pure parseMethodDef
    pure definitions
  case mWhere of
    Nothing -> pure body
    Just defs ->
      pure $ AnnExprLet funcPos [(name, const funcPos <$> body') | (name, body') <- defs] body

parseDataDeclaration :: Parser DataDeclaration
parseDataDeclaration = do
  lexeme $ string "data"
  dataTy <- parseTag
  typeVars <- many parseName
  lexeme $ char '='
  constructors <- parseConstructorDeclaration `sepBy1` lexeme (char '|')
  derivingClauses <- fromMaybe [] <$> optional (try (spaceConsumerNewline *> parseDeriving))
  pure $ DataDeclaration constructors (DataType $ unTag dataTy) typeVars derivingClauses

parseDeriving :: Parser [Name]
parseDeriving = do
  lexeme $ string "deriving"
  try parseDerivingList <|> fmap pure (Name . unTag <$> parseTag)

parseDerivingList :: Parser [Name]
parseDerivingList = do
  lexeme $ char '('
  names <- (Name . unTag <$> parseTag) `sepBy1` lexeme (char ',')
  lexeme $ char ')'
  pure names

parseConstructorDeclaration :: Parser (Tag, [ConstructorArg])
parseConstructorDeclaration = do
  tag <- parseTag
  try (parseRecordConstructorArgs tag) <|> do
    argTypes <- many (try parseTypeRef)
    pure (tag, map PositionalArg argTypes)

parseRecordConstructorArgs :: Tag -> Parser (Tag, [ConstructorArg])
parseRecordConstructorArgs tag = do
  lexeme $ char '{'
  fields <- parseRecordField `sepBy1` lexeme (char ',')
  lexeme $ char '}'
  pure (tag, map (uncurry NamedArg) fields)

parseRecordField :: Parser (Name, TypeRef)
parseRecordField = do
  name <- parseName
  lexeme $ string "::"
  ty <- parseTypeRef
  pure (name, ty)

parseTypeRef :: Parser TypeRef
parseTypeRef = do
  lexeme $ spaceConsumer
  try parseParenApp <|> try parseTypeConstructor <|> parseTypeVar
  where
    parseTypeConstructor = TypeRefConstructor . DataType . unTag <$> parseTag
    parseTypeVar = TypeRefVar <$> parseName
    parseParenApp = do
      char '('
      first <- parseTypeConstructor
      args <- many parseTypeRef
      char ')'
      case first of
        TypeRefConstructor dt -> pure $ TypeRefApp dt args
        _ -> fail "Expected type constructor in parenthesized type"

parseAnnotatedExpr :: Parser (AnnotatedExpr SourcePos)
parseAnnotatedExpr = do
  sourcePos <- getSourcePos
  expr <- parseExpr
  pure $ const sourcePos <$> expr

parseExpr :: Parser Expr
parseExpr =
  try parseExprDo     <|>
  try parseExprLet    <|>
  try parseExprLambda <|>
  try parseExprCase   <|>
  try parseExprIf     <|>
  parseOperator

parseOperator :: Parser Expr
parseOperator = makeExprParser parseExprApplication opTable

-- Table of all operators, ordered by precedence level
-- If you add a new operator here, add a new type to primitiveTypes
opTable :: [[Operator Parser Expr]]
opTable =
  [
  -- level 10: record field access (postfix, no space before name)
    [ postfixFieldOp
    ]
  -- level 9: function composition (binary)
  , [ binaryOp "." InfixR
    ]
  -- level 8
  , [ backtickOp
    ]
  -- level 7
  , [ binaryOp "*" InfixL
    , binaryOp "/" InfixL
    ]
  -- level 6
  , [ binaryOp "+" InfixL
    , binaryOp "-" InfixL
    ]
  -- level 5
  , [ binaryOp ":" InfixR
    , binaryOp "<>" InfixR
    ]
  -- level 4
  , [ binaryOp ">=" InfixN
    , binaryOp "<=" InfixN
    , binaryOp "==" InfixN
    , binaryOp "/=" InfixN
    , binaryOp ">" InfixN
    , binaryOp "<" InfixN
    ]
  -- level 3
  , [ binaryOp "&&" InfixR
    ]
  -- level 2
  , [ binaryOp "||" InfixR
    ]
  -- level 1 (>>=)
  -- level 0
  , [ binaryOp "$" InfixR
    ]
  ]

postfixFieldOp :: Operator Parser Expr
postfixFieldOp = Postfix $ try $ do
  -- match .name (no whitespace required before dot, but dot must be followed by a name)
  void $ char '.'
  name <- parseName
  let con = ExprConstructor (Tag "__dot__") (Arity 0)
  pure $ \expr -> ExprApplication (ExprApplication con expr) (ExprLiteral (LiteralString (unName name)))

binaryOp :: Text -> (Parser (Expr -> Expr -> Expr) -> Operator Parser Expr) -> Operator Parser Expr
binaryOp name fixity =
  fixity $ binaryOpAST name <$ (lexemeNewline . try) (string name <* notFollowedBy operatorChar)

binaryOpAST :: Text -> Expr -> Expr -> Expr
binaryOpAST "$" expr1 expr2 =
  ExprApplication expr1 expr2
binaryOpAST "." expr1 expr2 =
  ExprLambda (Name "compositionresult") (ExprApplication expr1 (ExprApplication expr2 (ExprVariable (Name "compositionresult"))))
binaryOpAST name expr1 expr2 =
  ExprApplication (ExprApplication (ExprVariable (Name name)) expr1) expr2

backtickOp :: Operator Parser Expr
backtickOp = InfixL $ do
  name <- try $ lexeme (char '`') *> parseName <* lexeme (char '`')
  pure $ \l r -> ExprApplication (ExprApplication (ExprVariable name) l) r

parseLiteral :: Parser Literal
parseLiteral =
  try (LiteralDouble <$> parseDouble) <|>
  LiteralInt <$> parseInt            <|>
  LiteralString <$> parseString

parseExprLiteral :: Parser Expr
parseExprLiteral =
  ExprLiteral <$> parseLiteral

parseExprConstructor :: Parser Expr
parseExprConstructor = do
  tag <- parseTag
  pure $ ExprConstructor tag $ Arity (-1)

-- parse an indented block of multiple items. handles hanging indents
manyIndented :: Parser a -> Parser [a]
manyIndented parseSomething = do
  eol
  spaceConsumerNewline
  ref <- L.indentLevel
  first <- parseSomething
  rest <- many . try $ L.indentGuard spaceConsumerNewline EQ ref *> parseSomething
  pure (first : rest)

parseExprLet :: Parser Expr
parseExprLet = do
  lexeme $ string "let"
  bindings <- try (manyIndented parseLetBinding) <|> fmap pure parseLetBinding
  spaceConsumerNewline
  lexeme $ string "in"
  spaceConsumerNewline
  body <- parseExpr
  pure $ desugarLetBindings bindings body

parseExprCase :: Parser Expr
parseExprCase = do
  lexeme $ string "case"
  scrutinee <- parseExpr
  lexeme $ string "of"
  alternatives <- try $ manyIndented parseCaseAlternative
  pure $ ExprCase scrutinee alternatives

desugarDo :: [DoStmt] -> Expr
desugarDo [DoExpr e] = e
desugarDo (DoExpr e : rest) =
  ExprApplication (ExprApplication (ExprVariable (Name ">>=")) e)
    (ExprLambda (Name "_") (desugarDo rest))
desugarDo (DoBind pat e : rest) =
  ExprApplication (ExprApplication (ExprVariable (Name ">>=")) e)
    (doPatternToLambda pat (desugarDo rest))
desugarDo (DoLet n e : rest) =
  ExprLet [(n, e)] (desugarDo rest)
desugarDo [] = error "empty do block"

doPatternToLambda :: Pattern -> Expr -> Expr
doPatternToLambda = patternToLambda ()

parseExprDo :: Parser Expr
parseExprDo = do
  lexeme . try $ string "do" <* notFollowedBy parseNameChar
  stmts <- try (manyIndented parseDoStmt) <|> fmap pure parseDoStmt
  pure $ desugarDo stmts

parseDoStmt :: Parser DoStmt
parseDoStmt =
  try parseDoBind <|>
  try parseDoLet  <|>
  DoExpr <$> parseExpr

parseDoBind :: Parser DoStmt
parseDoBind = do
  pat <- parsePattern
  lexeme $ string "<-"
  expr <- parseExpr
  pure $ DoBind pat expr

parseDoLet :: Parser DoStmt
parseDoLet = do
  lexeme $ string "let"
  name <- parseName
  lexeme $ char '='
  expr <- parseExpr
  pure $ DoLet name expr

parseExprIf :: Parser Expr
parseExprIf = do
  lexeme $ string "if"
  cond <- parseExpr
  spaceConsumerNewline
  lexeme $ string "then"
  spaceConsumerNewline
  trueExpr <- parseExpr
  spaceConsumerNewline
  lexeme $ string "else"
  spaceConsumerNewline
  falseExpr <- parseExpr
  pure $ ExprApplication (ExprApplication (ExprApplication (ExprVariable "if") cond) trueExpr) falseExpr

parsePattern :: Parser Pattern
parsePattern = do
  pat <- parseAtomicPattern
  try (parseConsRest pat) <|> pure pat

parseAtomicPattern :: Parser Pattern
parseAtomicPattern =
  PatternVar <$> parseName <|>
  PatternWildcard <$ lexeme (char '_') <|>
  PatternLiteral <$> parseLiteral <|>
  try parseListPattern <|>
  try parseRecordPattern <|>
  try parseRecordWildcardPattern <|>
  PatternConstructor <$> parseTag <*> many parsePattern <|>
  parseParenPattern

parseRecordPattern :: Parser Pattern
parseRecordPattern = do
  tag <- parseTag
  lexeme $ char '{'
  fields <- parseRecordPatternField `sepBy1` lexeme (char ',')
  lexeme $ char '}'
  pure $ PatternRecord tag fields

parseRecordWildcardPattern :: Parser Pattern
parseRecordWildcardPattern = do
  tag <- parseTag
  lexeme $ char '{'
  lexeme $ string ".."
  lexeme $ char '}'
  pure $ PatternRecordWildcard tag

parseRecordPatternField :: Parser (Name, Pattern)
parseRecordPatternField = do
  name <- parseName
  lexeme $ char '='
  pat <- parsePattern
  pure (name, pat)

parseParenPattern :: Parser Pattern
parseParenPattern = do
  lexeme $ char '('
  try (lexeme $ char ')' *> pure (PatternConstructor (Tag "Unit") [])) <|> do
    args <- parsePattern `sepBy1` lexeme (char ',')
    lexeme $ char ')'
    case args of
      [x] -> pure x
      _ -> do
        let n = length args
            tagName = Tag $ T.pack $ "Tuple" ++ show n
        pure $ PatternConstructor tagName args

parseConsRest :: Pattern -> Parser Pattern
parseConsRest pat = do
  lexeme $ char ':'
  rest <- parsePattern
  pure $ PatternConstructor (Tag "Cons") [pat, rest]

parseListPattern :: Parser Pattern
parseListPattern = do
  lexeme $ char '['
  let nilPattern = PatternConstructor (Tag "Nil") []
      consPattern x xs = PatternConstructor (Tag "Cons") [x, xs]
  try (lexeme $ char ']' *> pure nilPattern) <|> do
    first <- parsePattern
    try (lexeme $ char ']' *> pure (consPattern first nilPattern)) <|> do
      rest <- some (lexeme (char ',') *> parsePattern)
      lexeme $ char ']'
      pure $ foldr consPattern nilPattern (first : rest)

parseCaseAlternative :: Parser (CaseAlternative ())
parseCaseAlternative = do
  pat <- parsePattern
  lexeme $ string "->"
  expr <- parseExpr
  pure $ Alternative pat expr

parseDefinition :: Parser (Name, Expr)
parseDefinition = do
  name <- parseName
  lexeme $ char '='
  body <- parseExpr
  pure (name, body)

parseLetBinding :: Parser (Either (Name, Expr) (Pattern, Expr))
parseLetBinding = do
  try (Left <$> parseDefinition) <|> do
    pat <- parsePattern
    lexeme $ char '='
    body <- parseExpr
    pure $ Right (pat, body)

desugarLetBindings :: [Either (Name, Expr) (Pattern, Expr)] -> Expr -> Expr
desugarLetBindings bindings body =
  foldr (\(pat, expr) rest -> ExprCase expr [Alternative pat rest]) withNameBinds patBinds
  where
    (nameBinds, patBinds) = partitionEithers bindings
    withNameBinds = case nameBinds of
      [] -> body
      _ -> ExprLet nameBinds body

parseExprLambda :: Parser Expr
parseExprLambda = try parseExprLambdaCase <|> parseExprLambdaStandard

parseExprLambdaCase :: Parser Expr
parseExprLambdaCase = do
  lexeme . try $ string "\\case" <* notFollowedBy parseNameChar
  alternatives <- manyIndented parseCaseAlternative
  let var = Name "caseVar"
  pure $ ExprLambda var (ExprCase (ExprVariable var) alternatives)

parseExprLambdaStandard :: Parser Expr
parseExprLambdaStandard = do
  lexeme $ char '\\'
  abstractions <- some parsePattern
  lexeme $ string "->"
  body <- parseExpr
  pure $ Prelude.foldr patternToLambda' body abstractions

patternToLambda' :: Pattern -> Expr -> Expr
patternToLambda' (PatternVar name) body = ExprLambda name body
patternToLambda' pat body =
  ExprLambda (Name "pat") (ExprCase (ExprVariable (Name "pat")) [Alternative pat body])

parseExprApplication :: Parser Expr
parseExprApplication = do
  (firstExpr:restExprs) <- some parseAtomicExpr
  if null restExprs
    then try (parseRecordUpdateExpr firstExpr) <|> pure firstExpr
    else do
      lastExpr' <- try (parseRecordUpdateExpr (last restExprs)) <|> pure (last restExprs)
      pure $ foldl ExprApplication firstExpr (init restExprs ++ [lastExpr'])

encodeRecordFields :: Tag -> [(Name, Expr)] -> [Expr]
encodeRecordFields _tag fields =
  concat [[ExprLiteral (LiteralString (unName n)), e] | (n, e) <- fields]

parseRecordUpdateExpr :: Expr -> Parser Expr
parseRecordUpdateExpr expr = do
  fields <- parseRecordExprFields
  let con = ExprConstructor (Tag "__upd__") (Arity 0)
  pure $ foldl ExprApplication (ExprApplication con expr) $ encodeRecordFields (Tag "__upd__") fields

parseAtomicExpr :: Parser Expr
parseAtomicExpr =
  parseHoleExpr <|>
  parseExprVariable <|>
  parseExprLiteral <|>
  try parseRecordConstruction <|>
  try parseRecordWildcardExpr <|>
  parseExprConstructor <|>
  try parseOperatorExpr <|>
  try parseListExpr <|>
  parseExprParenthesized

parseRecordConstruction :: Parser Expr
parseRecordConstruction = do
  tag <- parseTag
  fields <- parseRecordExprFields
  let syntheticTag = Tag $ "__rec_" <> unTag tag
  pure $ foldl ExprApplication (ExprConstructor syntheticTag (Arity 0)) $ encodeRecordFields tag fields

parseRecordWildcardExpr :: Parser Expr
parseRecordWildcardExpr = do
  tag <- parseTag
  lexeme $ char '{'
  lexeme $ string ".."
  lexeme $ char '}'
  let con = ExprConstructor (Tag "__wc__") (Arity 0)
  pure $ ExprApplication con (ExprLiteral (LiteralString (unTag tag)))

parseRecordExprFields :: Parser [(Name, Expr)]
parseRecordExprFields = do
  lexeme $ char '{'
  fields <- parseRecordExprField `sepBy1` lexeme (char ',')
  lexeme $ char '}'
  pure fields

parseRecordExprField :: Parser (Name, Expr)
parseRecordExprField = do
  name <- parseName
  lexeme $ char '='
  expr <- parseExpr
  pure (name, expr)

parseHoleExpr :: Parser Expr
parseHoleExpr = lexeme $ do
  void $ char '_'
  rest <- many parseNameChar
  pure . ExprVariable . Name $ "_" <> T.pack rest

parseExprVariable :: Parser Expr
parseExprVariable = ExprVariable <$> parseName

parseExprParenthesized :: Parser Expr
parseExprParenthesized = lexeme $ char '(' *> parseParensInner

parseParensInner :: Parser Expr
parseParensInner =
  try parseParensUnit                <|>
  try parseParensRightSection        <|>
  try parseParensBacktickRightSection <|>
  try parseParensTypeHint            <|>
  try parseParensTupleOrExpr         <|>
  try parseParensBacktickLeftSection  <|>
  parseParensLeftSection

parseParensUnit :: Parser Expr
parseParensUnit = lexeme $ char ')' *> pure (ExprConstructor (Tag "Unit") (Arity 0))

parseParensRightSection :: Parser Expr
parseParensRightSection = do
  op <- try $ some operatorChar
  when (op == "-") $ notFollowedBy digitChar
  spaceConsumer
  expr <- parseExpr
  lexeme $ char ')'
  let opName = Name $ T.pack op
  pure $ ExprLambda (Name "sectionVar") $
    ExprApplication (ExprApplication (ExprVariable opName) (ExprVariable (Name "sectionVar"))) expr

parseParensTupleOrExpr :: Parser Expr
parseParensTupleOrExpr = do
  args <- parseExpr `sepBy1` lexeme (char ',')
  lexeme $ char ')'
  case args of
    [x] -> pure x
    _ -> let n = length args
             tagName = Tag $ T.pack $ "Tuple" ++ show n
         in pure $ foldl ExprApplication (ExprConstructor tagName (Arity n)) args

parseParensBacktickLeftSection :: Parser Expr
parseParensBacktickLeftSection = do
  first <- parseExprApplication
  lexeme $ char '`'
  name <- parseName
  lexeme $ char '`'
  lexeme $ char ')'
  pure $ ExprLambda (Name "sectionVar") $
    ExprApplication (ExprApplication (ExprVariable name) first) (ExprVariable (Name "sectionVar"))

parseParensBacktickRightSection :: Parser Expr
parseParensBacktickRightSection = do
  lexeme $ char '`'
  name <- parseName
  lexeme $ char '`'
  expr <- parseExpr
  lexeme $ char ')'
  pure $ ExprLambda (Name "sectionVar") $
    ExprApplication (ExprApplication (ExprVariable name) (ExprVariable (Name "sectionVar"))) expr

parseParensTypeHint :: Parser Expr
parseParensTypeHint = do
  expr <- parseExpr
  lexeme $ string "::"
  _ty <- parseTypeHint
  lexeme $ char ')'
  pure expr

parseParensLeftSection :: Parser Expr
parseParensLeftSection = do
  first <- parseExprApplication
  op <- lexeme $ try $ some operatorChar
  lexeme $ char ')'
  let opName = Name $ T.pack op
  pure $ ExprLambda (Name "sectionVar") $
    ExprApplication (ExprApplication (ExprVariable opName) first) (ExprVariable (Name "sectionVar"))

parseOperatorExpr :: Parser Expr
parseOperatorExpr = do
  lexeme $ char '('
  op <- some operatorChar
  lexeme $ char ')'
  pure $ ExprVariable (Name $ T.pack op)

-- parse list expressions like [] [1,2,3] and [1,3..10]
parseListExpr :: Parser Expr
parseListExpr = do
  lexeme $ char '['
  try parseEmptyList <|> parseNonEmptyList
  where
    nilExpr = ExprConstructor (Tag "Nil") $ Arity (-1)
    consExpr = ExprConstructor (Tag "Cons") $ Arity (-1)
    cons x xs = ExprApplication (ExprApplication consExpr x) xs

    parseEmptyList = do
      lexeme $ char ']'
      pure nilExpr

    parseNonEmptyList = do
      first <- parseExpr
      try (parseRange first)
        <|> try (parseCommaSep first)
        <|> do
          lexeme $ char ']'
          pure $ cons first nilExpr

    parseRange first = do
      lexeme $ string ".."
      end <- parseExpr
      lexeme $ char ']'
      pure $ ExprApplication (ExprApplication (ExprVariable "enumFromTo") first) end

    parseCommaSep first = do
      lexeme $ char ','
      second <- parseExpr
      try (parseStepRange first second)
        <|> do
          rest <- many (lexeme (char ',') *> parseExpr)
          lexeme $ char ']'
          pure $ cons first $ cons second $ foldr cons nilExpr rest

    parseStepRange first second = do
      lexeme $ string ".."
      end <- parseExpr
      lexeme $ char ']'
      pure $ ExprApplication
        (ExprApplication (ExprApplication (ExprVariable "enumFromThenTo") first) second) end

parseNumber :: Num a => Parser a -> Parser a
parseNumber parseUnsigned = lexeme . try $ do
  sign <- optional . try $ char '-' <* lookAhead digitChar
  n <- parseUnsigned
  pure $ case sign of
    Just _ -> -n
    Nothing -> n

parseInt :: Parser Integer
parseInt = parseNumber L.decimal

parseDouble :: Parser Double
parseDouble = parseNumber L.float

parseString :: Parser Text
parseString = lexeme $ char '"' >> T.pack <$> manyTill L.charLiteral (char '"')

parseTag :: Parser Tag
parseTag = lexeme $ try $ do
  first <- upperChar
  rest <- many parseNameChar
  pure . Tag $ T.pack (first : rest)
  -- can't be a keyword due to first upperChar

parseName :: Parser Name
parseName = lexeme . try $ do
  first <- lowerChar
  rest <- many parseNameChar
  let name = T.pack (first : rest)
  if name `Set.member` keywords
    then fail "found keyword when looking for variable"
    else pure $ Name name

parseNameChar :: Parser Char
parseNameChar =
  letterChar <|>
  digitChar  <|>
  char '_'   <|>
  char '\''

parseSignature :: Parser (Name, TypeHint)
parseSignature = do
  name <- parseSignatureName
  lexeme $ string "::"
  signature <- try parseConstrainedTypeHint <|> parseTypeHint
  pure (name, signature)

parseConstrainedTypeHint :: Parser TypeHint
parseConstrainedTypeHint = do
  constraints <- try (fmap (:[]) parseSingleConstraint) <|> parseMultipleConstraints
  lexeme $ string "=>"
  body <- parseTypeHint
  pure $ TypeHintConstraint constraints body

parseSignatureName :: Parser Name
parseSignatureName =
  try parseOperatorInParens <|> parseName

parseOperatorInParens :: Parser Name
parseOperatorInParens = do
  lexeme $ char '('
  name <- Name . T.pack <$> some operatorChar
  lexeme $ char ')'
  pure name

operatorChar :: Parser Char
operatorChar = oneOf (":!#$%&*+./<=>?@\\^|-~" :: String)

parseTypeHint :: Parser TypeHint
parseTypeHint= do
  types <- parseTypeHintSingle `sepBy1` try (lexeme $ string "->")
  pure $ foldr1 (:~>) types

parseTypeHintSingle :: Parser TypeHint
parseTypeHintSingle = do
  first <- parseTypeHintAtomic
  rest <- many parseTypeHintAtomic
  case (first, rest) of
    (_, []) -> pure first
    _ -> pure $ TypeHintApp first rest

parseTypeHintAtomic :: Parser TypeHint
parseTypeHintAtomic =
  typeHintLiteral "Int" TypeHintInt <|>
  typeHintLiteral "Double" TypeHintDouble <|>
  typeHintLiteral "String" TypeHintString <|>
  try (TypeHintVar <$> parseName) <|>
  try (TypeHintConstructor . DataType . unTag <$> parseTag) <|>
  try parseListTypeHint <|>
  try parseParenTypeHint

parseParenTypeHint :: Parser TypeHint
parseParenTypeHint = do
  lexeme $ char '('
  try (lexeme $ char ')' *> pure (TypeHintConstructor (DataType "Unit"))) <|> do
    args <- parseTypeHint `sepBy1` lexeme (char ',')
    lexeme $ char ')'
    case args of
      [x] -> pure x
      _ -> do
        let n = length args
            dt = DataType $ T.pack $ "Tuple" ++ show n
        pure $ TypeHintApp (TypeHintConstructor dt) args

parseListTypeHint :: Parser TypeHint
parseListTypeHint = do
  lexeme $ char '['
  hint <- parseTypeHint
  lexeme $ char ']'
  pure $ TypeHintApp (TypeHintConstructor (DataType "List")) [hint]

typeHintLiteral :: Text -> TypeHint -> Parser TypeHint
typeHintLiteral name hint = do
  try . lexeme $ string name <* notFollowedBy parseNameChar
  pure hint

keywords :: Set Text
keywords = Set.fromList
  [ "do"
  , "let"
  , "in"
  , "case"
  , "of"
  , "data"
  , "class"
  , "instance"
  , "where"
  , "if"
  , "then"
  , "else"
  , "deriving"
  ]
