{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

module DslPlutusDemo where

import Control.Monad (void)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L

import qualified UntypedPlutusCore as UPLC
import UntypedPlutusCore (Term(..), Program(..))
import PlutusCore.Default (DefaultUni(..), DefaultFun(..))
import PlutusCore (Some(..), ValueOf(..))
import PlutusCore.Pretty (displayPlcDef)

-- 🧱 1. AST

type NameText = Text
type Env = [NameText]

data Expr
  = EInt Integer
  | EBool Bool
  | EVar NameText
  | ELam NameText Expr
  | EApp Expr Expr
  | ELet NameText Expr Expr
  | EIf  Expr Expr Expr
  | EAdd Expr Expr
  | EMul Expr Expr
  | EEq  Expr Expr
  | ENeg Expr
  | ESub Expr Expr
  | EDiv Expr Expr
  | EMod Expr Expr
  | ELt  Expr Expr
  | EGt  Expr Expr
  | ELe  Expr Expr
  | EGe  Expr Expr
  | ENe  Expr Expr
  | EAnd Expr Expr
  | EOr  Expr Expr
  | ENot Expr
  | EList [Expr]
  | EHead Expr
  | ETail Expr
  | EFold Expr Expr Expr
  | EMatch Expr Expr NameText NameText Expr
  deriving (Eq, Show)

-- 🧹 2. Parser

type Parser = Parsec Void Text

spaceConsumer :: Parser ()
spaceConsumer = L.space space1 (L.skipLineComment "--") (L.skipBlockComment "{-" "-}")

lexeme = L.lexeme spaceConsumer
symbol = L.symbol spaceConsumer
parens = between (symbol "(") (symbol ")")

reserved = ["let", "in", "if", "then", "else", "true", "false", "match", "with"]

ident :: Parser NameText
ident = (lexeme . try) $ do
  x <- T.pack <$> ((:) <$> letterChar <*> many (alphaNumChar <|> char '_'))
  if x `elem` reserved then fail "reserved word" else pure x

pList = EList <$> between (symbol "[") (symbol "]") (pExpr `sepBy` symbol ",")

pMatch :: Parser Expr
pMatch = do
  void (symbol "match")
  scrut <- pExpr
  void (symbol "with")
  void (symbol "[]")
  void (symbol "->")
  eNil <- pExpr
  void (symbol "|")
  x <- ident
  void (symbol ":")
  xs <- ident
  void (symbol "->")
  eCons <- pExpr
  pure (EMatch scrut eNil x xs eCons)

pExpr, pIf, pLet, pVar, pBool, pInt, pAtom, pLam, pApp :: Parser Expr

pBool = (EBool True <$ symbol "true") <|> (EBool False <$ symbol "false")
pInt  = EInt <$> lexeme L.decimal
pVar  = EVar <$> ident

pLam = do
  void (symbol "\\" <|> symbol "λ")
  x <- ident
  void (symbol "->")
  ELam x <$> pExpr

pLet = do
  void (symbol "let")
  x <- ident
  void (symbol "=")
  e1 <- pExpr
  void (symbol "in")
  e2 <- pExpr
  pure (ELet x e1 e2)

pIf = do
  void (symbol "if")
  c <- pExpr
  void (symbol "then")
  t <- pExpr
  void (symbol "else")
  e <- pExpr
  pure (EIf c t e)

pAtom = choice [pBool, pInt, pLet, pIf, pLam, pVar, pList, parens pExpr]

pApp = do
  f:args <- some pAtom
  pure (foldl EApp f args)

makeLeftAssoc :: Parser Expr -> [(Text, Expr -> Expr -> Expr)] -> Parser Expr
makeLeftAssoc pTerm ops = do
  t <- pTerm
  rest t
  where
    opP  = choice [ op <$ symbol s | (s, op) <- ops ]
    step acc = do f <- opP; rhs <- pTerm; pure (f acc rhs)
    rest acc = (step acc >>= rest) <|> pure acc

pMul   = makeLeftAssoc pApp  [("*", EMul), ("/", EDiv), ("%", EMod)]
pAdd   = makeLeftAssoc pMul  [("+", EAdd), ("-", ESub)]
pCmp   = makeLeftAssoc pAdd  [("==", EEq), ("!=", ENe), ("<", ELt), ("<=", ELe), (">", EGt), (">=", EGe)]
pLogic = makeLeftAssoc pCmp  [("&&", EAnd), ("||", EOr)]

pExpr = pMatch <|> pLogic

parseExpr :: Text -> Either (ParseErrorBundle Text Void) Expr
parseExpr = parse (spaceConsumer *> pExpr <* eof) "<dsl>"

-- 🔁 3. Elaboration

elab :: Expr -> Expr
elab = \case
  ELet x e1 e2 -> EApp (ELam x (elab e2)) (elab e1)
  ELam x e     -> ELam x (elab e)
  EApp f a     -> EApp (elab f) (elab a)
  EIf c t e    -> EIf (elab c) (elab t) (elab e)
  EMatch scrut eNil x xs eCons ->
    ELet "__scrut" (elab scrut) $
      EIf (EApp (EVar "null") (EVar "__scrut"))
        (elab eNil)
        (ELet x (EApp (EVar "head") (EVar "__scrut")) $
         ELet xs (EApp (EVar "tail") (EVar "__scrut")) (elab eCons))
  EAdd a b -> EAdd (elab a) (elab b)
  EMul a b -> EMul (elab a) (elab b)
  EEq  a b -> EEq  (elab a) (elab b)
  EFold f z xs ->
    elab (EIf (EEq xs (EList []))
              z
              (EApp (EApp f (EHead xs)) (EFold f z (ETail xs))))
  EHead e -> EHead (elab e)
  ETail e -> ETail (elab e)
  other -> other

-- ⚙️ 4. Codegen to UPLC

ixOf x env = case [ i | (i, y) <- zip [0..] env, y == x ] of (i:_) -> Right i; [] -> Left $ "unbound variable: " <> T.unpack x

uInt n = UPLC.Constant () (Some (ValueOf DefaultUniInteger n))
uBool b = UPLC.Constant () (Some (ValueOf DefaultUniBool b))
varN n = UPLC.Var () (UPLC.NamedDeBruijn (T.pack ("x" <> show n)) (fromIntegral n))
builtin f = UPLC.Builtin () f
lam name body = UPLC.LamAbs () (UPLC.NamedDeBruijn name 0) body
app f x = UPLC.Apply () f x
compile :: Env -> Expr -> Either String (UPLC.Term UPLC.NamedDeBruijn DefaultUni DefaultFun ())
compile env = \case
  -- Built-in list utilities using ChooseList
  EVar "null" -> Right $
    lam "xs" $
      app
        (app
          (app (builtin ChooseList) (varN 0))              -- ChooseList xs
          (lam "h" (lam "t" (uBool False))))               -- \h t -> False
        (uBool True)                                       -- if empty -> True

  EVar "head" -> Right $
    lam "xs" $
      app
        (app
          (app (builtin ChooseList) (varN 0))              -- ChooseList xs
          (lam "h" (lam "t" (varN 1))))                    -- \h t -> h
        (builtin Trace)                                    -- fallback if empty (could replace with Error)

  EVar "tail" -> Right $
    lam "xs" $
      app
        (app
          (app (builtin ChooseList) (varN 0))              -- ChooseList xs
          (lam "h" (lam "t" (varN 0))))                    -- \h t -> t
        (builtin Trace)                                    -- fallback if empty

  -- Normal variable
  EVar x -> varN <$> ixOf x env

  -- Literals
  EInt n  -> Right (uInt n)
  EBool b -> Right (uBool b)

  -- Functions and application
  ELam x e -> lam x <$> compile (x : env) e
  EApp f a -> app <$> compile env f <*> compile env a

  -- Arithmetic
  EAdd a b -> bin AddInteger a b
  ESub a b -> bin SubtractInteger a b
  EMul a b -> bin MultiplyInteger a b
  EDiv a b -> bin DivideInteger a b
  EMod a b -> bin ModInteger a b
  ENeg e   -> compile env (ESub (EInt 0) e)

  -- Comparisons
  EEq  a b -> bin EqualsInteger a b
  ELt  a b -> bin LessThanInteger a b
  ELe  a b -> bin LessThanEqualsInteger a b
  EGt  a b -> compile env (ENot (ELe a b))
  EGe  a b -> compile env (ENot (ELt a b))
  ENe  a b -> compile env (ENot (EEq a b))

  -- Logic
  EAnd a b -> compile env (EIf a b (EBool False))
  EOr  a b -> compile env (EIf a (EBool True) b)
  ENot e   -> compile env (EIf e (EBool False) (EBool True))

  -- Conditionals
  EIf c t e -> do
    c' <- compile env c
    t' <- compile env t
    e' <- compile env e
    pure $ app (app (app (builtin IfThenElse) c') t') e'

  -- Let binding
  ELet x e1 e2 -> do
    e1' <- compile env e1
    e2' <- compile (x : env) e2
    pure $ app (lam x e2') e1'

  -- Unsupported (for now)
  EList _ -> Left "List not supported yet (requires Data representation)"
  EHead e -> compile env (EApp (EVar "head") e)
  ETail e -> compile env (EApp (EVar "tail") e)
  EFold f z xs -> compile env (elab (EFold f z xs))
  EMatch{} -> compile env (elab (EMatch undefined undefined undefined undefined undefined))

  where
    bin f a b = do
      a' <- compile env a
      b' <- compile env b
      pure $ app (app (builtin f) a') b'

-- 🧲 5. Top-Level

compileToUPLC :: Expr -> Either String (Program UPLC.NamedDeBruijn DefaultUni DefaultFun ())
compileToUPLC e = Program () (UPLC.Version () 1 0 0) <$> compile [] (elab e)

printAST :: Text -> IO ()
printAST src = case parseExpr src of
  Left err -> putStrLn (errorBundlePretty err)
  Right ast -> print ast

printUPLC :: Text -> IO ()
printUPLC src = case parseExpr src of
  Left err -> putStrLn (errorBundlePretty err)
  Right expr -> case compileToUPLC expr of
    Left err -> putStrLn ("Error: " <> err)
    Right prog -> putStrLn (displayPlcDef prog)
