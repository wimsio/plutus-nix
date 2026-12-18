# 📘 DSL Plutus Demo — Step-by-Step (Beginner Edition)

## 📑 Table of Contents

0. 🧭 DSL Plutus Demo benefits
1. 🧰 Setup & How to Run
2. 🗂 File Skeleton & Imports
3. 🧱 AST (the mini language you parse)
4. 🧮 Parser (build it piece by piece)
5. ♻️ Elaboration (desugaring)
6. ⚙️ UPLC Codegen Helpers
7. 🔗 Compiling Each DSL Construct → UPLC
8. 📦 Lists via `chooseList` (null/head/tail)
9. 🧪 Run the Pipeline (parse → UPLC) with Examples
10. 🔢 De Bruijn Indices (visual)
11. 🧯 Gotchas & Fixes
12. 📚 Glossary
13. 🧩 Exercises with Solutions

## DSL Plutus Demo benefits : **new Haskell / Plutus developers**

*why this is one of the best stepping stones* to mastering on-chain Cardano programming. It might be abstract and intimidating but this try minimize frustrations. Read the benefits below.

## 🧭 0 a). It bridges the gap between **Haskell** and **Plutus Core**

Plutus Core (UPLC) is the *on-chain execution language* for Cardano smart contracts.
However, it’s **very low-level** — full of De Bruijn indices, builtins, and lambda calculus expressions.

New developers often struggle to see **how Haskell code becomes Plutus Core**.
This demo makes that process *visible and testable* step-by-step:

| DSL Concept               | Corresponding Plutus Concept    |
| ------------------------- | ------------------------------- |
| `let x = 3 in x + 1`      | Lambda + Application            |
| `if c then t else e`      | Builtin `ifThenElse`            |
| `\x -> x`                 | `LamAbs` with De Bruijn index 0 |
| `match xs with [] -> ...` | `chooseList` builtin            |

> 💡 *They see the actual Plutus Core printed — not hidden behind Template Haskell or the compiler.*

## ⚙️ b). It teaches **how compilers work**, using Plutus as context

Each part of the file is a **real compiler phase**:

| Section               | What it teaches                         |
| --------------------- | --------------------------------------- |
| **AST**               | Data structures for representing code   |
| **Parser**            | How source text is transformed into AST |
| **Elaboration**       | Desugaring: simplifying user syntax     |
| **Codegen**           | Converting to Untyped Plutus Core       |
| **De Bruijn indices** | Variable binding without names          |

By exploring this file, a beginner learns the **foundations of language design** — which are the same principles IOHK used to design PlutusTx.

## 🔍 c). It’s interactive — you can **experiment instantly in GHCi**

In a few lines, they can type:

```haskell
printUPLC "if true then 1 else 0"
printUPLC "\\x -> x + 1"
printUPLC "match xs with [] -> 0 | x:xs -> x"
```

And **see the real Plutus Core program** appear.
This immediate feedback helps them *connect abstract ideas to real on-chain syntax.*

> 🧠 “So that’s what Plutus actually runs!” — This kind of ‘aha’ moment is crucial.

## 🧩 d). It demystifies **De Bruijn indices**

Beginners constantly ask:

> “Why does my variable become a number in Plutus?”

This DSL demonstrates that naturally:

```haskell
\x -> \y -> x
```

compiles to:

```
LamAbs x0 (LamAbs x1 (Var 1))
```

Now they understand:

* `x` is one binder up (index 1)
* `y` is the current binder (index 0)

That comprehension pays off when debugging real UPLC scripts or tracing PlutusTx outputs.

## 🪜 e). It provides a safe sandbox before writing real on-chain code

Before deploying contracts or touching plutus-apps, new devs can:

* Write DSL expressions in GHCi
* Understand lambda scopes, lists, and builtins
* Observe how `chooseList`, `ifThenElse`, etc. behave

It’s **zero-cost simulation** — no wallet, node, or blockchain required — but **the concepts are identical** to what happens on-chain.

## 💡 f). It helps them read **generated PlutusTx code**

After learning with this DSL, developers can open:

```haskell
{-# INLINABLE validator #-}
validator :: Integer -> Integer -> Bool
validator a b = a + b == 2
```

and understand:

* That `validator` will become a `LamAbs`
* That `a + b` becomes `apply (apply addInteger a) b`
* That variables are referenced by index

So, when they later run `plc` dumps from `plutus-tx`, it’s no longer alien — it’s **familiar**.

## 🧑‍🏫 g). It’s an ideal teaching tool for workshops & onboarding

Teachers or senior engineers can use it to show:

* How Haskell syntax maps to UPLC
* How to extend DSLs with new constructs
* How to test compilers using GHCi, not blockchains

> 🧩 Each phase (parse, elab, codegen) is a short, isolated example — perfect for explaining one concept at a time.

## 🚀 h). It builds confidence before diving into full PlutusTx

After a week with this DSL, a new developer:

* Understands lambda calculus structure
* Can trace `if/let/match` transformations
* Recognizes `chooseList`, `ifThenElse`, `addInteger`
* Isn’t afraid of De Bruijn indices or UPLC dumps

That makes them far faster at debugging PlutusTx, writing validators, or reading off-chain simulator logs.

### ✅ Benefits summary

**This demo is like “training wheels” for Plutus.**
It transforms what’s normally a black box (GHC → PlutusTx → UPLC) into a **transparent, testable learning environment** — written entirely in plain Haskell.

---

## 1) 🧰 Setup & How to Run

```bash
# build
cabal build

# open a REPL with your lib loaded
cabal repl
```

In GHCi:

```haskell
Prelude> :set -XOverloadedStrings
Prelude> import DslPlutusDemo
```

Two very useful helpers:

* `printAST :: Text -> IO ()` — show the **parsed AST** or a parse error
* `printUPLC :: Text -> IO ()` — **parse → desugar → compile to UPLC → pretty-print**

Use thes two(printAST,printUPLC) to test the DSL Plutus Demo as show below:





```haskell
-- Testing on the REPL - printAST function
Prelude DslPlutusDemo CGPlutusUtilsv1> printAST "let x = 3 in x + 4"
Prelude DslPlutusDemo CGPlutusUtilsv1> printAST "\\x -> x + 1"
Prelude DslPlutusDemo CGPlutusUtilsv1> printAST "if true then 1 else 0"
Prelude DslPlutusDemo CGPlutusUtilsv1> printAST "match xs with [] -> 0 | x:xs -> x"
-- Testing on the REPL - printUPLC function
Prelude DslPlutusDemo CGPlutusUtilsv1> printUPLC "let x = 3 in x + 4"
Prelude DslPlutusDemo CGPlutusUtilsv1> printUPLC "if true then 1 else 0"
Prelude DslPlutusDemo CGPlutusUtilsv1> printUPLC "\\x -> x * (x + 1)"
Prelude DslPlutusDemo CGPlutusUtilsv1> printUPLC "\\xs -> match xs with [] -> 0 | x:xs -> x" 
```
## 2) 🗂 File Skeleton & Imports

> These lines are already in your file; they enable parsing and UPLC emission.

```haskell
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
```

**What this means (in plain English):**

* We’ll parse `Text` using **Megaparsec**.
* We build **Untyped Plutus Core** (UPLC) terms and print them with `displayPlcDef`.

## 3) 🧱 AST (the mini language you parse)

> Your **Abstract Syntax Tree** describes the shapes of programs you accept.

```haskell
type NameText = Text
type Env = [NameText]

data Expr
  = EInt Integer | EBool Bool | EVar NameText
  | ELam NameText Expr | EApp Expr Expr
  | ELet NameText Expr Expr | EIf Expr Expr Expr
  | EAdd Expr Expr | EMul Expr Expr | EEq Expr Expr
  | ENeg Expr | ESub Expr Expr | EDiv Expr Expr | EMod Expr Expr
  | ELt Expr Expr | EGt Expr Expr | ELe Expr Expr | EGe Expr Expr | ENe Expr Expr
  | EAnd Expr Expr | EOr Expr Expr | ENot Expr
  | EList [Expr] | EHead Expr | ETail Expr | EFold Expr Expr Expr
  | EMatch Expr Expr NameText NameText Expr
  deriving (Eq, Show)
```

**Try it (AST print):**

```haskell
printAST "let x = 3 in x + 4"
```

**Expected (shape, simplified):**

```
ELet "x" (EInt 3) (EAdd (EVar "x") (EInt 4))
```

## 4) 🧮 Parser (build it piece by piece)

### 4.1 Lexing helpers

```haskell
type Parser = Parsec Void Text

spaceConsumer = L.space space1 (L.skipLineComment "--") (L.skipBlockComment "{-" "-}")
lexeme  = L.lexeme spaceConsumer
symbol  = L.symbol  spaceConsumer
parens  = between (symbol "(") (symbol ")")

reserved = ["let","in","if","then","else","true","false","match","with"]

ident :: Parser NameText
ident = (lexeme . try) $ do
  x <- T.pack <$> ((:) <$> letterChar <*> many (alphaNumChar <|> char '_'))
  if x `elem` reserved then fail "reserved word" else pure x
```

### 4.2 Atoms (the smallest parsable building blocks)

```haskell
pBool = (EBool True <$ symbol "true") <|> (EBool False <$ symbol "false")
pInt  = EInt <$> lexeme L.decimal
pVar  = EVar <$> ident
```

### 4.3 Structured atoms: λ, let, if, list, match

```haskell
pLam = do void (symbol "\\" <|> symbol "λ"); x <- ident; void (symbol "->"); ELam x <$> pExpr

pLet = do void (symbol "let"); x <- ident; void (symbol "="); e1 <- pExpr
          void (symbol "in"); e2 <- pExpr; pure (ELet x e1 e2)

pIf = do void (symbol "if"); c <- pExpr; void (symbol "then"); t <- pExpr
         void (symbol "else"); e <- pExpr; pure (EIf c t e)

pList = EList <$> between (symbol "[") (symbol "]") (pExpr `sepBy` symbol ",")
```

**Pattern matching form:**

```haskell
pMatch = do
  void (symbol "match"); scrut <- pExpr; void (symbol "with")
  void (symbol "[]"); void (symbol "->"); eNil <- pExpr
  void (symbol "|"); x <- ident; void (symbol ":"); xs <- ident
  void (symbol "->"); eCons <- pExpr
  pure (EMatch scrut eNil x xs eCons)
```

### 4.4 Application and operators

```haskell
pAtom = choice [pBool, pInt, pLet, pIf, pLam, pVar, pList, parens pExpr]

pApp = do f:args <- some pAtom; pure (foldl EApp f args)

makeLeftAssoc pTerm ops = do
  t <- pTerm
  let opP  = choice [ op <$ symbol s | (s, op) <- ops ]
      step acc = do f <- opP; rhs <- pTerm; pure (f acc rhs)
      rest acc = (step acc >>= rest) <|> pure acc
  rest t

pMul   = makeLeftAssoc pApp  [("*", EMul), ("/", EDiv), ("%", EMod)]
pAdd   = makeLeftAssoc pMul  [("+", EAdd), ("-", ESub)]
pCmp   = makeLeftAssoc pAdd  [("==", EEq), ("!=", ENe), ("<", ELt), ("<=", ELe), (">", EGt), (">=", EGe)]
pLogic = makeLeftAssoc pCmp  [("&&", EAnd), ("||", EOr)]

-- IMPORTANT: match must bind at the top level, before infix layers.
pExpr = pMatch <|> pLogic

parseExpr = parse (spaceConsumer *> pExpr <* eof) "<dsl>"
```

**Try it:**

```haskell
printAST "\\x -> x + 1"
printAST "if true then 1 else 0"
printAST "match xs with [] -> 0 | x:xs -> x"
```

## 5) ♻️ Elaboration (desugaring)

**Why:** Keep codegen simple by rewriting sugar into a tiny core (`ELam`, `EApp`, `EIf`, basic ops).

```haskell
elab = \case
  ELet x e1 e2 -> EApp (ELam x (elab e2)) (elab e1)
  ELam x e     -> ELam x (elab e)
  EApp f a     -> EApp (elab f) (elab a)
  EIf c t e    -> EIf (elab c) (elab t) (elab e)

  -- match xs with [] -> eNil | x:xs -> eCons
  EMatch scrut eNil x xs eCons ->
    ELet "__scrut" (elab scrut) $
      EIf (EApp (EVar "null") (EVar "__scrut"))
          (elab eNil)
          (ELet x  (EApp (EVar "head") (EVar "__scrut")) $
           ELet xs (EApp (EVar "tail") (EVar "__scrut")) (elab eCons))

  -- fold f z xs  ~~>  if xs==[] then z else f (head xs) (fold f z (tail xs))
  EFold f z xs ->
    elab (EIf (EEq xs (EList []))
              z
              (EApp (EApp f (EHead xs)) (EFold f z (ETail xs))))

  -- pass-throughs
  EAdd a b -> EAdd (elab a) (elab b)
  EMul a b -> EMul (elab a) (elab b)
  EEq  a b -> EEq  (elab a) (elab b)
  EHead e  -> EHead (elab e)
  ETail e  -> ETail (elab e)
  other    -> other
```

**See it:**

```haskell
printAST "match xs with [] -> 0 | x:xs -> x"
-- You should see it turned into lets + if + null/head/tail calls
```

## 6) ⚙️ UPLC Codegen Helpers

```haskell
ixOf x env = case [i | (i,y) <- zip [0..] env, y==x] of (i:_) -> Right i; [] -> Left ("unbound variable: " <> T.unpack x)

uInt  n = UPLC.Constant () (Some (ValueOf DefaultUniInteger n))
uBool b = UPLC.Constant () (Some (ValueOf DefaultUniBool b))
varN  n = UPLC.Var () (UPLC.NamedDeBruijn (T.pack ("x" <> show n)) (fromIntegral n))
builtin f = UPLC.Builtin () f
lam name body = UPLC.LamAbs () (UPLC.NamedDeBruijn name 0) body
app f x = UPLC.Apply () f x
```

## 7) 🔗 Compiling Each DSL Construct → UPLC

```haskell
compile :: Env -> Expr -> Either String (UPLC.Term UPLC.NamedDeBruijn DefaultUni DefaultFun ())
compile env = \case
  -- built-in list utilities (see §8)
  EVar "null" -> Right $
    lam "xs" $
      app (app (app (builtin ChooseList) (varN 0))
               (lam "h" (lam "t" (uBool False))))
          (uBool True)

  EVar "head" -> Right $
    lam "xs" $
      app (app (app (builtin ChooseList) (varN 0))
               (lam "h" (lam "t" (varN 1))))
          (builtin Trace)       -- “error on empty”

  EVar "tail" -> Right $
    lam "xs" $
      app (app (app (builtin ChooseList) (varN 0))
               (lam "h" (lam "t" (varN 0))))
          (builtin Trace)

  -- variables / literals / λ / application
  EVar x  -> varN <$> ixOf x env
  EInt n  -> Right (uInt n)
  EBool b -> Right (uBool b)
  ELam x e -> lam x <$> compile (x:xenv) e where xenv = env
  ELam x e -> lam x <$> compile (x : env) e
  EApp f a -> app <$> compile env f <*> compile env a

  -- arithmetic
  EAdd a b -> bin AddInteger a b
  ESub a b -> bin SubtractInteger a b
  EMul a b -> bin MultiplyInteger a b
  EDiv a b -> bin DivideInteger a b
  EMod a b -> bin ModInteger a b
  ENeg e   -> compile env (ESub (EInt 0) e)

  -- comparisons
  EEq a b  -> bin EqualsInteger a b
  ELt a b  -> bin LessThanInteger a b
  ELe a b  -> bin LessThanEqualsInteger a b
  EGt a b  -> compile env (ENot (ELe a b))
  EGe a b  -> compile env (ENot (ELt a b))
  ENe a b  -> compile env (ENot (EEq a b))

  -- logic
  EAnd a b -> compile env (EIf a b (EBool False))
  EOr  a b -> compile env (EIf a (EBool True) b)
  ENot e   -> compile env (EIf e (EBool False) (EBool True))

  -- conditionals
  EIf c t e -> do c' <- compile env c; t' <- compile env t; e' <- compile env e
                  pure $ app (app (app (builtin IfThenElse) c') t') e'

  -- let
  ELet x e1 e2 -> do e1' <- compile env e1; e2' <- compile (x:env) e2
                     pure $ app (lam x e2') e1'

  -- not implemented as concrete values (see §8 and Gotchas)
  EList _   -> Left "List not supported yet (requires Data representation)"
  EHead e   -> compile env (EApp (EVar "head") e)
  ETail e   -> compile env (EApp (EVar "tail") e)
  EFold f z xs -> compile env (elab (EFold f z xs))
  EMatch{}  -> Left "Pattern should be eliminated by elab first (this is unexpected here)."

  where
    bin f a b = do a' <- compile env a; b' <- compile env b
                   pure $ app (app (builtin f) a') b'
```

> **Note**: Pattern-matching (`EMatch`) is supposed to be **removed by `elab`** before codegen. You should only see `ELet`/`EIf`/`EApp`/`ELam` after desugaring.

## 8) 📦 Lists via `chooseList` (null/head/tail)

We don’t emit real list constants to UPLC in this version. Instead we compile **functions** that *operate on* a list-like input using `chooseList`:

* `null xs` = `chooseList xs (\h t -> False) True`
* `head xs` = `chooseList xs (\h t -> h) trace`
* `tail xs` = `chooseList xs (\h t -> t) trace`

This is enough for:

```haskell
match xs with [] -> eNil | x:xs -> eCons
```

and for folds once elaborated.

## 9) 🧪 Run the Pipeline (parse → UPLC)

### 9.1 Let + arithmetic

```haskell
printUPLC "let x = 3 in x + 4"
```

**You should see** a PLC program using `addInteger` (formatted by `displayPlcDef`), something like:

```
(program
  1.0.0
  [(lam x [ [ (builtin addInteger) x ] (con integer 4)]) (con integer 3)]
)
```

### 9.2 If expression

```haskell
printUPLC "if true then 1 else 0"
```

**You should see** `ifThenElse` on a `con bool True`:

```
(program
  1.0.0
  [ [ [ (builtin ifThenElse) (con bool True) ] (con integer 1) ] (con integer 0) ]
)
```

### 9.3 Lambda with arithmetic

```haskell
printUPLC "\\x -> x * (x + 1)"
```

**You should see** a `(lam x ...)` with `multiplyInteger` and `addInteger`.

### 9.4 Pattern match on lists (via chooseList)

```haskell
printUPLC "\\xs -> match xs with [] -> 0 | x:xs -> x"
```

**You should see**:

* an outer `(lam xs ...)`
* an inner `ifThenElse (null xs) ...`
* the `null`, `head`, `tail` expansions using `chooseList` as per §8.

## 10) 🔢 De Bruijn Indices (visual)

Think **“how many lambdas outward”** to reach the binder.

* `\x -> x`:

  * inside the body, `x` is index **0** (the innermost binder).
* `\x -> \y -> x + y`:

  * inside the inner body, environment = `[y, x]`
  * `y` is **0**, `x` is **1**.

**Why you see names like `x0`, `x1` in printed PLC**
The `NamedDeBruijn` carries both a human-readable hint (`"x0"`) and the numeric index. The index is what matters to the evaluator.

## 11) 🧯 Gotchas & Fixes

* **Parse error around `match`**
  Make sure **`pExpr = pMatch <|> pLogic`** so `match` is recognized before infix parsing.

* **“unbound variable: null/head/tail”**
  Those names are special-cased **in `compile`**. Use *exactly* `"null"`, `"head"`, `"tail"` or let `elab` create them (from `EMatch` or `EFold`).

* **Lists not supported**
  `EList` parses but we **don’t emit** real UPLC list literals in this version. Use `match` / `fold` that *operate* via `chooseList`, or extend codegen to real lists if needed.

* **`EMatch` reaching codegen**
  That means `elab` didn’t run. Always call codegen with `compile [] (elab e)` (the file already does this in `compileToUPLC`).

## 12) 📚 Glossary

* **AST**: in-memory tree for your program.
* **Desugaring**: rewrite nice syntax into a tiny core.
* **UPLC**: Untyped Plutus Core (what runs on-chain).
* **Builtin**: primitive like `addInteger`, `ifThenElse`, `chooseList`.
* **De Bruijn index**: number of binders between a variable and its definition.
* **Megaparsec**: Haskell parser combinator lib.

## 13) 🧩 Exercises (with solutions)

### Ex 1 — See the desugared `match`

**Do:**

```haskell
printAST "match xs with [] -> 0 | x:xs -> x"
```

**You should see:** a chain of `ELet "__scrut" ...` + `EIf (EApp (EVar "null") ...) ...` and `head`/`tail` calls.

### Ex 2 — De Bruijn practice

**Q:** In `\\x -> \\y -> x`, what is the index of `x`?
**A:** `1` (because inside the inner λ, the environment is `[y, x]`).

### Ex 3 — Add unary minus and test

**Already supported** as `ENeg e` via `0 - e`.
**Do:**

```haskell
printUPLC "-(1 + 2)"         -- write as "0 - (1 + 2)" in DSL, or ensure your parser supports prefix -
printUPLC "let n = 10 in 0 - n"
```

### Ex 4 — Derive `>` and `>=`

**Explanation:** we compile `>` as `not (<=)` and `>=` as `not (<)`.
**Try:**

```haskell
printUPLC "3 > 2"
printUPLC "3 >= 3"
```

**Look for:** the `ifThenElse` pattern implementing boolean `not`.

### Ex 5 — A fold by elaboration

Even though lists aren’t concrete, you can **see** the elaborated shape:

```haskell
printAST "fold f z xs"   -- if xs==[] then z else f (head xs) (fold f z (tail xs))
```

