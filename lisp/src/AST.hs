module AST where

import Data.Maybe(maybeToList)
import Diagnostics(P, Diagn(..), Positioned(position))
import Parse.SExpr(SExpr(..))
import State(State, modifyState)

data Function

data Expr
  = Quote  P (SExpr P)
  | If     P Expr Expr Expr
  | App    P Expr [Expr]
  | Lambda P [String] Body
  | Begin  P Body
  | Let    P [(String, Expr)] Body
  | Setq   P String Expr
  | Symbol P String
  | IntLit P Int
  | StrLit P String
  | Neg    P Expr
  | Add    P Expr Expr
  | Sub    P Expr Expr
  | Mul    P Expr Expr
  | Div    P Expr Expr
  | Rem    P Expr Expr
  | And    P Expr Expr
  | Or     P Expr Expr
  | Not    P Expr
  | BitAnd P Expr Expr
  | BitOr  P Expr Expr
  | BitNot P Expr
  | Shl    P Expr Expr
  | Shr    P Expr Expr
  | Eq     P Expr Expr
  | Neq    P Expr Expr
  | Lt     P Expr Expr
  | Le     P Expr Expr
  | Gt     P Expr Expr
  | Ge     P Expr Expr
  deriving (Eq, Show)

data Body = Body [DefExpr] Expr
  deriving (Eq, Show)

data DefExpr
  = Expr   P Expr
  | DefFun P String [String] Body
  | DefVar P String Expr
  deriving (Eq, Show)

data Ctx = Ctx [Diagn]

err :: P -> String -> State Ctx (Maybe t)
err p msg = do
  modifyState $ \(Ctx ds) -> Ctx (DErr p msg : ds)
  return Nothing

hasErr :: Ctx -> Bool
hasErr (Ctx (_:_)) = True
hasErr (Ctx [])     = False

parseExpr :: SExpr P -> State Ctx (Maybe Expr)
parseExpr (SSymbol p sym)               = pure $ Just $ Symbol p sym
parseExpr (SInt p i)                    = pure $ Just $ IntLit p i
parseExpr (SString p s)                 = pure $ Just $ StrLit p s
parseExpr (SCons p (SSymbol symP sym) sArgs) = case (sym, sArgs) of
  ("quote", SCons _ q (SSymbol _ "nil")) -> pure $ Just $ Quote p q
  ("quote", _) ->
    err p "quote syntax: (quote DATUM:sexpr)"

  ("if", (SCons _ sCond (SCons _ sThen (SCons _ sElse (SSymbol _ "nil"))))) -> do
    cond <- parseExpr sCond
    then' <- parseExpr sThen
    else' <- parseExpr sElse
    return $ If p <$> cond <*> then' <*> else'
  ("if", _) ->
    err p "if syntax: (if COND:expr THEN:expr ELSE:expr)"

  ("lambda", (SCons _ sParams sBody)) -> do
    params <- parseList parseSym sParams
    body <- parseBody sBody
    return $ Lambda p <$> params <*> body
  ("lambda", _) ->
    err p "lambda syntax: (lambda (ARG1:sym ... ARGN:sym) BODY:body), N >= 0"

  ("begin", sBody) -> do
    body <- parseBody sBody
    return $ Begin p <$> body

  ("let", (SCons _ sAssigns@(SCons _ _ _) sBody)) -> do
    assigns <- parseList parseAssign sAssigns
    body <- parseBody sBody
    return $ do
      nonEmptyAssigns@(_:_) <- assigns
      Let p nonEmptyAssigns <$> body
    where
      parseAssign (SCons _ (SSymbol _ var) (SCons _ sVal (SSymbol _ "nil"))) = do
        val <- parseExpr sVal
        return $ (,) var <$> val
      parseAssign sexpr =
        err (position sexpr) "assignment syntax: (VAR:sym VAL:expr)"
  ("let", _) ->
    err p "let syntax: (let ((VAR1:sym VAL1:expr) ... (VARN:sym VALN:expr)) BODY:body), N >= 1"

  ("setq", (SCons _ (SSymbol _ var) (SCons _ sVal (SSymbol _ "nil")))) -> do
    val <- parseExpr sVal
    return $ Setq p var <$> val
  ("setq", _) ->
    err p "setq syntax: (setq VAR:sym VAL:expr)"

  ("define", _) ->
    err p "definition is not allowed where an expression is required"

  ("+", _)   -> binary Add
  ("-", _) -> case sArgs of
    SCons _ _ (SSymbol _ "nil") -> unary Neg
    SCons _ _ (SCons _ _ (SSymbol _ "nil")) -> binary Sub
    _ -> err p "- syntax: (- ARG:expr) or (- LEFT:expr RIGHT:expr)"
  ("*", _)   -> binary Mul
  ("/", _)   -> binary Div
  ("%", _)   -> binary Rem
  ("and", _) -> binary And
  ("or", _)  -> binary Or
  ("not", _) -> unary Not
  ("&", _)   -> binary BitAnd
  ("|", _)   -> binary BitOr
  ("~", _)   -> unary BitNot
  ("<<", _)  -> binary Shl
  (">>", _)  -> binary Shr
  ("==", _)  -> binary Eq
  ("!=", _)  -> binary Neq
  ("<", _)   -> binary Lt
  ("<=", _)  -> binary Le
  (">", _)   -> binary Gt
  (">=", _)  -> binary Ge

  (_, _) -> do
    args <- parseList parseExpr sArgs
    return $ App p (Symbol symP sym) <$> args
  where
    unary ctor = case sArgs of
      SCons _ sArg (SSymbol _ "nil") -> do
        arg <- parseExpr sArg
        return $ ctor p <$> arg
      _ -> err p $ sym ++ " syntax: (" ++ sym ++ " ARG:expr)"

    binary ctor = case sArgs of
      SCons _ sLeft (SCons _ sRight (SSymbol _ "nil")) -> do
        left <- parseExpr sLeft
        right <- parseExpr sRight
        return $ ctor p <$> left <*> right
      _ -> err p $ sym ++ " syntax: (" ++ sym ++ " LEFT:expr RIGHT:expr)"
parseExpr (SCons p sRcv sArgs) = do
  rcv <- parseExpr sRcv
  args <- parseList parseExpr sArgs
  return $ App p <$> rcv <*> args

parseDefExpr :: SExpr P -> State Ctx (Maybe DefExpr)
parseDefExpr (SCons p (SSymbol _ "define") tl) = case tl of
  (SCons _ (SSymbol _ name) (SCons _ sVal (SSymbol _ "nil"))) -> do
    val <- parseExpr sVal
    return $ DefVar p name <$> val
  (SCons _ (SCons _ (SSymbol _ name) sParams) sBody) -> do
    params <- parseList parseSym sParams 
    body <- parseBody sBody
    return $ DefFun p name <$> params <*> body
  _ ->
    err p "define syntax: (define VAR:sym VAL:expr) or (define (FUN:sym ARG1:sym ... ARGN:sym) BODY:body), N >= 0"
parseDefExpr sExpr = do
  expr <- parseExpr sExpr
  return $ Expr (position sExpr) <$> expr

parseSym :: SExpr P -> State Ctx (Maybe String)
parseSym (SSymbol _ sym) = pure $ Just sym
parseSym s = err (position s) "symbol expected"

parseBody :: SExpr P -> State Ctx (Maybe Body)
parseBody (SCons _ sExpr (SSymbol _ "nil")) = do
  expr <- parseExpr sExpr
  return $ Body [] <$> expr
parseBody (SCons _ sDefExpr tl) = do
  defExpr <- parseDefExpr sDefExpr
  body <- parseBody tl
  return $ append <$> defExpr <*> body
  where
    append defExpr (Body des e) = Body (defExpr:des) e
parseBody s = err (position s) "body expected"

parseList :: (SExpr P -> State Ctx (Maybe a)) -> SExpr P -> State Ctx (Maybe [a])
parseList _ (SSymbol _ "nil") = pure $ Just []
parseList f (SCons _ sEl sEls)  = do
  el <- f sEl
  els <- parseList f sEls
  return $ ((maybeToList el) ++) <$> els
parseList _ s = err (position s) "list expected"
