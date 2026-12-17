module AST.ParseSpec (spec) where

import AST
import Control.Monad (forM_)
import Diagnostics (Diagn(..), P(Pos))
import Parse.SExpr (SExpr(..), parseSexpr, parseSexprs)
import State (State, runState)
import Test.Hspec (Expectation, Spec, describe, it, shouldBe)

-- Every test enters through text. Only the resulting AST and diagnostic
-- positions are observed; no assertions depend on the intermediate S-expression.
parseAST :: (SExpr P -> State Ctx (Maybe a)) -> String -> Either P (Maybe a, [P])
parseAST parser input = do
  sexpr <- parseSexpr input
  let (ast, positions, _) = observeConversion (parser sexpr) (Ctx [])
  pure (ast, positions)

parseSource :: String -> (Maybe Body, [P])
parseSource source =
  let (body, diagnostics) = parse source
  in (body, map diagnosticPosition diagnostics)

diagnosticPosition :: Diagn -> P
diagnosticPosition (DErr pos _) = pos
diagnosticPosition (DWarn pos _) = pos

-- Observe the stored order directly: diagnostics are newest-first in Ctx.
observeConversion :: State Ctx a -> Ctx -> (a, [P], Bool)
observeConversion action initial =
  let (value, ctx@(Ctx diagnostics)) = runState action initial
  in (value, map diagnosticPosition diagnostics, hasErr ctx)

p :: Int -> P
p = Pos 1

accepts :: (Eq a, Show a) => (SExpr P -> State Ctx (Maybe a)) -> String -> a -> Expectation
accepts parser input ast = parseAST parser input `shouldBe` Right (Just ast, [])

rejects :: (Eq a, Show a) => (SExpr P -> State Ctx (Maybe a)) -> [(String, [P])] -> Spec
rejects parser cases = forM_ cases $ \(input, positions) ->
  it ("rejects " ++ show input) $
    parseAST parser input `shouldBe` Right (Nothing, positions)

spec :: Spec
spec = do
  describe "programs" $ do
    it "accepts a single literal without a wrapper" $
      parseSource "42" `shouldBe` (Just (Body [] (IntLit (p 1) 42)), [])

    it "treats consecutive atoms as body expressions" $
      parseSource "1 2" `shouldBe`
        (Just (Body [Expr (p 1) (IntLit (p 1) 1)] (IntLit (p 3) 2)), [])

    it "keeps parentheses as application syntax" $
      parseSource "(f 42)" `shouldBe`
        (Just (Body [] (App (p 1) (Symbol (p 2) "f") [IntLit (p 4) 42])), [])

    it "reads definitions and a final expression with original file positions" $
      parseSource "; header\r\n\t(define x 7)\r\n(+ x 1); done" `shouldBe`
        (Just (Body [DefVar (Pos 2 9) "x" (IntLit (Pos 2 19) 7)]
          (Add (Pos 3 1) (Symbol (Pos 3 4) "x") (IntLit (Pos 3 6) 1))), [])

    it "parses function definitions before their calls" $
      parseSource "(define (f x) x)\n(f 42)" `shouldBe`
        (Just (Body [DefFun (p 1) "f" ["x"] (Body [] (Symbol (p 15) "x"))]
          (App (Pos 2 1) (Symbol (Pos 2 2) "f") [IntLit (Pos 2 4) 42])), [])

    it "accepts a list of S-expressions through the low-level program parser" $ do
      let converted = do
            forms <- parseSexprs "1\n2"
            pure $ observeConversion (parseProgram forms) (Ctx [])
      converted `shouldBe` Right
        (Just (Body [Expr (p 1) (IntLit (p 1) 1)] (IntLit (Pos 2 1) 2)), [], False)

    forM_ ["", " \t\r\n", "; only a comment"] $ \source ->
      it ("requires a final expression in " ++ show source) $
        parseSource source `shouldBe` (Nothing, [p 1])

    forM_ [("(define x 1)", p 1), ("1\n(define (f) 2)", Pos 2 1)] $ \(source, pos) ->
      it ("rejects a final definition in " ++ show source) $
        parseSource source `shouldBe` (Nothing, [pos])

    it "collects errors from later forms in discovery order" $
      parseSource "(define)\n(if)\n42" `shouldBe` (Nothing, [p 1, Pos 2 1])

    it "continues through an invalid initializer and final expression" $
      parseSource "(define x (if))\n(setq)" `shouldBe` (Nothing, [p 11, Pos 2 1])

    forM_ [("(f (if) 2)\n42", p 4), ("(define (f x 1) x)\n(f 2)", p 14),
           ("(let ((bad) (x 1)) x)", p 7)] $ \(source, pos) ->
      it ("suppresses partially recovered programs for " ++ show source) $
        parseSource source `shouldBe` (Nothing, [pos])

    forM_ [("42\n(", Pos 2 2), ("42\n)", Pos 2 1), ("1\n0x", Pos 2 3),
           ("(if)\n(", Pos 2 2)] $ \(source, pos) ->
      it ("reports malformed text in " ++ show source) $
        parseSource source `shouldBe` (Nothing, [pos])

  describe "atoms and applications" $ do
    forM_ [("name", Symbol (p 1) "name"), ("nil", Symbol (p 1) "nil")
          , ("()", Symbol (p 1) "nil"), ("0x2a", IntLit (p 1) 42)
          , ("0b101", IntLit (p 1) 5), ("0o17", IntLit (p 1) 15)
          , ("1_024", IntLit (p 1) 1024), ("'A'", IntLit (p 1) 65)
          ] $ \(input, ast) -> it ("reads " ++ show input) $ accepts parseExpr input ast

    it "preserves positions through comments, CRLF and tabs" $
      accepts parseExpr "; header\r\n\t(f ; arguments\r\n\t\t7 x)"
        (App (Pos 2 9) (Symbol (Pos 2 10) "f")
          [IntLit (Pos 3 17) 7, Symbol (Pos 3 19) "x"])

    it "allows calls without arguments" $
      accepts parseExpr "(f)" (App (p 1) (Symbol (p 2) "f") [])

    it "parses a computed receiver" $
      accepts parseExpr "((lambda (x) x) 2)"
        (App (p 1) (Lambda (p 2) ["x"] (Body [] (Symbol (p 14) "x"))) [IntLit (p 17) 2])

    it "leaves receiver type checking to later passes" $
      accepts parseExpr "(1 2)" (App (p 1) (IntLit (p 2) 1) [IntLit (p 4) 2])

    rejects parseExpr [("(f . tail)", [p 6]), ("(1 . tail)", [p 6])]

  describe "string literals" $ do
    forM_ [("\"\"", ""), ("\"text\"", "text")
          , ("\" a ; (b) \"", " a ; (b) "), ("\"λ привет\"", "λ привет")
          , ("\"a\\n\\r\\t\\'\\\"\\\\\\41\\00z\"", "a\n\r\t'\"\\A\0z")
          ] $ \(input, value) -> it ("reads " ++ show input) $
            accepts parseExpr input (StrLit (p 1) value)
    it "preserves the opening quote position after comments, CRLF and tabs" $
      accepts parseExpr "; header\r\n\t\"a\\n\"" (StrLit (Pos 2 9) "a\n")
    it "preserves string arguments and their positions" $
      accepts parseExpr "(f \"x\" \"\")"
        (App (p 1) (Symbol (p 2) "f") [StrLit (p 4) "x", StrLit (p 8) ""])
    it "leaves string receiver type checking to later passes" $
      accepts parseExpr "(\"f\" 1)" (App (p 1) (StrLit (p 2) "f") [IntLit (p 6) 1])
    it "allows strings as definition values" $
      accepts parseDefExpr "(define x \"value\")" (DefVar (p 1) "x" (StrLit (p 11) "value"))
    it "allows strings as preceding and final body expressions" $
      accepts parseExpr "(begin \"a\" \"b\")"
        (Begin (p 1) (Body [Expr (p 8) (StrLit (p 8) "a")] (StrLit (p 12) "b")))

  describe "fixed-arity operators" $ do
    let unaryOps = [("not", \pos arg -> Cond pos (Not arg)), ("~", BitNot)]
        binaryOps =
          [("+", Add), ("-", Sub), ("*", Mul), ("/", Div), ("%", Rem)
          , ("&", BitAnd), ("|", BitOr), ("<<", Shl), (">>", Shr)
          ] ++
          [(sym, \pos left right -> Cond pos (ctor left right))
          | (sym, ctor) <- [("and", And), ("or", Or), ("==", Eq), ("!=", Neq)
                          , ("<", Lt), ("<=", Le), (">", Gt), (">=", Ge)]]
    forM_ unaryOps $ \(sym, ctor) -> describe sym $ do
      let n = length sym
      it "parses exactly one operand with its position" $
        accepts parseExpr ("(" ++ sym ++ " x)") (ctor (p 1) (Symbol (p (n + 3)) "x"))
      it "leaves string operand type checking to later passes" $
        accepts parseExpr ("(" ++ sym ++ " \"text\")") (ctor (p 1) (StrLit (p (n + 3)) "text"))
      rejects parseExpr
        [("(" ++ sym ++ args ++ ")", [p 1])
        | args <- ["", " x y", " x y z", " . tail", " . (x . tail)"]]
      rejects parseExpr
        [("(" ++ sym ++ " (if))", [p (n + 3)])
        , ("(" ++ sym ++ " (setq))", [p (n + 3)])]

    forM_ binaryOps $ \(sym, ctor) -> describe sym $ do
      let n = length sym
      it "parses exactly two operands in order with their positions" $
        accepts parseExpr ("(" ++ sym ++ " 7 x)")
          (ctor (p 1) (IntLit (p (n + 3)) 7) (Symbol (p (n + 5)) "x"))
      it "leaves string operand type checking to later passes" $
        accepts parseExpr ("(" ++ sym ++ " \"a\" \"b\")")
          (ctor (p 1) (StrLit (p (n + 3)) "a") (StrLit (p (n + 7)) "b"))
      rejects parseExpr
        [("(" ++ sym ++ args ++ ")", [p 1])
        | args <- ["", " x", " x y z", " . tail", " . (x . tail)", " . (x . (y . tail))"]
        , (sym, args) /= ("-", " x")]
      rejects parseExpr
        [("(" ++ sym ++ " (if) x)", [p (n + 3)])
        , ("(" ++ sym ++ " x (if))", [p (n + 5)])
        , ("(" ++ sym ++ " (if) (setq))", [p (n + 8), p (n + 3)])
        , ("(" ++ sym ++ " (setq) x)", [p (n + 3)])]

    forM_ (map fst unaryOps ++ map fst binaryOps) $ \sym -> do
      it ("leaves the bare symbol " ++ sym ++ " unchanged") $
        accepts parseExpr sym (Symbol (p 1) sym)
      it ("leaves " ++ sym ++ " as an ordinary argument") $
        accepts parseExpr ("(f " ++ sym ++ ")")
          (App (p 1) (Symbol (p 2) "f") [Symbol (p 4) sym])

    it "preserves nested logical and comparison forms" $
      accepts parseExpr "(and (< x 3) (not y))"
        (Cond (p 1) (And (Cond (p 6) (Lt (Symbol (p 9) "x") (IntLit (p 11) 3)))
          (Cond (p 14) (Not (Symbol (p 19) "y")))))
    it "retains the conditional operand of short-circuit forms" $
      accepts parseExpr "(or 1 (setq x 2))"
        (Cond (p 1) (Or (IntLit (p 5) 1) (Setq (p 7) "x" (IntLit (p 15) 2))))
    it "allows arithmetic and calls as comparison operands" $
      accepts parseExpr "(== (+ x 1) (f y))"
        (Cond (p 1) (Eq (Add (p 5) (Symbol (p 8) "x") (IntLit (p 10) 1))
          (App (p 13) (Symbol (p 14) "f") [Symbol (p 16) "y"])))
    it "allows conditions as ordinary application arguments" $
      accepts parseExpr "(f (not x))"
        (App (p 1) (Symbol (p 2) "f") [Cond (p 4) (Not (Symbol (p 9) "x"))])
    it "keeps computed comparison receivers as ordinary applications" $
      accepts parseExpr "((begin <) x y)"
        (App (p 1) (Begin (p 2) (Body [] (Symbol (p 9) "<")))
          [Symbol (p 12) "x", Symbol (p 14) "y"])
    it "preserves nested arithmetic and shift positions across lines" $
      accepts parseExpr "(<< ; value\n  (+ 1 2)\n  3)"
        (Shl (p 1) (Add (Pos 2 3) (IntLit (Pos 2 6) 1) (IntLit (Pos 2 8) 2))
          (IntLit (Pos 3 3) 3))
    it "keeps computed receivers as ordinary applications without arity checks" $
      accepts parseExpr "((begin +) 1 2 3)"
        (App (p 1) (Begin (p 2) (Body [] (Symbol (p 9) "+")))
          [IntLit (p 12) 1, IntLit (p 14) 2, IntLit (p 16) 3])
    it "leaves similar symbol names as ordinary applications" $
      accepts parseExpr "(+extra 1)" (App (p 1) (Symbol (p 2) "+extra") [IntLit (p 9) 1])
    it "does not check operator arity inside quoted data" $
      accepts parseExpr "(quote (+))"
        (Quote (p 1) (SCons (p 8) (SSymbol (p 9) "+") (SSymbol (p 10) "nil")))

  describe "unary negation" $ do
    forM_ [("(- 7)", IntLit (p 4) 7), ("(- x)", Symbol (p 4) "x")
          , ("(- \"text\")", StrLit (p 4) "text")
          ] $ \(input, operand) -> it ("parses " ++ show input) $
            accepts parseExpr input (Neg (p 1) operand)
    it "preserves nested negation and subtraction with operand positions" $
      accepts parseExpr "(- (- 7) (- x 2))"
        (Sub (p 1) (Neg (p 4) (IntLit (p 7) 7))
          (Sub (p 10) (Symbol (p 13) "x") (IntLit (p 15) 2)))
    it "allows subtraction as the negated operand" $
      accepts parseExpr "(- (- x y))"
        (Neg (p 1) (Sub (p 4) (Symbol (p 7) "x") (Symbol (p 9) "y")))
    it "keeps computed receivers as ordinary applications" $
      accepts parseExpr "((begin -) x)"
        (App (p 1) (Begin (p 2) (Body [] (Symbol (p 9) "-"))) [Symbol (p 12) "x"])
    it "preserves the existing tokenisation of signed-looking symbols" $
      accepts parseExpr "-7" (Symbol (p 1) "-7")
    it "preserves quoted negation as data" $
      accepts parseExpr "(quote (- 1))"
        (Quote (p 1) (SCons (p 8) (SSymbol (p 9) "-")
          (SCons (p 11) (SInt (p 11) 1) (SSymbol (p 12) "nil"))))
    rejects parseExpr [("(- (if))", [p 4]), ("(- (setq))", [p 4])]

  describe "quote" $ do
    forM_ [("(quote x)", SSymbol (p 8) "x")
          , ("(quote 7)", SInt (p 8) 7)
          , ("(quote ())", SSymbol (p 8) "nil")
          , ("(quote \"a\\n\")", SString (p 8) "a\n")
          , ("(quote (a . b))", SCons (p 8) (SSymbol (p 9) "a") (SSymbol (p 13) "b"))
          , ("(quote (if))", SCons (p 8) (SSymbol (p 9) "if") (SSymbol (p 11) "nil"))
          ] $ \(input, datum) -> it ("preserves the datum in " ++ show input) $
            accepts parseExpr input (Quote (p 1) datum)
    rejects parseExpr [("(quote)", [p 1]), ("(quote a b)", [p 1]), ("(quote . a)", [p 1])]

  describe "if" $ do
    it "accepts a condition expression as its test" $
      accepts parseExpr "(if (< x 3) 1 2)"
        (If (p 1) (Cond (p 5) (Lt (Symbol (p 8) "x") (IntLit (p 10) 3)))
          (IntLit (p 13) 1) (IntLit (p 15) 2))
    it "parses all three operands in order" $
      accepts parseExpr "(if c 1 2)"
        (If (p 1) (Symbol (p 5) "c") (IntLit (p 7) 1) (IntLit (p 9) 2))
    rejects parseExpr
      [("(if)", [p 1]), ("(if c 1)", [p 1]), ("(if c 1 2 3)", [p 1])
      , ("(if . c)", [p 1])
      , ("(if (if) 1 2)", [p 5]), ("(if c (if) 2)", [p 7]), ("(if c 1 (if))", [p 9])
      , ("(if (if) (setq) (lambda))", [p 17, p 10, p 5])
      ]

  describe "lambda and bodies" $ do
    it "allows no parameters and one final expression" $
      accepts parseExpr "(lambda () 1)" (Lambda (p 1) [] (Body [] (IntLit (p 12) 1)))
    it "preserves parameters and preceding expressions in order" $
      accepts parseExpr "(lambda (x y) x y)"
        (Lambda (p 1) ["x", "y"]
          (Body [Expr (p 15) (Symbol (p 15) "x")] (Symbol (p 17) "y")))
    it "parses a body directly from text" $
      accepts parseBody "((define x 1) (setq x 2) x)"
        (Body [DefVar (p 2) "x" (IntLit (p 12) 1)
              , Expr (p 15) (Setq (p 15) "x" (IntLit (p 23) 2))]
          (Symbol (p 26) "x"))
    rejects parseExpr
      [("(lambda)", [p 1]), ("(lambda . x)", [p 1]), ("(lambda ())", [p 11])
      , ("(lambda x 1)", [p 9]), ("(lambda (x . y) 1)", [p 14])
      , ("(lambda () (if))", [p 12])
      , ("(lambda () (define x 1))", [p 12])
      ]
    rejects parseBody [("()", [p 1]), ("x", [p 1]), ("(x . tail)", [p 6])]

  describe "begin" $ do
    it "allows a single final expression" $
      accepts parseExpr "(begin 1)" (Begin (p 1) (Body [] (IntLit (p 8) 1)))
    it "preserves nested bodies and preceding expressions in order" $
      accepts parseExpr "(begin 1 (begin 2) 3)"
        (Begin (p 1)
          (Body [Expr (p 8) (IntLit (p 8) 1)
                , Expr (p 10) (Begin (p 10) (Body [] (IntLit (p 17) 2)))]
            (IntLit (p 20) 3)))
    it "preserves definitions, preceding expressions and the final expression" $
      accepts parseExpr (unlines
        [ "(begin"
        , "  (define x 1)"
        , "  (define (id y) y)"
        , "  (setq x 2)"
        , "  (id x))"
        ])
        (Begin (p 1)
          (Body [DefVar (Pos 2 3) "x" (IntLit (Pos 2 13) 1)
                , DefFun (Pos 3 3) "id" ["y"] (Body [] (Symbol (Pos 3 18) "y"))
                , Expr (Pos 4 3) (Setq (Pos 4 3) "x" (IntLit (Pos 4 11) 2))]
            (App (Pos 5 3) (Symbol (Pos 5 4) "id") [Symbol (Pos 5 7) "x"])))
    rejects parseExpr
      [("(begin)", [p 7]), ("(begin . tail)", [p 10])
      , ("(begin . (1 . tail))", [p 15])
      , ("(begin (define x 1))", [p 8]), ("(begin 1 (define x 2))", [p 10])
      , ("(begin (if))", [p 8]), ("(begin 1 (if))", [p 10])
      , ("(begin (begin))", [p 14])
      , ("(begin (define) (setq))", [p 17, p 8])
      ]

  describe "let" $ do
    it "allows one binding" $
      accepts parseExpr "(let ((x 1)) x)"
        (Let (p 1) [("x", IntLit (p 10) 1)] (Body [] (Symbol (p 14) "x")))
    it "parses a binding list and a multi-expression body" $
      accepts parseExpr "(let ((x 1) (y 2)) x y)"
        (Let (p 1) [("x", IntLit (p 10) 1), ("y", IntLit (p 16) 2)]
          (Body [Expr (p 20) (Symbol (p 20) "x")] (Symbol (p 22) "y")))
    rejects parseExpr
      [("(let)", [p 1]), ("(let . x)", [p 1]), ("(let ())", [p 1])
      , ("(let () 1)", [p 1]), ("(let nil 1)", [p 1])
      , ("(let x 1)", [p 1]), ("(let ((x 1) . tail) 2)", [p 15])
      , ("(let () (if))", [p 1])
      , ("(let ((x 1)))", [p 13]), ("(let ((x 1)) (if))", [p 14])
      ]

  describe "setq" $ do
    it "parses a symbol and one value" $
      accepts parseExpr "(setq x (f 1))"
        (Setq (p 1) "x" (App (p 9) (Symbol (p 10) "f") [IntLit (p 12) 1]))
    rejects parseExpr
      [("(setq)", [p 1]), ("(setq x)", [p 1]), ("(setq x 1 2)", [p 1])
      , ("(setq 1 2)", [p 1]), ("(setq . x)", [p 1]), ("(setq x (if))", [p 9])
      ]

  describe "definitions" $ do
    it "parses a variable's value, not its argument list" $
      accepts parseDefExpr "(define x 1)" (DefVar (p 1) "x" (IntLit (p 11) 1))
    it "parses an expression-valued definition" $
      accepts parseDefExpr "(define x (f 1))"
        (DefVar (p 1) "x" (App (p 11) (Symbol (p 12) "f") [IntLit (p 14) 1]))
    it "allows a function without parameters" $
      accepts parseDefExpr "(define (f) 1)" (DefFun (p 1) "f" [] (Body [] (IntLit (p 13) 1)))
    it "parses parameters, local definitions and the final expression" $
      accepts parseDefExpr "(define (f x y) (define z x) z y)"
        (DefFun (p 1) "f" ["x", "y"]
          (Body [DefVar (p 17) "z" (Symbol (p 27) "x"), Expr (p 30) (Symbol (p 30) "z")]
            (Symbol (p 32) "y")))
    it "wraps ordinary expressions" $
      accepts parseDefExpr "7" (Expr (p 1) (IntLit (p 1) 7))
    rejects parseDefExpr
      [("(define)", [p 1]), ("(define x)", [p 1]), ("(define x 1 2)", [p 1])
      , ("(define . (x . 1))", [p 1]), ("(define 1 2)", [p 1])
      , ("(define (1 x) 2)", [p 1]), ("(define (f))", [p 12])
      , ("(define (f . x) 1)", [p 14]), ("(define x (if))", [p 11])
      , ("(if)", [p 1])
      ]

  describe "recovery" $ do
    it "rejects a begin body while collecting errors from later expressions" $
      parseAST parseExpr "(begin 1 (if) 2 (setq) 3)" `shouldBe`
        Right (Nothing, [p 17, p 10])
    it "keeps valid arguments after invalid ones" $
      parseAST parseExpr "(f (if) 2 (setq) 3)" `shouldBe`
        Right (Just (App (p 1) (Symbol (p 2) "f") [IntLit (p 9) 2, IntLit (p 18) 3]), [p 11, p 4])
    it "keeps valid string arguments after invalid expressions" $
      parseAST parseExpr "(f (if) \"x\" (setq) \"\")" `shouldBe`
        Right (Just (App (p 1) (Symbol (p 2) "f") [StrLit (p 9) "x", StrLit (p 20) ""]), [p 13, p 4])
    it "also recovers arguments of a computed receiver" $
      parseAST parseExpr "((f) (if) 2)" `shouldBe`
        Right (Just (App (p 1) (App (p 2) (Symbol (p 3) "f") []) [IntLit (p 11) 2]), [p 6])
    it "collects argument errors even when the receiver is invalid" $
      parseAST parseExpr "((if) (setq) 2)" `shouldBe` Right (Nothing, [p 7, p 2])
    it "keeps valid lambda parameters" $
      parseAST parseExpr "(lambda (x 1 () \"bad\" y) y)" `shouldBe`
        Right (Just (Lambda (p 1) ["x", "nil", "y"] (Body [] (Symbol (p 26) "y"))), [p 17, p 12])
    it "keeps valid function parameters" $
      parseAST parseDefExpr "(define (f x 1 y) y)" `shouldBe`
        Right (Just (DefFun (p 1) "f" ["x", "y"] (Body [] (Symbol (p 19) "y"))), [p 14])
    it "skips malformed bindings and invalid binding values" $
      parseAST parseExpr "(let ((x 1) (bad) (y (if)) (z 3)) z)" `shouldBe`
        Right (Just (Let (p 1) [("x", IntLit (p 10) 1), ("z", IntLit (p 31) 3)]
          (Body [] (Symbol (p 35) "z"))), [p 22, p 13])
    forM_ ["x", "(1 2)", "(x)", "(x 1 2)", "(x . 1)"] $ \binding ->
      it ("reports malformed binding " ++ show binding) $
        parseAST parseExpr ("(let (" ++ binding ++ ") 0)") `shouldBe`
          Right (Nothing, [p 7])
    it "rejects a let when its only binding value fails" $
      parseAST parseExpr "(let ((x (if))) 0)" `shouldBe`
        Right (Nothing, [p 10])
    it "collects all binding errors when no valid binding remains" $
      parseAST parseExpr "(let ((x) (y)) 0)" `shouldBe`
        Right (Nothing, [p 11, p 7])
    it "rejects the whole body while collecting errors from later forms" $
      parseAST parseExpr "(lambda () (define) 1 (if) (define x 2) x)" `shouldBe`
        Right (Nothing, [p 23, p 12])
    it "rejects the body and reports all error positions across lines" $
      parseAST parseExpr (unlines
        [ "(lambda (x)"
        , "  (define (id y) y)"
        , "  (define broken)"
        , "  (setq x (if))"
        , "  (define answer 42)"
        , "  (id answer))"
        ]) `shouldBe`
          Right (Nothing, [Pos 4 11, Pos 3 3])
    it "collects errors from parameters and the required final expression" $
      parseAST parseExpr "(lambda (1 2) (if))" `shouldBe` Right (Nothing, [p 15, p 12, p 10])
    it "collects errors from bindings and the body independently" $
      parseAST parseExpr "(let ((bad)) (setq))" `shouldBe` Right (Nothing, [p 14, p 7])
    it "reports both a bad element and an improper list tail" $
      parseAST parseExpr "(begin . ((if) . tail))" `shouldBe` Right (Nothing, [p 18, p 11])
    it "reports a missing final expression after a bad body element" $
      parseAST parseBody "((if) . tail)" `shouldBe` Right (Nothing, [p 9, p 2])

  describe "conversion context" $ do
    it "leaves a successful conversion free of diagnostics" $ do
      let result = do
            sexpr <- parseSexpr "42"
            pure $ observeConversion (parseExpr sexpr) (Ctx [])
      result `shouldBe` Right (Just (IntLit (p 1) 42), [], False)
    it "preserves incoming diagnostics on success" $ do
      let result = do
            sexpr <- parseSexpr "42"
            pure $ observeConversion (parseExpr sexpr) (Ctx [DErr (p 99) "earlier"])
      result `shouldBe` Right (Just (IntLit (p 1) 42), [p 99], True)
    it "prepends new errors to the incoming context" $ do
      let result = do
            sexpr <- parseSexpr "(if (if) (setq) (lambda))"
            pure $ observeConversion (parseExpr sexpr) (Ctx [DWarn (p 99) "earlier"])
      result `shouldBe` Right (Nothing, [p 17, p 10, p 5, p 99], True)
    it "flags a failed begin body as erroneous" $ do
      let result = do
            sexpr <- parseSexpr "(begin (if) 1)"
            pure $ observeConversion (parseExpr sexpr) (Ctx [])
      result `shouldBe` Right (Nothing, [p 8], True)
    it "flags a recovered AST as erroneous even when it has a value" $ do
      let result = do
            sexpr <- parseSexpr "(f (if) 1)"
            pure $ observeConversion (parseExpr sexpr) (Ctx [])
      result `shouldBe`
        Right (Just (App (p 1) (Symbol (p 2) "f") [IntLit (p 9) 1]), [p 4], True)
    it "threads diagnostics through successive conversions, including successes" $ do
      let result = do
            sexprs <- traverse parseSexpr ["(if)", "7", "  (setq)"]
            pure $ observeConversion (traverse parseExpr sexprs) (Ctx [DErr (p 99) "earlier"])
      result `shouldBe`
        Right ([Nothing, Just (IntLit (p 1) 7), Nothing], [p 3, p 1, p 99], True)

  describe "malformed text" $
    forM_ [("", p 1), ("(begin 1", p 9), ("(f 0x)", p 6)
          , ("(begin \"bad\\q\" 1)", p 13), ("(f) extra", p 5)
          , ("(lambda ()\n\t", Pos 2 9)
          ] $ \(input, pos) -> it ("stops at the syntax error in " ++ show input) $
            parseAST parseExpr input `shouldBe` Left pos
