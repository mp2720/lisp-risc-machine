module AST.ParseSpec (spec) where

import AST
import Control.Monad (forM_)
import Diagnostics (Diagn(..), P(Pos))
import Parse.SExpr (SExpr(..), parseSexpr)
import Test.Hspec (Expectation, Spec, describe, it, shouldBe)

-- Every test enters through text. Only the resulting AST and diagnostic
-- positions are observed; no assertions depend on the intermediate S-expression.
parseAST :: (SExpr -> Conv (Maybe a)) -> String -> Either P (Maybe a, [P])
parseAST parser input = do
  sexpr <- parseSexpr input
  let Conv ast diagnostics = parser sexpr
  pure (ast, map diagnosticPosition diagnostics)
  where
    diagnosticPosition (DErr pos _) = pos
    diagnosticPosition (DWarn pos _) = pos

p :: Int -> P
p = Pos 1

accepts :: (Eq a, Show a) => (SExpr -> Conv (Maybe a)) -> String -> a -> Expectation
accepts parser input ast = parseAST parser input `shouldBe` Right (Just ast, [])

rejects :: (Eq a, Show a) => (SExpr -> Conv (Maybe a)) -> [(String, [P])] -> Spec
rejects parser cases = forM_ cases $ \(input, positions) ->
  it ("rejects " ++ show input) $
    parseAST parser input `shouldBe` Right (Nothing, positions)

spec :: Spec
spec = do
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

    rejects parseExpr [("\"text\"", [p 1]), ("(f . tail)", [p 6]), ("(1 . tail)", [p 6])]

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
    it "parses all three operands in order" $
      accepts parseExpr "(if c 1 2)"
        (If (p 1) (Symbol (p 5) "c") (IntLit (p 7) 1) (IntLit (p 9) 2))
    rejects parseExpr
      [("(if)", [p 1]), ("(if c 1)", [p 1]), ("(if c 1 2 3)", [p 1])
      , ("(if . c)", [p 1])
      , ("(if (if) 1 2)", [p 5]), ("(if c (if) 2)", [p 7]), ("(if c 1 (if))", [p 9])
      , ("(if (if) (setq) (lambda))", [p 5, p 10, p 17])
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
    it "allows an empty sequence" $ accepts parseExpr "(begin)" (Begin (p 1) [])
    it "preserves nested sequences" $
      accepts parseExpr "(begin 1 (begin 2) 3)"
        (Begin (p 1) [IntLit (p 8) 1, Begin (p 10) [IntLit (p 17) 2], IntLit (p 20) 3])
    rejects parseExpr [("(begin . tail)", [p 10])]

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
    it "keeps valid sequence elements on both sides of errors" $
      parseAST parseExpr "(begin 1 (if) 2 \"bad\" 3)" `shouldBe`
        Right (Just (Begin (p 1) [IntLit (p 8) 1, IntLit (p 15) 2, IntLit (p 23) 3]), [p 10, p 17])
    it "keeps valid arguments after invalid ones" $
      parseAST parseExpr "(f (if) 2 (setq) 3)" `shouldBe`
        Right (Just (App (p 1) (Symbol (p 2) "f") [IntLit (p 9) 2, IntLit (p 18) 3]), [p 4, p 11])
    it "also recovers arguments of a computed receiver" $
      parseAST parseExpr "((f) (if) 2)" `shouldBe`
        Right (Just (App (p 1) (App (p 2) (Symbol (p 3) "f") []) [IntLit (p 11) 2]), [p 6])
    it "collects argument errors even when the receiver is invalid" $
      parseAST parseExpr "((if) (setq) 2)" `shouldBe` Right (Nothing, [p 2, p 7])
    it "keeps valid lambda parameters" $
      parseAST parseExpr "(lambda (x 1 () \"bad\" y) y)" `shouldBe`
        Right (Just (Lambda (p 1) ["x", "nil", "y"] (Body [] (Symbol (p 26) "y"))), [p 12, p 17])
    it "keeps valid function parameters" $
      parseAST parseDefExpr "(define (f x 1 y) y)" `shouldBe`
        Right (Just (DefFun (p 1) "f" ["x", "y"] (Body [] (Symbol (p 19) "y"))), [p 14])
    it "skips malformed bindings and invalid binding values" $
      parseAST parseExpr "(let ((x 1) (bad) (y (if)) (z 3)) z)" `shouldBe`
        Right (Just (Let (p 1) [("x", IntLit (p 10) 1), ("z", IntLit (p 31) 3)]
          (Body [] (Symbol (p 35) "z"))), [p 13, p 22])
    forM_ ["x", "(1 2)", "(x)", "(x 1 2)", "(x . 1)"] $ \binding ->
      it ("reports malformed binding " ++ show binding) $
        parseAST parseExpr ("(let (" ++ binding ++ ") 0)") `shouldBe`
          Right (Nothing, [p 7])
    it "rejects a let when its only binding value fails" $
      parseAST parseExpr "(let ((x (if))) 0)" `shouldBe`
        Right (Nothing, [p 10])
    it "collects all binding errors when no valid binding remains" $
      parseAST parseExpr "(let ((x) (y)) 0)" `shouldBe`
        Right (Nothing, [p 7, p 11])
    it "rejects the whole body while collecting errors from later forms" $
      parseAST parseExpr "(lambda () (define) 1 (if) (define x 2) x)" `shouldBe`
        Right (Nothing, [p 12, p 23])
    it "rejects the body and reports all error positions across lines" $
      parseAST parseExpr (unlines
        [ "(lambda (x)"
        , "  (define (id y) y)"
        , "  (define broken)"
        , "  (setq x (if))"
        , "  (define answer 42)"
        , "  (id answer))"
        ]) `shouldBe`
          Right (Nothing, [Pos 3 3, Pos 4 11])
    it "collects errors from parameters and the required final expression" $
      parseAST parseExpr "(lambda (1 2) (if))" `shouldBe` Right (Nothing, [p 10, p 12, p 15])
    it "collects errors from bindings and the body independently" $
      parseAST parseExpr "(let ((bad)) (setq))" `shouldBe` Right (Nothing, [p 7, p 14])
    it "reports both a bad element and an improper list tail" $
      parseAST parseExpr "(begin . ((if) . tail))" `shouldBe` Right (Nothing, [p 11, p 18])
    it "reports a missing final expression after a bad body element" $
      parseAST parseBody "((if) . tail)" `shouldBe` Right (Nothing, [p 2, p 9])

  describe "malformed text" $
    forM_ [("", p 1), ("(begin 1", p 9), ("(f 0x)", p 6)
          , ("(begin \"bad\\q\" 1)", p 13), ("(f) extra", p 5)
          , ("(lambda ()\n\t", Pos 2 9)
          ] $ \(input, pos) -> it ("stops at the syntax error in " ++ show input) $
            parseAST parseExpr input `shouldBe` Left pos
