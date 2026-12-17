module SExpr.ParseSpec (spec) where

import Control.Monad (forM_)
import Data.Char (ord)
import Data.List (intercalate)
import Diagnostics (P(Pos), Positioned(position))
import Parse.Combinators (char)
import Parse.PosParser (getPos, runPosParser)
import Parse.SExpr (SExpr(..), parseSexpr, parseSexprs)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "top-level sequences" $ do
    it "reads several forms with their original positions" $
      parseSexprs "; header\n\t1 x\n\"a\"; end" `shouldBe`
        Right [SInt (Pos 2 9) 1, SSymbol (Pos 2 11) "x", SString (Pos 3 1) "a"]

    it "reads adjacent top-level lists" $
      parseSexprs "(f)(g)" `shouldBe` Right
        [SCons (Pos 1 1) (SSymbol (Pos 1 2) "f") (SSymbol (Pos 1 3) "nil"),
         SCons (Pos 1 4) (SSymbol (Pos 1 5) "g") (SSymbol (Pos 1 6) "nil")]

    forM_ ["", " \t\r\n", "; only\n ; comments"] $ \source ->
      it ("reads no forms from " ++ show source) $
        parseSexprs source `shouldBe` Right []

    forM_ [("1 )", Pos 1 3), ("(f) (", Pos 1 6), ("1 . 2", Pos 1 3),
           ("1 12abc", Pos 1 5), ("1\n\"unfinished", Pos 2 12)] $ \(source, pos) ->
      it ("rejects malformed trailing input " ++ show source) $
        parseSexprs source `shouldBe` Left pos

  describe "tags" $ do
    it "can erase all positions from a parsed expression" $
      (fmap (const ()) <$> parseSexpr "(f (42 . \"text\"))") `shouldBe` Right
        (SCons () (SSymbol () "f")
          (SCons () (SCons () (SInt () 42) (SString () "text")) (SSymbol () "nil")))

    it "maps arbitrary tags recursively without changing values or structure" $ do
      let expr :: SExpr String
          expr = SCons "root" (SSymbol "name" "f")
            (SCons "args" (SCons "pair" (SInt "number" 42) (SString "text" "value"))
              (SSymbol "end" "nil"))
          annotate tag = (tag, length tag)
      fmap annotate expr `shouldBe`
        SCons ("root", 4) (SSymbol ("name", 4) "f")
          (SCons ("args", 4)
            (SCons ("pair", 4) (SInt ("number", 6) 42) (SString ("text", 4) "value"))
            (SSymbol ("end", 3) "nil"))

    it "retains position lookup for each positioned constructor" $ do
      let symbol = SSymbol (Pos 1 2) "f"
          number = SInt (Pos 2 3) 42
          string = SString (Pos 3 4) "text"
          pair = SCons (Pos 4 5) symbol number
      map position [symbol, number, string, pair] `shouldBe`
        [Pos 1 2, Pos 2 3, Pos 3 4, Pos 4 5]

  describe "runPosParser" $
    it "reads a character and advances the cursor" $
      runPosParser ((,) <$> char 'x' <*> getPos) "x" `shouldBe` Right ('x', Pos 1 2)

  describe "atoms" $ do
    let start = Pos 1 3
        atom token expected = it ("reads " ++ show token ++ " between spaces") $
          parseSexpr ("  " ++ token ++ "   ") `shouldBe` Right expected

    forM_ ["Alpha9", "!a_2?", "+"] $ \name ->
      atom name (SSymbol start name)

    forM_ [ ("0", 0), ("007", 7), ("0_9", 9), ("12__345", 12345)
          , ("0b10_01", 9), ("0o7_1", 57), ("0x1_f", 31)
          ] $ \(token, value) -> atom token (SInt start value)

    atom "\"\"" (SString start "")
    atom "\" a ; b \"" (SString start " a ; b ")
    atom "\"a\\n\\41\\\"z\"" (SString start "a\nA\"z")
    atom "'A'" (SInt start 65)
    atom "' '" (SInt start 32)

    forM_ [ ("\\n", '\n'), ("\\r", '\r'), ("\\t", '\t'), ("\\'", '\'')
          , ("\\\"", '"'), ("\\\\", '\\'), ("\\00", '\0'), ("\\4a", 'J')
          ] $ \(escape, decoded) -> do
            atom ("\"" ++ escape ++ "\"") (SString start [decoded])
            atom ("'" ++ escape ++ "'") (SInt start (ord decoded))

  describe "lists and dotted pairs" $ do
    it "places an empty list at its opening parenthesis" $
      parseSexpr "  (   )  " `shouldBe` Right (SSymbol (Pos 1 3) "nil")

    it "places a singleton's implicit nil at its closing parenthesis" $
      parseSexpr "  ( a  )  " `shouldBe` Right
        (SCons (Pos 1 3) (SSymbol (Pos 1 5) "a") (SSymbol (Pos 1 8) "nil"))

    it "reads adjacent nested lists without any whitespace" $
      parseSexpr "(()())" `shouldBe` Right
        (SCons (Pos 1 1) (SSymbol (Pos 1 2) "nil")
          (SCons (Pos 1 4) (SSymbol (Pos 1 4) "nil") (SSymbol (Pos 1 6) "nil")))

    it "skips comments around both sides of a dotted pair" $ do
      let input = "  ( ; head\r\n    key; before dot\r\n    . ; tail\r\n\t42; done\r\n  )  "
      parseSexpr input `shouldBe` Right
        (SCons (Pos 1 3) (SSymbol (Pos 2 5) "key") (SInt (Pos 4 9) 42))

    it "preserves every value and source position in a nested expression" $ do
      let input = intercalate "\r\n"
            [ " ; header"
            , "  ( call; operands"
            , "\t( ( 0x2a . 'A' )  ( ) )"
            , "    ( \"a ;\\n\"  .  ( 0b10 . tail2 ) )"
            , "    7_000 ) ; done"
            ]
          numberPair = SCons (Pos 3 11) (SInt (Pos 3 13) 42) (SInt (Pos 3 20) 65)
          innerList = SCons (Pos 3 9) numberPair
            (SCons (Pos 3 27) (SSymbol (Pos 3 27) "nil") (SSymbol (Pos 3 31) "nil"))
          stringPair = SCons (Pos 4 5) (SString (Pos 4 7) "a ;\n")
            (SCons (Pos 4 19) (SInt (Pos 4 21) 2) (SSymbol (Pos 4 28) "tail2"))
          expected = SCons (Pos 2 3) (SSymbol (Pos 2 5) "call")
            (SCons (Pos 3 9) innerList
              (SCons (Pos 4 5) stringPair
                (SCons (Pos 5 5) (SInt (Pos 5 5) 7000) (SSymbol (Pos 5 11) "nil"))))
      parseSexpr input `shouldBe` Right expected

  describe "ignored characters" $ do
    it "skips all ASCII whitespace and consecutive comments up to the token" $
      parseSexpr "\f\v ; first\r\n\t; second\r\n \tanswer; last" `shouldBe`
        Right (SSymbol (Pos 3 9) "answer")

    it "advances a tab at column nine to the next tab stop" $
      parseSexpr "        \tx  " `shouldBe` Right (SSymbol (Pos 1 17) "x")

  describe "malformed input" $
    forM_ [ ("", Pos 1 1), ("   ", Pos 1 4), (" ; only\r\n  ", Pos 2 3)
          , ("  )", Pos 1 3), ("  ( a\r\n", Pos 2 1), ("  ( a  ) )", Pos 1 10)
          , ("  ( . a )", Pos 1 5), ("  ( a .  )", Pos 1 10)
          , ("  ( a . b c )", Pos 1 11), ("  ( a b . c )", Pos 1 9)
          , ("  0x  ", Pos 1 5), ("  0o8 ", Pos 1 5), ("  0b102 ", Pos 1 7)
          , ("  12abc ", Pos 1 5), ("  2_ ", Pos 1 5)
          , ("  \"unfinished", Pos 1 14), ("  \"ab\r\ncd\" ", Pos 1 6)
          , ("  \"\\q\" ", Pos 1 5), ("  \"\\4z\" ", Pos 1 6), ("  \"\\0\" ", Pos 1 6)
          , ("  '' ", Pos 1 4), ("  'ab' ", Pos 1 5), ("  '\\0' ", Pos 1 6)
          , ("  ( ok\r\n\t( a . 0b2 ) )", Pos 2 17)
          , ("  x\r\n\tabc ", Pos 2 9)
          ] $ \(input, pos) -> it ("rejects " ++ show input ++ " at " ++ show pos) $
            parseSexpr input `shouldBe` Left pos
