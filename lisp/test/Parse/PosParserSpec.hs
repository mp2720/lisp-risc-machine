module Parse.PosParserSpec (spec) where

import Parse.Combinators (char)
import Parse.PosParser (runPosParser)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "runPosParser" $
  it "parses a matching character" $
    runPosParser (char 'x') "x" `shouldBe` Right 'x'
