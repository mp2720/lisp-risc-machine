module Parse.CombinatorsSpec (spec) where

import Control.Applicative (empty, many, some, (<|>))
import Control.Monad (ap, forM_, replicateM)
import Diagnostics (P(Pos))
import Parse.Combinators (Parser(..), char, satisfy, try)
import Parse.PosParser (PosParser, getPos, runPosParser)
import Test.Hspec (Expectation, Spec, describe, it, shouldBe)

-- Read the final cursor without using the Parser instances under test.
observe :: PosParser a -> String -> Either P (a, P)
observe p = runPosParser $ Parser $ \start -> do
  (value, end) <- runParser p start
  (pos, _) <- runParser getPos end
  pure ((value, pos), end)

sameResults :: (Eq a, Show a) => [(PosParser a, PosParser a)] -> Expectation
sameResults pairs = forM_ pairs $ \(lhs, rhs) ->
  forM_ inputs $ \input ->
    (input, observe lhs input) `shouldBe` (input, observe rhs input)
  where
    inputs = concatMap (`replicateM` "ab") [0..4] ++ ["\ta", "\r\nb"]

spec :: Spec
spec = do
  let ab = char 'a' *> char 'b'
      values :: [PosParser Int]
      values = [pure 3, empty, 0 <$ satisfy (const True), 1 <$ char 'a', 2 <$ char 'b', 4 <$ ab, 5 <$ try ab]
      functions = pure (* 2) : [(-) <$> p | p <- values]
      steps = [pure . (* 2), \n -> (n + 1) <$ char (if even n then 'a' else 'b')]
      numbers = [0, 1, 2 :: Int]

  describe "Functor" $ do
    it "identity" $ sameResults [(fmap id p, p) | p <- values]
    it "composition" $ sameResults
      [(fmap ((* 2) . (+ 1)) p, fmap (* 2) (fmap (+ 1) p)) | p <- values]

  describe "Applicative" $ do
    it "identity" $ sameResults [(pure id <*> p, p) | p <- values]
    it "composition" $ sameResults
      [(pure (.) <*> u <*> v <*> w, u <*> (v <*> w)) | u <- functions, v <- functions, w <- values]
    it "homomorphism" $ sameResults [(pure negate <*> pure n, pure (negate n)) | n <- numbers]
    it "interchange" $ sameResults [(u <*> pure n, pure ($ n) <*> u) | u <- functions, n <- numbers]
    it "agrees with fmap" $ sameResults [(pure negate <*> p, fmap negate p) | p <- values]

  describe "Monad" $ do
    it "left identity" $ sameResults [(return n >>= k, k n) | n <- numbers, k <- steps]
    it "right identity" $ sameResults [(p >>= return, p) | p <- values]
    it "associativity" $ sameResults
      [((p >>= k) >>= h, p >>= (\n -> k n >>= h)) | p <- values, k <- steps, h <- steps]
    it "return agrees with pure" $ sameResults [(return n, pure n) | n <- numbers]
    it "ap agrees with (<*>)" $ sameResults [(ap u p, u <*> p) | u <- functions, p <- values]
    it "(>>) agrees with (*>)" $ sameResults [(p >> q, p *> q) | p <- values, q <- values]

  describe "Alternative with the positioned state" $ do
    it "commits on a consumed prefix and retries when try restores the cursor" $ do
      observe (ab <|> char 'a') "aa" `shouldBe` Left (Pos 1 2)
      observe (try ab <|> char 'a') "aa" `shouldBe` Right ('a', Pos 1 2)
    it "left identity" $ sameResults [(empty <|> p, p) | p <- values]
    it "right identity" $ sameResults [(p <|> empty, p) | p <- values]
    it "associativity" $ sameResults
      [((p <|> q) <|> r, p <|> (q <|> r)) | p <- values, q <- values, r <- values]
    it "some and many satisfy their recursive equations on consuming parsers" $ do
      let consuming = [char 'a', ab, try ab]
      sameResults [(some p, (:) <$> p <*> many p) | p <- consuming]
      sameResults [(many p, some p <|> pure []) | p <- consuming]
