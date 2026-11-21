module Parse.Combinators where

import Control.Applicative (Alternative (empty, (<|>)))

class State s where
  didAdvance :: s -> s -> Bool

  -- | 'Nothing' is returned iff EOF was reached.
  -- Let @s1@ be some state and @t, s2 = next s1@. Then @didAdvance s1 s2@ <=> @t@ is not 'Nothing'.
  next :: s -> (Maybe Char, s)

newtype Parser s v = Parser {
  runParser :: s -> Either s (v, s)
}

instance (State s) => Functor (Parser s) where
  fmap m p = Parser $ \s -> (fmap $ \(v, s1) -> (m v, s1)) (runParser p s)

instance (State s) => Applicative (Parser s) where
  pure a = Parser $ \s -> Right (a, s)

  a <*> b = Parser $ \s -> case runParser a s of
    Left s1 -> Left s1
    Right (v, s1) -> runParser (fmap v b) s1

instance (State s) => Alternative (Parser s) where
  empty = Parser $ \s -> Left s
  (Parser p) <|> (Parser q) = Parser $ \s ->
    case p s of
      Left s1
        | didAdvance s s1 ->
            -- Fail to prevent backtracking.
            Left s1
        | otherwise ->
            q s1
      r -> r

instance (State s) => Monad (Parser s) where
  return = pure
  (Parser p) >>= f = Parser $ \s -> do
    (pv, s') <- p s
    runParser (f pv) s'

-- instance (State s) => MonadPlus (Parser s)

-- instance (State s) => MonadFail (Parser s) where
--   fail _ = mzero

-- Drops advanced state on fail. Use to explicitly allow backtracking.
try :: (State s) => Parser s v -> Parser s v
try p = Parser $ \s -> case runParser p s of
  Left _ -> Left s
  right -> right

mapTerm :: (State s) => (Char -> Maybe v) -> Parser s v
mapTerm f = Parser $ \s ->
  case next s of
    (Nothing, _) -> Left s
    (Just t, ns) -> case f t of
      Just v -> Right (v, ns)
      Nothing -> Left s

satisfy :: (State s) => (Char -> Bool) -> Parser s Char
satisfy p = mapTerm $ \t -> if p t then Just t else Nothing

char :: (State s) => Char -> Parser s Char
char c = satisfy (== c)

-- | Advances state iff it fails.
eof :: (State s) => Parser s ()
eof = Parser $ \s -> case next s of
  (Nothing, _) -> Right ((), s)
  (Just _, _) -> Left s

failParser :: (State s) => Parser s v
failParser = Parser $ \s -> Left s

notFollowedBy :: (State s) => Parser s v -> Parser s ()
notFollowedBy p = Parser $ \s -> case runParser p s of
  Left _ -> Right ((), s)
  Right _ -> Left s
