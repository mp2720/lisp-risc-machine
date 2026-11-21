{-# LANGUAGE NamedFieldPuns #-}

module Parse.PosParser (
  PosParser,
  runPosParser,
  getPos
) where

import Diagnostics (P(Pos, line, column))
import Parse.Combinators

data PosParserState = PosParserState
  { parserInput :: String,
    parserPos :: P
  }
  deriving (Show)

type PosParser = Parser PosParserState

runPosParser :: PosParser a -> String -> Either P a
runPosParser p s = case runParser p (PosParserState s (Pos 1 1)) of
  Left st -> Left $ parserPos st
  Right (r, _) -> Right r

instance State PosParserState where
  didAdvance s1 s2 = parserPos s1 /= parserPos s2

  next state@PosParserState {parserInput = []} = (Nothing, state)
  next state@PosParserState {parserInput = (c : cs), parserPos = Pos {line, column}} =
    ( Just c,
      state {parserInput = cs, parserPos = Pos (nextLine c) (nextCol c)}
    )
    where
      nextLine '\n' = line + 1
      nextLine _ = line

      nextCol '\n' = 1
      nextCol '\t' = 1 + ((column - 1) `div` tabsize + 1) * tabsize
      nextCol _ = column + 1

      tabsize = 8

getPos :: PosParser P
getPos = Parser $ \s -> Right (parserPos s, s)
