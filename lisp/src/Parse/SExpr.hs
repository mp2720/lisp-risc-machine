module Parse.SExpr where

import Control.Applicative((<|>), many, some)
import Data.Char(toLower, chr, ord)
import Data.List(elemIndex)
import Parse.PosParser(PosParser, runPosParser, getPos)
import Parse.Combinators(satisfy, char, mapTerm, notFollowedBy, eof)
import Diagnostics(P)

data SExpr a
  = SSymbol a String
  | SInt    a Int
  | SString a String
  | SCons   a (SExpr a) (SExpr a)
  deriving (Eq, Show)

parseSexpr :: String -> Either P (SExpr P)
parseSexpr s = runPosParser (ignored *> sexpr <* eof) s
  where
    lexeme p = p <* ignored

    ignored = many $ (some $ satisfy (`elem` "\n\r\t\f\v ")) <|> comment
      where
        comment = char ';' *> (many $ satisfy (/= '\n'))

    sexpr :: PosParser (SExpr P)
    sexpr = cons <|> atom

    cons :: PosParser (SExpr P)
    cons = do
      pos1 <- getPos
      _ <- lexeme $ char '('
      c <- cons' pos1 <|> (pure $ SSymbol pos1 "nil")
      _ <- lexeme $ char ')'
      return c
        where
          cons' pos = do
            h <- sexpr
            (SCons pos h <$> dotted) <|> (SCons pos h <$> list)

          dotted :: PosParser (SExpr P)
          dotted = (lexeme $ char '.') *> sexpr

          list :: PosParser (SExpr P)
          list = (SCons <$> getPos <*> sexpr <*> list) <|> (SSymbol <$> getPos <*> pure "nil")

    atom :: PosParser (SExpr P)
    atom = lexeme (symbol <|> string <|> int <|> schar)

    symbol :: PosParser (SExpr P)
    symbol = SSymbol <$> getPos <*> ((:) <$> symFirstCh <*> many symNextCh)

    symFirstCh :: PosParser Char
    symFirstCh = letter <|> spec
      where
        letter :: PosParser Char
        letter = satisfy $ (`elem` ['a'..'z']) . toLower
        spec :: PosParser Char
        spec = satisfy (`elem` ",<>_-+-!#$%^&*=~|/?[]:\\")

    symNextCh :: PosParser Char
    symNextCh = symFirstCh <|> satisfy (`elem` decDigs)

    string :: PosParser (SExpr P)
    string = SString <$> getPos <*> (char '"' *> many sCh <* char '"')
      where
        sCh = (char '\\' *> esc ) <|> satisfy (`notElem` "\n\r\"")

    schar :: PosParser (SExpr P)
    schar = SInt <$> getPos <*> (char '\'' *> (ord <$> ch) <* char '\'')
      where
        ch = (char '\\' *> esc) <|> satisfy (`notElem` "\n\r'")

    esc = '\n' <$ char 'n'
      <|> '\r' <$ char 'r'
      <|> '\t' <$ char 't'
      <|> '\'' <$ char '\''
      <|> '"'  <$ char '"'
      <|> '\\' <$ char '\\'
      <|> (\d1 d2 -> chr $ d1*16 + d2) <$> dig hexDigs <*> dig hexDigs

    -- TODO: clarify int range and check for overflow
    int :: PosParser (SExpr P)
    int = SInt <$> getPos <*> (int' <* notFollowedBy symNextCh)
      where
        int' = (char '0' *> (hex <|> oct <|> bin <|> num' decDigs 10 0)) <|> num decDigs 10

        hex = char 'x' *> num hexDigs 16
        oct = char 'o' *> num octDigs 8
        bin = char 'b' *> num binDigs 2

        -- dig ('_'* dig)*
        num digits base = do
          d0 <- dig digits
          num' digits base d0

        -- ('_'* dig)*
        num' digits base p =
          foldl' (\a b -> base * a + b) p <$> many (many (char '_') *> dig digits)

    binDigs = ['0'..'1']
    octDigs = ['0'..'7']
    decDigs = ['0'..'9']
    hexDigs = ['0'..'9'] ++ ['a'..'f']

    dig :: [Char] -> PosParser Int
    dig ds = mapTerm $ (`elemIndex` ds)
