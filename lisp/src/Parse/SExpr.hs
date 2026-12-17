module Parse.SExpr (SExpr(..), parseSexpr, parseSexprs) where

import Control.Applicative((<|>), many, some)
import Data.Char(toLower, chr, ord)
import Data.List(elemIndex)
import Parse.PosParser(PosParser, runPosParser, getPos)
import Parse.Combinators(satisfy, char, mapTerm, notFollowedBy, eof)
import Diagnostics(P, Positioned(..))

data SExpr t
  = SSymbol t String
  | SInt    t Int
  | SString t String
  | SCons   t (SExpr t) (SExpr t)
  deriving (Eq, Show, Functor)

instance Positioned (SExpr P) where
  position (SSymbol p _) = p
  position (SInt p _)    = p
  position (SString p _) = p
  position (SCons p _ _) = p

parseSexpr :: String -> Either P (SExpr P)
parseSexpr = parseWith id

-- | Read all top-level forms, preserving their positions in the original text.
-- Empty input is allowed here; the AST parser requires a final expression.
parseSexprs :: String -> Either P [SExpr P]
parseSexprs = parseWith many

parseWith :: (PosParser (SExpr P) -> PosParser a) -> String -> Either P a
parseWith forms = runPosParser (ignored *> forms sexpr <* eof)
  where
    lexeme p = p <* ignored

    ignored = many $ (some $ satisfy (`elem` "\n\r\t\f\v ")) <|> comment
      where
        comment = char ';' *> (many $ satisfy (/= '\n'))

    sexpr = cons <|> atom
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

          dotted = (lexeme $ char '.') *> sexpr
          list = (SCons <$> getPos <*> sexpr <*> list) <|> (SSymbol <$> getPos <*> pure "nil")

    atom = lexeme (symbol <|> string <|> int <|> schar)

    symbol = SSymbol <$> getPos <*> ((:) <$> symFirstCh <*> many symNextCh)

    symFirstCh = letter <|> spec
      where
        letter = satisfy $ (`elem` ['a'..'z']) . toLower
        spec = satisfy (`elem` ",<>_-+-!#$%^&*=~|/?[]:\\")

    symNextCh = symFirstCh <|> satisfy (`elem` decDigs)

    string = SString <$> getPos <*> (char '"' *> many sCh <* char '"')
      where
        sCh = (char '\\' *> esc ) <|> satisfy (`notElem` "\n\r\"")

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

    dig ds = mapTerm $ (`elemIndex` ds)
