module Diagnostics where

import Text.Printf (printf)

data P = Pos {
  line :: Int,
  column :: Int
}

instance Show P where
  show (Pos l c) = printf "%d:%d" l c

instance Eq P where
  (Pos l1 c1) == (Pos l2 c2) = l1 == l2 && c1 == c2

class Positioned a where
  position :: a -> P

data Diagn
  = DErr P String
  | DWarn P String
