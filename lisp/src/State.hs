module State where

-- | Lazy state
newtype State s r = State { runState :: s -> (r,s) }

instance Functor (State s) where
  fmap f a = State $ \s ->
    let (r, s1) = runState a s in (f r, s1)

instance Applicative (State s) where
  pure r = State $ \s -> (r, s)

  a <*> b = State $ \s ->
    let (r1, s1) = runState a s in
    let (r2, s2) = runState b s1 in
      (r1 r2, s2)

instance Monad (State s) where
  return = pure

  a >>= b = State $ \s ->
    let (r1, s1) = runState a s in
    runState (b r1) s1

getState :: State s s
getState = State $ \s -> (s, s)

modifyState :: (s -> s) -> State s ()
modifyState f = State $ \s -> ((), f s)

putState :: s -> State s ()
putState = modifyState . const
