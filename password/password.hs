module Password where

import Control.Applicative ()
import Control.Monad (ap, liftM)

newtype PwdOp a = MkPwdOp (String -> (a, String))

instance Monad PwdOp where
  (>>=) :: PwdOp a -> (a -> PwdOp b) -> PwdOp b
  (MkPwdOp po1) >>= f =
    MkPwdOp
      ( \p ->
          let (a, p') = po1 p
           in let (MkPwdOp po2) = f a
               in let (b, p'') = po2 p'
                   in (b, p'')
      )

instance Functor PwdOp where
  fmap = liftM

instance Applicative PwdOp where
  pure x = MkPwdOp (x,)
  (<*>) = ap

setPassword :: String -> PwdOp ()
setPassword s = MkPwdOp $ const ((), s)

checkPassword :: String -> PwdOp Bool
checkPassword s = MkPwdOp $ \t -> (s == t, t)

runPwdOp :: PwdOp a -> a
runPwdOp (MkPwdOp op) = let (result, _) = op "" in result
