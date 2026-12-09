module HaskLab.Audit (Audit(..),Reportable(..),runAudit, evalAudit, tellAudit) where

data Audit a = Audit [String] a deriving (Show, Eq)

-- tellAudit :: String -> Audit ()
-- runAudit :: Audit a -> (a, [String])
-- evalAudit :: Audit a -> a.

runAudit :: Audit a -> (a, [String])
runAudit (Audit string a) = (a, string)

evalAudit :: Audit a -> a
evalAudit (Audit _ a) = a

tellAudit :: String -> Audit ()
tellAudit comment =  (Audit [comment] ())

instance Functor Audit where
    fmap f (Audit strings a) = Audit strings (f a)

instance Applicative Audit where
    pure x = Audit [] x
    (Audit s1 f1 ) <*> (Audit s2 v2) = Audit (s1 ++ s2) (f1 v2)

instance Monad Audit where
    return = pure
    (Audit s val) >>= fun =
        let (Audit com v1) = fun val
        in (Audit (s ++ com)  v1)

class Reportable a where
    toReport :: a -> String
