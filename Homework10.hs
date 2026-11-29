module Homework10 where

data Triple a b c = T a b c deriving (Show, Eq)

data Privilege = Unprivileged | Admin deriving (Show, Eq)

data Cookie = LoggedIn String Privilege | LoggedOut deriving (Show, Eq)

db :: [(String, String, Privilege)]
db = [("dumbledore","abracadabra",Unprivileged), ("root", "secret", Admin), ("bela", "korte", Unprivileged)]

register :: String -> String -> Cookie -> [(String, String, Privilege)] -> [(String, String, Privilege)]
register user pass (LoggedIn _ Admin) users = (user, pass, Unprivileged) : users
register _ _ _ users = users

getUser :: String -> [(String, String, Privilege)] -> Maybe (String, Privilege)
getUser _ [] = Nothing
getUser name ((u, p, priv) : rest)
  | u == name = Just (p, priv)
  | otherwise = getUser name rest

login :: String -> String -> [(String, String, Privilege)] -> Cookie
login name pass users = checkPassword name pass (getUser name users)

checkPassword :: String -> String -> Maybe (String, Privilege) -> Cookie
checkPassword name pass (Just (p, priv))
  | p == pass = LoggedIn name priv
checkPassword _ _ _ = LoggedOut
