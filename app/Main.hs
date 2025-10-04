module Main where

data Validation e a
  = Failure e
  | Success a
  deriving (Show, Eq)

instance Functor (Validation e) where
  fmap f (Success a) = Success (f a)
  fmap _ (Failure e) = Failure e

instance (Semigroup e) => Applicative (Validation e) where
  pure = Success
  Success f <*> Success a   = Success (f a)
  Failure e1 <*> Failure e2 = Failure (e1 <> e2)
  Failure e <*> _           = Failure e
  _ <*> Failure e           = Failure e

data User = User
  { name  :: String
  , email :: String
  , age   :: Int
  }
  deriving (Show)

validateName :: String -> Validation [String] String
validateName name
  | null name = Failure ["Name is required"]
  | otherwise = Success name

validateEmail :: String -> Validation [String] String
validateEmail email
  | '@' `elem` email = Success email
  | null email = Failure ["Email is required"]
  | otherwise = Failure ["Invalid email formatting"]

validateAge :: Int -> Validation [String] Int
validateAge age
  | age < 18 = Failure ["Must be at least 18"]
  | otherwise = Success age

validateUser :: String -> String -> Int -> Validation [String] User
validateUser name email age =
  User
  <$> validateName name
  <*> validateEmail email
  <*> validateAge age

main :: IO ()
main = do
  let user1 = validateUser "Bob" "bob@bob.com" 45
  putStrLn $ "user1 result: " ++ show user1
  -- user1 result: Success (User {name = "Bob", email = "bob@bob.com", age = 45})

  let user2 = validateUser "Jørn" "" 20
  putStrLn $ "user2 result: " ++ show user2
  -- user2 result: Failure ["Email is required"]

  let user3 = validateUser "" "" 15
  putStrLn $ "user3 result: " ++ show user3
  -- user3 result: Failure ["Name is required","Email is required","Must be at least 18"]
