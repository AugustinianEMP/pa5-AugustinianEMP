module Main where

import Control.Monad ()
import Data.List(maximumBy)
import Data.Ord(comparing)
import qualified Data.Map.Strict as M
import Data.Array
import Text.Printf(printf)


newtype Probability a 
    = Probability { getProbabilities :: [(a,Double)] }
  deriving Show

roll :: Probability Int
roll = Probability [ (i, 1/6) | i <- [1..6] ]

-- part 1

instance Functor Probability where
    fmap f (Probability xs) = Probability [ (f x, p) | (x, p) <- xs ]

instance Applicative Probability where
    pure x = Probability [(x, 1.0)]
    Probability fs <*> Probability xs =
        Probability [ (f x, p1 * p2) | (f, p1) <- fs, (x, p2) <- xs ]

instance Monad Probability where
    Probability xs >>= f = Probability $ do
        (x, p1) <- xs
        (y, p2) <- getProbabilities (f x)
        pure (y, p1 * p2)


-- part 2

twoRolls :: Probability Int
twoRolls = do
  a <- roll
  b <- roll
  pure $ a + b

normalize :: (Ord a) => Probability a -> Probability a
normalize (Probability xs) =
    Probability $ M.toList $ M.fromListWith (+) xs


-- part 3

rollDice :: Int -> Probability Int
rollDice 0 = pure 0
rollDice n = normalize $ (+) <$> roll <*> rollDice (n - 1)

mode :: Probability a -> a
mode (Probability xs) = fst $ maximumBy (comparing snd) xs


-- part 4

rollingStones :: Array Int (Probability Int)
rollingStones = listArray (1, 50) [ compute n | n <- [1..50] ]
  where
    compute n = normalize $ do
        d <- roll
        if d >= n
            then pure 1
            else (1+) <$> (rollingStones ! (n - d))

firstPlayerWin :: Int -> Double
firstPlayerWin n =
    let dist = getProbabilities (rollingStones ! n)
    in sum [ p | (k, p) <- dist, odd k ]


main :: IO ()
main = do
    putStrLn "Mode of rollDice 100:"
    print $ mode (rollDice 100)
    
    putStrLn "\nRollingStones 1st Player win probabilities (2-50):"
    mapM_ (\n -> printf "%2d: %.2f%%\n" n (firstPlayerWin n * 100)) [2..50]
    