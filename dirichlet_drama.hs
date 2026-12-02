main::IO ()
main = do
  input <- getLine
  print $ solve ((read input)::Int)

-- TODO
solve::Int -> Int
solve n =
  go n [1,2..]


-- TODO
func::Int -> Int
func n = n

-- TODO
euler::Int -> Int
euler n = n

-- TODO
mobius::Int -> Int
mobius 1 = 1
mobius n
  | isPrime n = -1
  -- | n `elem` superSquarePrimes = let
  --     count =
  -- case when there at least one possible case when prime * anotherPrime (multiple times) equal n
  -- then it have to be (-1) ^ k where k - count of factors
  | not $ null [d | d <- primeSquares, d <= (divLimit n), n `mod` d == 0] = 0

allSupers::[Int] -> [(Int, Int)]
allSupers list = [(2, 1)]

primeDividersFor::Int -> [Int]
primeDividersFor n =
  go [] primeNumbers
  where go acc (p:ps)
          | p <= (divLimit n) = go (p:acc) ps
          | otherwise = acc


primeNumbers::[Int]
primeNumbers = [x | x <- [1,2..] , isPrime x]

primeSquares::[Int]
primeSquares = map (\x -> x * x) primeNumbers

isPrime :: Int -> Bool
isPrime n
  | n < 2     = False
  | otherwise = null [d | d <- [2 .. (divLimit n)], n `mod` d == 0]

divLimit::Int -> Int
divLimit n = floor ((fromIntegral n :: Double) / 2)
