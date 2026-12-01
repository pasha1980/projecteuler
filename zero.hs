
main::IO ()
main = do
  putStrLn $ show solution

solution::Int
solution = foldr (\x acc -> if odd x then acc + x else acc) 0 $ take 295000 [x*x | x <- [1,2..]]
