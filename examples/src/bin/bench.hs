module Main where

-- Arithmetic workload
sumTo :: Int -> Int
sumTo n = go n 0
  where
    go i acc
      | i <= 0 = acc
      | otherwise = go (i - 1) (acc + i)

-- List construction
makeList :: Int -> [Int]
makeList n = go n []
  where
    go i xs
      | i <= 0 = xs
      | otherwise = go (i - 1) (i : xs)

-- List traversal
sumList :: [Int] -> Int
sumList xs = go xs 0
  where
    go [] acc = acc
    go (x : rest) acc = go rest (acc + x)

-- Repeated allocation and reclamation
repeatLists :: Int -> Int -> Int
repeatLists rounds n = go rounds 0
  where
    go i acc
      | i <= 0 = acc
      | otherwise =
          let result = sumList (makeList (n - i))
          in go (i - 1) (acc + result)

main :: IO ()
main = do
    args <- getArgs
    case args of
        mode : nArg : rest ->
            let n = readInt nArg
            in if mode == "arith" then
                   print (sumTo n)
               else if mode == "list" then
                   print (sumList (makeList n))
               else if mode == "repeat" then
                   case rest of
                       roundsArg : _ ->
                           print (repeatLists (readInt roundsArg) n)
                       [] -> putStrLn "Missing rounds"
               else
                   putStrLn "Unknown benchmark"
        [] -> putStrLn "Usage: bench arith|list|repeat N [ROUNDS]"
