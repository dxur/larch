module Main where

-- A Brainfuck interpreter. Standard input is the program, then `!`, then
-- the program's input. The program is compiled to instructions (runs of
-- + - < > folded) with precomputed jumps, and run on a zipper tape.
--
-- An interpreter over run-time data: the unroller has to fold it instead of
-- specialising on everything it learns about the program tree.

data Op = Add Int | Move Int | Out | In | JumpF Int | JumpB Int

-- Instructions with run-length folding of + - < >.
ops :: String -> [Op]
ops [] = []
ops (c : cs) = case c of
    '+' -> run 1 Add '+' '-' cs
    '-' -> run (-1) Add '+' '-' cs
    '>' -> run 1 Move '>' '<' cs
    '<' -> run (-1) Move '>' '<' cs
    '.' -> Out : ops cs
    ',' -> In : ops cs
    '[' -> JumpF 0 : ops cs
    ']' -> JumpB 0 : ops cs
    _ -> ops cs
  where
    run n k up down (x : xs)
        | x == up = run (n + 1) k up down xs
        | x == down = run (n - 1) k up down xs
        | x /= '[' && x /= ']' && x /= '.' && x /= ',' && x /= '+' && x /= '-' && x /= '<' && x /= '>' = run n k up down xs
    run n k _ _ xs = k n : ops xs

-- A program as a binary tree indexed by position (lhc has no arrays).
data Prog = Leaf | Br Prog Int Op Prog

build :: [(Int, Op)] -> Prog
build [] = Leaf
build xs = let (l, (i, o) : r) = splitAt (length xs `div` 2) xs in Br (build l) i o (build r)

at :: Prog -> Int -> Op
at (Br l i o r) j
    | j < i = at l j
    | j > i = at r j
    | otherwise = o
at Leaf _ = Out

-- Match brackets with a stack.
link :: Int -> [Int] -> [(Int, Op)] -> [(Int, Int)]
link _ _ [] = []
link i st ((_, o) : rest) = case o of
    JumpF _ -> link (i + 1) (i : st) rest
    JumpB _ -> case st of
        j : st' -> (j, i) : (i, j) : link (i + 1) st' rest
        [] -> link (i + 1) st rest
    _ -> link (i + 1) st rest

resolve :: [(Int, Int)] -> (Int, Op) -> (Int, Op)
resolve js (i, JumpF _) = (i, maybe (JumpF 0) JumpF (lookup i js))
resolve js (i, JumpB _) = (i, maybe (JumpB 0) JumpB (lookup i js))
resolve _ x = x

data Tape = Tape [Int] Int [Int]

exec :: Prog -> Int -> Int -> Tape -> [Int] -> [Int]
exec p n pc t@(Tape ls x rs) inp
    | pc >= n = []
    | otherwise = case at p pc of
        Add k -> exec p n (pc + 1) (Tape ls ((x + k) `mod` 256) rs) inp
        Move k -> exec p n (pc + 1) (move k t) inp
        Out -> x : exec p n (pc + 1) t inp
        In -> case inp of
            v : vs -> exec p n (pc + 1) (Tape ls v rs) vs
            [] -> exec p n (pc + 1) (Tape ls 0 rs) inp
        JumpF j -> if x == 0 then exec p n (j + 1) t inp else exec p n (pc + 1) t inp
        JumpB j -> if x /= 0 then exec p n (j + 1) t inp else exec p n (pc + 1) t inp

move :: Int -> Tape -> Tape
move 0 t = t
move k (Tape ls x rs)
    | k > 0 = case rs of
        r : rs' -> move (k - 1) (Tape (x : ls) r rs')
        [] -> move (k - 1) (Tape (x : ls) 0 [])
    | otherwise = case ls of
        l : ls' -> move (k + 1) (Tape ls' l (x : rs))
        [] -> move (k + 1) (Tape [] 0 (x : rs))

main :: IO ()
main = do
    s <- getContents
    let (src, rest) = break (== '!') s
        inp = drop 1 rest
        code = zip (iterate (+ 1) 0) (ops src)
        js = link 0 [] code
        prog = build (map (resolve js) code)
    putStr (map toEnum (exec prog (length code) 0 (Tape [] 0 []) (map fromEnum inp)))
