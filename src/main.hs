import Control.Concurrent (threadDelay)

main :: IO ()
main = do
   let pattern = [(11,5),(11,6),(12,5),(12,6),
              (21,5),(21,6),(21,7),(22,4),(22,8),(23,3),(23,9),
              (24,3),(24,9),(25,6),(26,4),(26,8),(27,5),(27,6),
              (27,7),(28,6),(31,3),(31,4),(31,5),(32,3),(32,4),
              (32,5),(33,2),(33,6),(35,1),(35,2),(35,6),(35,7),
              (45,3),(45,4),(46,3),(46,4)]
       pulsar = [(x, y) | x <- [67..69] ++ [73..75], y <- [3,8,10,15]] ++
                [(x, y) | x <- [65,70,72,77], y <- [5..7] ++ [11..13]]
       rPentomino = [(111,7),(112,7),(110,8),(111,8),(111,9)]
       spaceship = [(141,8),(144,8),(140,9),(140,10),(144,10),
                    (140,11),(141,11),(142,11),(143,11)]
       liveCells = pattern ++ pulsar ++ rPentomino ++ spaceship
       world = [[if (x, y) `elem` liveCells then 1 else 0 | x <- [0..159]] | y <- [0..19]]
   runWorld world

runWorld :: [[Int]] -> IO ()
runWorld world = do
    putStr "\ESC[2J\ESC[H"
    mapM_ (putStrLn . concatMap (\cell -> if cell == 0 then " " else "█")) world
    threadDelay 100000
    runWorld (tick world)


tick :: [[Int]] -> [[Int]]
tick bord = map (\(y, row) -> map (nextCell y) row) bordWithIndices
  where
    nextCell y (x, cell) = case (sumNeighbors (x, y), cell) of
      (2, 1) -> 1
      (3, _) -> 1
      _ -> 0
    bordWithIndices = zip [0 ..] (map (zip [0 ..]) bord)
    sumNeighbors (x, y) = sum [bord !! b !! a |
                                 dx <- [-1 .. 1],
                                 let a = x + dx,
                                 dy <- [-1 .. 1],
                                 let b = y + dy,
                                 a >= 0 && a < length (head bord),
                                 b >= 0 && b < length bord && (dx, dy) /= (0, 0)]
