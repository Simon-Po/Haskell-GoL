# Game of life in haskell

Game of life implemented in haskell

![Conway's Game of Life](gol.gif)

pretty nice and tidy really loving haskell lately

```haskell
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
```
