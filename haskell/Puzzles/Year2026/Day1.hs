module Puzzles.Year2026.Day1 where

import Pre

puzzle :: Puzzle
puzzle =
    Puzzle
        { number = 1
        , parser = const $ (digitsToInt @Int . toList) <<$>> (some1 digit `sepEndBy` newline)
        , parts =
            (product . cratesOn Down)
                /\ (product . cratesOn id)
                /\ nil
        , extraTests = mempty
        }

cratesOn :: (Ord a) => (Int -> a) -> [Int] -> [Int]
cratesOn f = map fst . take 3 . sortOn (f . snd) . map (head &&& length) . group . sort
