module Puzzles.Year2026.Day1 where

import Pre

puzzle :: Puzzle
puzzle =
    Puzzle
        { number = 1
        , parser = const $ (digitsToInt @Int . toList) <<$>> (some1 digit `sepEndBy` newline)
        , parts =
            (product . map fst . take 3 . sortOn (Down . snd) . map (head &&& length) . group . sort)
                /\ nil
        , extraTests = mempty
        }
