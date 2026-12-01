module Main (main) where

import Pre

import Data.Finite
import Data.Functor.Contravariant
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Data.Text.Lazy.IO qualified as TL
import Puzzles.Year2025.Day1 qualified as Year2025.Day1
import Puzzles.Year2025.Day10 qualified as Year2025.Day10
import Puzzles.Year2025.Day2 qualified as Year2025.Day2
import Puzzles.Year2025.Day3 qualified as Year2025.Day3
import Puzzles.Year2025.Day4 qualified as Year2025.Day4
import Puzzles.Year2025.Day5 qualified as Year2025.Day5
import Puzzles.Year2025.Day6 qualified as Year2025.Day6
import Puzzles.Year2025.Day7 qualified as Year2025.Day7
import Puzzles.Year2025.Day8 qualified as Year2025.Day8
import Puzzles.Year2025.Day9 qualified as Year2025.Day9
import System.Console.Terminal.Size qualified as Terminal.Size

main :: IO ()
main = do
    -- terminalWidth <- Terminal.Size.width <<$>> Terminal.Size.size -- TODO this doesn't work in GHCID or GHCIWatch...
    terminalWidth <- pure $ Just 62
    TL.putStrLn . displayTestResultsConsole terminalWidth
        =<< runTests
            TestRunnerOpts
                { regenerateGoldenFiles = False
                }
            ()
            tests

tests :: TestTree IO ()
tests =
    test "tests" pure $
        [
            ( 2025 :: Word
            ,
                [ Year2025.Day1.puzzle
                , Year2025.Day2.puzzle
                , Year2025.Day3.puzzle
                , Year2025.Day4.puzzle
                , Year2025.Day5.puzzle
                , Year2025.Day6.puzzle
                , Year2025.Day7.puzzle
                , Year2025.Day8.puzzle
                , Year2025.Day9.puzzle
                , Year2025.Day10.puzzle
                ]
            )
        ]
            <&> \(show -> yt, puzzles) ->
                test (T.pack yt) pure $
                    enumerate <&> \isRealData@(bool "examples" "real" -> t) ->
                        test (T.pack t) pure $
                            puzzles
                                <&> \Puzzle{number = show -> pt, parser, parts, extraTests} ->
                                    testLazy
                                        (T.pack pt)
                                        ( \() -> do
                                            let fp = "../inputs/" <> t <> "/" <> yt <> "/" <> pt
                                            input <-
                                                either (assertFailure . T.pack . ("parse failure: " <>) . errorBundlePretty) pure
                                                    . runParser (parser isRealData <* eof) fp
                                                    =<< liftIO (T.readFile fp)
                                            let (rs, os) =
                                                    (lookupHList fst &&& foldHListF (HCons . snd) HNil) $
                                                        mapHListF (\((Fanout (f, Op o))) -> (o &&& id) $ f input) parts
                                             in pure (input, rs, os)
                                        )
                                        $ ( finites <&> \n@(show . succ @Int . fromIntegral -> nt) ->
                                                test
                                                    (T.pack nt)
                                                    (\(_, rs, _) -> golden ("../outputs/" <> yt <> "/" <> t <> "/" <> pt <> "/" <> nt) $ rs n <> "\n")
                                                    []
                                          )
                                            <> let ts = extraTests isRealData ("../outputs/" <> yt <> "/" <> t <> "/" <> pt <> "/extra/")
                                                in if null ts
                                                    then []
                                                    else [testLazy "extra" (\(input, _, os) -> pure (input, os)) ts]
