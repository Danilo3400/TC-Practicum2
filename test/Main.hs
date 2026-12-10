module Main where

import ArrowTest.Ex1 (grade1)
import ArrowTest.Ex2 (grade2)
import ArrowTest.Ex3 (grade3)
import ArrowTest.Ex4 (grade4)
import ArrowTest.Ex5 (grade5)
import ArrowTest.Ex6 (grade6)
import ArrowTest.Ex7 (grade7)
import ArrowTest.Ex8 (grade8)
import ArrowTest.Lib qualified as Lib

import Control.Monad (forM_)

main :: IO ()
main = do
  putStrLn "Running the tests..."
  rs <- sequenceA [grade1,grade2,grade3,grade4,grade5,grade6,grade7,grade8]
  putStrLn "Done testing, generating report..."
  let preamble    = ["Note: the points in this report are informational only. They do not affect the grade"]
  let report        = unlines . (preamble <>) . map Lib.formatResult $ rs
  let maxScoreTotal = ceiling . sum . map Lib.maxScore $ rs
  let scoreTotal    = ceiling . sum . map Lib.score $ rs
  let completionPercent = (100 * scoreTotal) `div` maxScoreTotal
  let progressBarLength = 50
  let progressBarCompleted = (completionPercent * progressBarLength) `div` 100
  let progressBarRemaining = progressBarLength - progressBarCompleted
  let progressBar = "["<> replicate progressBarCompleted '#' <> replicate progressBarRemaining '.'
                       <> "] (" <> show completionPercent <> "%)"
  let rfile = "report.txt"
  writeFile rfile report
  putStrLn $ "Report written to file " <> show rfile
  putStrLn $ "Tests passed: " <> progressBar
