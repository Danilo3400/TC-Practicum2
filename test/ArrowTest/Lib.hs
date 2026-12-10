module ArrowTest.Lib where

data ExerciseResult = MkExerciseResult
  { exNum :: Int
  , maxScore :: Double
  , score :: Double
  , feedback :: [String]
  }

formatResult :: ExerciseResult -> String
formatResult MkExerciseResult{exNum,maxScore,score, feedback} =
  replicate 42 '-'
    ++ "\n"
    ++ "Exercise "
    ++ show exNum
    ++ ": "
    ++ show score
    ++ "/"
    ++ show maxScore
    ++ "\n"
    ++ replicate 42 '-'
    ++ "\n"
    ++ unlines (map ("  " ++) feedback)
