
module ArrowTest.Ex4 where

import ArrowTest.Lib ( ExerciseResult(MkExerciseResult) )

grade4 :: IO ExerciseResult
grade4 = pure $ MkExerciseResult 4 25.0 25.0 ["This exercise is not tested automatically."]