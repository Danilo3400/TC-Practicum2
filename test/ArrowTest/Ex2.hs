
module ArrowTest.Ex2 where

import ArrowTest.Lib ( ExerciseResult(MkExerciseResult) )

grade2 :: IO ExerciseResult
grade2 = pure $ MkExerciseResult 2 10.0 10.0 ["This exercise is not tested automatically."]
