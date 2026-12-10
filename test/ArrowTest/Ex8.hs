
module ArrowTest.Ex8 where

import ArrowTest.Lib ( ExerciseResult(MkExerciseResult) )

grade8 :: IO ExerciseResult
grade8 = pure $ MkExerciseResult 8 30.0 30.0 ["Tests are not yet implemented for this exercise."]