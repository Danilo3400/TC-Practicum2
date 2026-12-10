{-# LANGUAGE CPP #-}
module ArrowTest.Ex6 where

import ArrowTest.Lib ( ExerciseResult(MkExerciseResult) )

#ifdef ENABLE_GRADE6
import qualified ArrowTest.Ex6'
#endif

grade6 :: IO ExerciseResult

#ifdef ENABLE_GRADE6
grade6 = ArrowTest.Ex6'.grade6
# else
grade6 = pure $ MkExerciseResult 6 5.0 0.0 $
  "This test is disabled." :
  "To enable this test, re-run the autograder with Cabal flag -fenable-grade6" :
  []
#endif