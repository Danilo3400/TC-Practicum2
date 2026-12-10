
module ArrowTest.Ex7 where

-- System under test
import Arrow.Model
import Arrow.Algebra
import Arrow.Interpreter
import Arrow.Lexer
import Arrow.Parser

-- Other tester modules
import ArrowTest.Lib ( ExerciseResult(MkExerciseResult) )

grade7 :: IO ExerciseResult
grade7 = pure $ MkExerciseResult 7 30.0 30.0 ["Tests are not yet implemented for this exercise."]