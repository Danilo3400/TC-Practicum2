
module ArrowTest.Ex5 where

-- 3rd party libraries
import Control.Exception (SomeException, catch, evaluate)

-- System under test
import Arrow.Algebra (checkProgram)
import Arrow.Lexer (alexScanTokens)
import Arrow.Parser (parser)
import ParseLib.Core
import ParseLib.Derived

-- Other tester modules
import ArrowTest.Lib ( ExerciseResult(MkExerciseResult) )

grade5 :: IO ExerciseResult
grade5 = do
  (score, feedback) <- testChecks
  pure $ MkExerciseResult 5 25 score feedback

testChecks :: IO (Double, [String])
testChecks =
  catch
    ( do
        results <-
          sequence
            [ checkOne      1 True "examples/tests/Simple.arrow" "Basic valid program detection",
              checkOne      2 True "examples/tests/Sane.arrow" "Valid program detection",
              checkOpposing 5 (True, False) ("examples/tests/NoUndefRule.arrow","examples/tests/UndefRule.arrow") "Undefined rule detection",
              checkOpposing 2 (True, False) ("examples/tests/NotNoStart.arrow","examples/tests/NoStart.arrow") "Missing start rule detection",
              checkOpposing 5 (True, False) ("examples/tests/NoDoubleRule.arrow","examples/tests/DoubleRule.arrow") "Duplicate rule detection",
              checkOpposing 5 (True, False) ("examples/tests/NoIncompletePatterns.arrow","examples/tests/IncompletePatterns.arrow") "Incomplete pattern detection",
              checkOpposing 2 (True, False) ("examples/tests/NotEmpty.arrow","examples/tests/Empty.arrow") "Empty program detection",
              checkOpposing 3 (True, False) ("examples/tests/NotVeryWrong.arrow","examples/tests/VeryWrong.arrow") "Multiple errors detection"
            ]
        let passed = length $ filter (\(_, b, _) -> b) results
        let total = length results
        let score = fromIntegral $ sum $ map (\(p, _, _) -> p) results
        let feedback = map (\(_, _, s) -> s) results
        return (score, ("Passed " ++ show passed ++ " out of " ++ show total ++ " tests") : feedback)
    )
    ( \e -> do
        let err = show (e :: SomeException)
        return (0.0, ["error: Sanity checks crashed: " ++ err])
    )

checkOne :: Int -> Bool -> String -> String -> IO (Int, Bool, String)
checkOne ps ref path testName =
  catch
    ( do
        arrowString <- readFile path
        let tokens = alexScanTokens arrowString
        let program = parser tokens
        let result = checkProgram program
        if ref == result
          then return (ps, True, "OK " ++ testName)
          else return (0, False, "FAIL " ++ testName ++ ": " ++ path ++ " (expected " ++ show ref ++ ", got " ++ show result ++ ")")
    )
    ( \e -> do
        let err = show (e :: SomeException)
        return (0, False, "FAIL " ++ testName ++ ": error: " ++ err)
    )

checkOpposing :: Int -> (Bool, Bool) -> (String, String) -> String -> IO (Int, Bool, String)
checkOpposing ps (ref1, ref2) (path1, path2) testName =
  catch
    ( do
        arrowString1 <- readFile path1
        let tokens1 = alexScanTokens arrowString1
        let program1 = parser tokens1
        let result1 = checkProgram program1
        arrowString2 <- readFile path2
        let tokens2 = alexScanTokens arrowString2
        let program2 = parser tokens2
        let result2 = checkProgram program2
        if ref1 == result1 && ref2 == result2
          then return (ps, True, "OK " ++ testName)
          else
            return
              ( 0,
                False,
                "FAIL "
                  ++ testName
                  ++ ": "
                  ++ path1
                  ++ " (expected "
                  ++ show ref1
                  ++ ", got "
                  ++ show result1
                  ++ ") and "
                  ++ path2
                  ++ " (expected "
                  ++ show ref2
                  ++ ", got "
                  ++ show result2
                  ++ ")"
              )
    )
    ( \e -> do
        let err = show (e :: SomeException)
        return (0, False, "FAIL " ++ testName ++ ": error: " ++ err)
    )