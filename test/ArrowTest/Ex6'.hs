
module ArrowTest.Ex6' where

-- 3rd party libraries
import Data.Map (Map)
import Data.Map qualified as Map
import Control.Exception (SomeException, catch, evaluate)

-- System under test
import Arrow.Algebra (checkProgram)
import Arrow.Interpreter (toEnvironment)
import Arrow.Lexer (alexScanTokens)
import Arrow.Model (Program)
import Arrow.Parser (parser)

-- Other tester modules
import ArrowTest.Lib

grade6 :: IO ExerciseResult
grade6 = do
  (score, feedback) <- testToEnvironment
  return $ MkExerciseResult 6 5 score feedback

-- Test data: (path, shouldPass, expectedRuleCount)
testFiles :: [(String, Bool, Int)]
testFiles =
  [ ("examples/tests/Simple.arrow", True, 4),
    ("examples/tests/Sane.arrow", True, 5),
    ("examples/tests/NoUndefRule.arrow", True, 4),
    ("examples/tests/UndefRule.arrow", False, 0),
    ("examples/tests/NotNoStart.arrow", True, 4),
    ("examples/tests/NoStart.arrow", False, 0),
    ("examples/tests/NoDoubleRule.arrow", True, 3),
    ("examples/tests/DoubleRule.arrow", False, 0),
    ("examples/tests/NoIncompletePatterns.arrow", True, 4),
    ("examples/tests/IncompletePatterns.arrow", False, 0),
    ("examples/tests/NotEmpty.arrow", True, 1),
    ("examples/tests/VeryWrong.arrow", False, 0)
  ]

testToEnvironment :: IO (Double, [String])
testToEnvironment =
  catch
    ( do
        -- Phase 1: Check if toEnvironment behaviour matches lex -> parse -> checkProgram
        phase1Results <- mapM checkToEnvironmentBehaviour testFiles
        let phase1Mismatches = length $ filter not $ map (\(_, match, _, _) -> match) phase1Results
        let phase1Penalty = if phase1Mismatches > 0 then 2 else 0
        let usesEmptyMap = any (\(_, _, empty, _) -> empty) phase1Results

        -- Phase 2: Check environment size for valid programs
        let validFiles = filter (\(_, shouldPass, _) -> shouldPass) testFiles
        phase2Results <- mapM checkEnvironmentSize validFiles
        let phase2Failures = length $ filter not $ map snd phase2Results
        let phase2Penalty = phase2Failures

        -- Calculate score
        let totalPenalty = phase1Penalty + phase2Penalty
        let score = max 0 (5 - totalPenalty)

        -- Generate feedback
        let feedback =
              [ if phase1Mismatches == 0
                  then "OK: toEnvironment behaviour: lexes -> parsers -> performs checkProgram"
                  else "FAIL: toEnvironment behaviour differs from checkProgram for " ++ show phase1Mismatches ++ " file(s) (-2 points)"
              ]
                ++ [ "OK: toEnvironment returns empty map on invalid programs (throwing an error was also acceptable)"
                     | usesEmptyMap
                   ]
                ++ concatMap
                  ( \(path, match, empty, msg) ->
                      ([msg | not match || empty])
                  )
                  phase1Results
                ++ if phase2Failures > 0
                  then
                    ("FAIL: Environment size incorrect for " ++ show phase2Failures ++ " file(s) (-" ++ show phase2Failures ++ " point(s))") : concatMap (\(msg, ok) -> ([msg | not ok])) phase2Results
                  else ["OK: All environment sizes correct"]

        return (fromIntegral score, feedback)
    )
    ( \e -> do
        let err = show (e :: SomeException)
        return (0.0, ["error: toEnvironment tests crashed: " ++ err])
    )

-- Check if toEnvironment behaviour matches checkProgram
-- Returns: (path, behaviourMatches, usesEmptyMap, feedbackMessage)
-- Note: We only check if toEnvironment correctly follows checkProgram's behaviour,
-- not whether checkProgram itself is correct (that's Grade 5's job).
checkToEnvironmentBehaviour :: (String, Bool, Int) -> IO (String, Bool, Bool, String)
checkToEnvironmentBehaviour (path, _, _) =
  catch
    ( do
        arrowString <- readFile path
        let tokens = alexScanTokens arrowString
        let program = parser tokens
        let checkResult = checkProgram program

        -- Try toEnvironment and see what happens
        envResult <-
          catch
            ( do
                env <- evaluate $ toEnvironment arrowString
                envSize <- evaluate $ Map.size env
                return $ Right (env, envSize)
            )
            ( \e -> do
                let err = show (e :: SomeException)
                return $ Left err
            )

        case (checkResult, envResult) of
          -- checkProgram says True, toEnvironment succeeds (correct)
          (True, Right _) ->
            return (path, True, False, "OK: " ++ path)
          -- checkProgram says True, toEnvironment fails (incorrect)
          (True, Left err) ->
            return (path, False, False, "FAIL: " ++ path ++ " checkProgram returned True but toEnvironment threw error: " ++ err)
          -- checkProgram says False, toEnvironment fails (correct)
          (False, Left _) ->
            return (path, True, False, "OK: " ++ path)
          -- checkProgram says False, toEnvironment returns empty map (acceptable alternative to error)
          (False, Right (env, 0)) ->
            return (path, True, True, "OK: " ++ path)
          -- checkProgram says False, toEnvironment returns non-empty map (incorrect)
          (False, Right (env, sz)) ->
            return (path, False, False, "FAIL: " ++ path ++ " checkProgram returned False but toEnvironment returned map with " ++ show sz ++ " entries")
    )
    ( \e -> do
        let err = show (e :: SomeException)
        return (path, False, False, "FAIL: " ++ path ++ " error during test: " ++ err)
    )

-- Check if environment has the correct number of rules
-- Returns: (feedbackMessage, isCorrect)
checkEnvironmentSize :: (String, Bool, Int) -> IO (String, Bool)
checkEnvironmentSize (path, _, expectedCount) =
  catch
    ( do
        arrowString <- readFile path
        env <- evaluate $ toEnvironment arrowString
        actualCount <- evaluate $ Map.size env
        if actualCount == expectedCount
          then return ("OK: " ++ path ++ " has " ++ show actualCount ++ " rules", True)
          else
            return
              ( "FAIL: " ++ path ++ " has " ++ show actualCount ++ " rules, expected " ++ show expectedCount,
                False
              )
    )
    ( \e -> do
        let err = show (e :: SomeException)
        return ("FAIL: " ++ path ++ " error: " ++ err, False)
    )