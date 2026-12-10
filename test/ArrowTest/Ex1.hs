
module ArrowTest.Ex1 where

-- 3rd party libraries
import Control.Exception (SomeException, catch, evaluate, try)
import Data.Map.Strict qualified as Map
import Prelude

-- System under test
import Arrow.Lexer (alexScanTokens)
import Arrow.Model (Token)

-- Other tester modules
import ArrowTest.Lib ( ExerciseResult(MkExerciseResult) )


-- | Result of a single test
data TestResult = TestResult
  { trSuccess :: Bool,
    trProperty :: Maybe PropertyInfo,
    trMessage :: String
  }
  deriving (Show)

-- | Property metadata
data PropertyInfo = PropertyInfo
  { piName :: String,
    piWeight :: Double
  }
  deriving (Show, Eq, Ord)

grade1 :: IO ExerciseResult
grade1 = do
  (score, feedback) <- testLexer
  pure $ MkExerciseResult 1 10 score feedback

testLexer :: IO (Double, [String])
testLexer = catchAll $ do
  -- Test properties (all-or-nothing per property)
  let propertyTests =
        [ testProperty "basic symbols" 2.0 basicSymbolTests,
          testProperty "command keywords" 1.0 commandKeywordTests,
          testProperty "control keywords" 1.0 controlKeywordTests,
          testProperty "direction keywords" 1.0 directionKeywordTests,
          testProperty "pattern keywords" 1.0 patternKeywordTests,
          testProperty "identifiers" 2.0 identifierTests,
          testProperty "comments" 1.0 commentTests,
          testProperty "whitespace handling" 1.0 whitespaceTests,
          testProperty "invalid input rejection" 1.0 invalidInputTests
        ]

  propertyResults <- concat <$> sequence propertyTests

  -- Calculate scores with deductions
  let propertyDeductions = calculatePropertyDeductions propertyResults
      totalScore = max 0.0 (10.0 - propertyDeductions)

      passCount = length $ filter trSuccess propertyResults
      totalCount = length propertyResults

      feedback =
        ("Passed " ++ show passCount ++ "/" ++ show totalCount ++ " tests")
          : formatFeedback propertyResults

  return (totalScore, feedback)

-- | Catch all exceptions and return zero score
catchAll :: IO (Double, [String]) -> IO (Double, [String])
catchAll action = catch action $ \(e :: SomeException) ->
  return (0.0, ["error: Lexer test suite crashed"])

-- | Calculate property deductions: deduct weight if any test fails
calculatePropertyDeductions :: [TestResult] -> Double
calculatePropertyDeductions results =
  let -- Group test results by property
      grouped =
        Map.fromListWith
          (++)
          [(pi, [trSuccess r]) | r <- results, Just pi <- [trProperty r]]

      -- Deduct points for properties where any test failed
      deductions = sum [piWeight pi | (pi, successes) <- Map.toList grouped, not (and successes)]
   in deductions

-- | Property test definition
data PropertyTest = PropertyTest
  { ptName :: String,
    ptInput :: String,
    ptExpectedCount :: Int,
    ptShouldSucceed :: Bool -- True if should lex successfully, False if should fail
  }

basicSymbolTests :: [PropertyTest]
basicSymbolTests =
  [ PropertyTest "arrow symbol" "->" 1 True,
    PropertyTest "period" "." 1 True,
    PropertyTest "comma" "," 1 True,
    PropertyTest "semicolon" ";" 1 True,
    PropertyTest "underscore" "_" 1 True,
    PropertyTest "multiple symbols" "->, ., ;" 5 True
  ]

commandKeywordTests :: [PropertyTest]
commandKeywordTests =
  [ PropertyTest "go command" "go" 1 True,
    PropertyTest "take command" "take" 1 True,
    PropertyTest "mark command" "mark" 1 True,
    PropertyTest "nothing command" "nothing" 1 True,
    PropertyTest "turn command" "turn" 1 True,
    PropertyTest "all commands" "go take mark nothing turn" 5 True
  ]

controlKeywordTests :: [PropertyTest]
controlKeywordTests =
  [ PropertyTest "case keyword" "case" 1 True,
    PropertyTest "of keyword" "of" 1 True,
    PropertyTest "end keyword" "end" 1 True,
    PropertyTest "case expression" "case front of Empty -> go end" 7 True
  ]

directionKeywordTests :: [PropertyTest]
directionKeywordTests =
  [ PropertyTest "left direction" "left" 1 True,
    PropertyTest "right direction" "right" 1 True,
    PropertyTest "front direction" "front" 1 True,
    PropertyTest "all directions" "left right front" 3 True,
    PropertyTest "turn with direction" "turn left, turn right" 5 True
  ]

patternKeywordTests :: [PropertyTest]
patternKeywordTests =
  [ PropertyTest "Empty pattern" "Empty" 1 True,
    PropertyTest "Lambda pattern" "Lambda" 1 True,
    PropertyTest "Debris pattern" "Debris" 1 True,
    PropertyTest "Asteroid pattern" "Asteroid" 1 True,
    PropertyTest "Boundary pattern" "Boundary" 1 True,
    PropertyTest "all patterns" "Empty Lambda Debris Asteroid Boundary _" 6 True
  ]

identifierTests :: [PropertyTest]
identifierTests =
  [ PropertyTest "simple identifier" "main" 1 True,
    PropertyTest "identifier with digits" "rule123" 1 True,
    PropertyTest "identifier with plus" "move+" 1 True,
    PropertyTest "identifier with minus" "move-left" 1 True,
    PropertyTest "identifier with mixed chars" "do+this-2" 1 True,
    PropertyTest "multiple identifiers" "main rule1 helper" 3 True,
    PropertyTest "identifier not keyword" "goto" 1 True,
    PropertyTest "identifier starting with digit" "2rule" 1 True,
    PropertyTest "complete rule" "main -> go, take." 6 True,
    PropertyTest "rule with case" "check -> case front of Empty -> go end." 10 True
  ]

commentTests :: [PropertyTest]
commentTests =
  [ PropertyTest "comment removes tokens" "go -- this is a comment\ntake" 2 True,
    PropertyTest "comment at end of file (no carriage return)" "mark -- end comment" 1 True,
    PropertyTest "multiple line comments" "go\n-- comment 1\ntake\n-- comment 2\nmark" 3 True,
    PropertyTest "comment with keywords" "turn -- left right front\nleft" 2 True,
    PropertyTest "empty line after comment" "go -- comment\n\ntake" 2 True
  ]

whitespaceTests :: [PropertyTest]
whitespaceTests =
  [ PropertyTest "spaces between tokens" "go    take     mark" 3 True,
    PropertyTest "newlines between tokens" "go\ntake\nmark" 3 True,
    PropertyTest "tabs between tokens" "go\ttake\tmark" 3 True,
    PropertyTest "mixed whitespace" "go  \n\t  take \n mark" 3 True,
    PropertyTest "no whitespace with symbols" "go,take,mark" 5 True
  ]

invalidInputTests :: [PropertyTest]
invalidInputTests =
  [ PropertyTest "@" "@" 0 False,
    PropertyTest "#" "#" 0 False,
    PropertyTest "$" "$" 0 False,
    PropertyTest "&" "&" 0 False,
    PropertyTest "%" "%" 0 False,
    PropertyTest "invalid character in program" "go @ take" 0 False,
    PropertyTest "!" "!" 0 False,
    PropertyTest "?" "?" 0 False
  ]

testProperty :: String -> Double -> [PropertyTest] -> IO [TestResult]
testProperty propertyName weight tests = do
  let propInfo = PropertyInfo propertyName weight
  mapM (testPropertyCase propInfo) tests

testPropertyCase :: PropertyInfo -> PropertyTest -> IO TestResult
testPropertyCase propInfo (PropertyTest name input expectedCount shouldSucceed) = catchTest $ do
  result <- tryLex input
  case (result, shouldSucceed) of
    (Just tokens, True) ->
      -- Should succeed: check token count
      let actualCount = length tokens
          success = actualCount == expectedCount
          tokenWord = if expectedCount == 1 then "token" else "tokens"
          gotWord = if actualCount == 1 then "token" else "tokens"
          msg =
            if success
              then ""
              else
                name
                  ++ " (expected "
                  ++ show expectedCount
                  ++ " "
                  ++ tokenWord
                  ++ ", got "
                  ++ show actualCount
                  ++ " "
                  ++ gotWord
                  ++ ")"
       in return $ TestResult success (Just propInfo) msg
    (Nothing, False) ->
      -- Should fail: correctly rejected
      return $ TestResult True (Just propInfo) ""
    (Just _, False) ->
      -- Should fail but succeeded
      return $ TestResult False (Just propInfo) (name ++ " (should reject invalid input)")
    (Nothing, True) ->
      -- Should succeed but failed
      return $ TestResult False (Just propInfo) (name ++ " (lexer failed on valid input)")
  where
    catchTest action = catch action $ \(_ :: SomeException) ->
      return $ TestResult False (Just propInfo) (name ++ " (lexer crashed)")

-- | Try to lex input, returning Just tokens on success, Nothing on failure
tryLex :: String -> IO (Maybe [Token])
tryLex input = do
  result <- try $ lexAndEvaluate input
  case result of
    Prelude.Right tokens -> return (Just tokens)
    Prelude.Left (_ :: SomeException) -> return Nothing

-- | Lex input and force evaluation of the token list
lexAndEvaluate :: String -> IO [Token]
lexAndEvaluate input = do
  let tokens = alexScanTokens input
  _ <- evaluate (length tokens)
  mapM_ (evaluate . tokenLength) tokens -- Force evaluation of token data
  return tokens
  where
    -- Helper to force evaluation without using show
    tokenLength :: Token -> Int
    tokenLength _ = 1

-- | Format feedback by grouping property failures
formatFeedback :: [TestResult] -> [String]
formatFeedback propertyResults =
  let -- Group property results by property
      propertyGroups =
        Map.fromListWith
          (++)
          [ (pi, [(trSuccess r, trMessage r)])
            | r <- propertyResults,
              Just pi <- [trProperty r]
          ]

      formattedProperties = concatMap formatPropertyGroup (Map.toList propertyGroups)
   in formattedProperties

-- | Format a single property group with its failed tests
formatPropertyGroup :: (PropertyInfo, [(Bool, String)]) -> [String]
formatPropertyGroup (PropertyInfo name weight, results) =
  let allPassed = all fst results
      failures = [msg | (False, msg) <- results, not (null msg)]
      noun = if weight == 1 then "point" else "points"
   in if allPassed
        then []
        else
          ("FAILED: " ++ name ++ " (" ++ show weight ++ " " ++ noun ++ ")")
            : map ("  - " ++) failures