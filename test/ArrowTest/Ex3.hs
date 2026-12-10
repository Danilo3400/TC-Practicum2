
module ArrowTest.Ex3 where

-- 3rd party libraries
import Control.Exception (SomeException, catch, evaluate, try)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import System.Directory.Recursive
import System.FilePath (splitDirectories, takeBaseName)
import Prelude

-- System under test
import Arrow.Lexer (alexScanTokens)
import Arrow.Model (Program)
import Arrow.Parser (parser)
import ParseLib.Core
import ParseLib.Derived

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

grade3 :: IO ExerciseResult
grade3 = do
  (score, feedback) <- testParse
  pure $ MkExerciseResult 3 15 score feedback

testParse :: IO (Double, [String])
testParse = catchAll $ do
  -- Test given programs (individual points)
  givenPrograms <- getFilesRecursive "examples/tests/parser_tests/given_programs/"
  givenResults <- mapM testGivenProgram givenPrograms

  -- Test properties (all-or-nothing per property)
  propertyDirs <- getSubdirsRecursive "examples/tests/parser_tests/properties/"
  propertyResults <- concat <$> mapM testPropertyDir propertyDirs

  -- Calculate scores with deductions
  let givenDeductions = sum [1.0 | r <- givenResults, not (trSuccess r)]
      propertyDeductions = calculatePropertyDeductions propertyResults
      totalDeductions = givenDeductions + propertyDeductions
      totalScore = max 0.0 (15.0 - totalDeductions)

      passCount = length $ filter trSuccess (givenResults ++ propertyResults)
      totalCount = length givenResults + length propertyResults

      feedback =
        ("Passed " ++ show passCount ++ "/" ++ show totalCount ++ " tests")
          : formatFeedback givenResults propertyResults

  return (totalScore, feedback)

-- | Catch all exceptions and return zero score
catchAll :: IO (Double, [String]) -> IO (Double, [String])
catchAll action = catch action $ \(e :: SomeException) ->
  return (0.0, ["error: Parser test suite crashed"])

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

-- | Test a single given program file (worth 1 point each)
testGivenProgram :: FilePath -> IO TestResult
testGivenProgram filepath = catchTest $ do
  arrowString <- readFile filepath
  parseProgram arrowString
  return $ TestResult True Nothing ""
  where
    catchTest action = catch action $ \(_ :: SomeException) ->
      return $
        TestResult
          False
          Nothing
          ("FAILED: " ++ takeBaseName filepath ++ ".arrow (given test in starting framework, -1 point)")

-- | Test a property directory
testPropertyDir :: FilePath -> IO [TestResult]
testPropertyDir dirPath = catchEmpty $ do
  let (propertyName, weight) = extractPropertyNameAndWeight dirPath
      propInfo = PropertyInfo propertyName weight

  shouldParseFiles <- getFilesRecursive (dirPath ++ "/should_parse/")
  shouldFailFiles <- getFilesRecursive (dirPath ++ "/should_fail/")

  if null shouldParseFiles && null shouldFailFiles
    then return []
    else do
      parseResults <- mapM (testShouldParse propInfo) shouldParseFiles
      failResults <- mapM (testShouldFail propInfo) shouldFailFiles
      return (parseResults ++ failResults)
  where
    catchEmpty action = catch action $ \(_ :: SomeException) -> return []

-- | Test a file that should parse successfully
testShouldParse :: PropertyInfo -> FilePath -> IO TestResult
testShouldParse propInfo filepath = testFile propInfo filepath True

-- | Test a file that should fail to parse
testShouldFail :: PropertyInfo -> FilePath -> IO TestResult
testShouldFail propInfo filepath = testFile propInfo filepath False

-- | Generic file test for both should_parse and should_fail cases
testFile :: PropertyInfo -> FilePath -> Bool -> IO TestResult
testFile propInfo filepath shouldSucceed = catchTest $ do
  arrowString <- readFile filepath
  parsed <- tryParse arrowString
  let success = parsed == shouldSucceed
      prefix = if shouldSucceed then "should parse: " else "should not parse: "
      testName = hyphenToSpaces $ takeBaseName filepath
      msg = if success then "" else prefix ++ testName
  return $ TestResult success (Just propInfo) msg
  where
    catchTest action = catch action $ \(_ :: SomeException) ->
      return $ TestResult (not shouldSucceed) (Just propInfo) ""

-- | Format feedback by grouping property failures
formatFeedback :: [TestResult] -> [TestResult] -> [String]
formatFeedback givenResults propertyResults =
  let givenFailures = [trMessage r | r <- givenResults, not (trSuccess r)]

      -- Group property results by property
      propertyGroups =
        Map.fromListWith
          (++)
          [ (pi, [(trSuccess r, trMessage r)])
            | r <- propertyResults,
              Just pi <- [trProperty r]
          ]

      formattedProperties = concatMap formatPropertyGroup (Map.toList propertyGroups)
   in givenFailures ++ formattedProperties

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

-- | Extract property name and weight from directory path
extractPropertyNameAndWeight :: FilePath -> (String, Double)
extractPropertyNameAndWeight path =
  let lastDir = last $ splitDirectories path
      parts = splitOn '_' lastDir
      nameParts = init parts
      name = hyphenToSpaces $ unwords nameParts
      lastPart = last parts
      weight = case reads (takeWhile (`elem` "0123456789.") lastPart) of
        [(n, _)] -> n
        _ -> error $ "Could not extract points from property directory name: " ++ path
   in (name, weight)

-- | Split string on delimiter
splitOn :: Char -> String -> [String]
splitOn delim = foldr f [[]]
  where
    f c (x : xs)
      | c == delim = [] : x : xs
      | otherwise = (c : x) : xs
    f _ [] = []

-- | Convert hyphens to spaces
hyphenToSpaces :: String -> String
hyphenToSpaces = map (\c -> if c == '-' then ' ' else c)

-- | Try to parse a program, returning True on success, False on failure
tryParse :: String -> IO Bool
tryParse arrowString = do
  result <- try $ do
    let tokens = alexScanTokens arrowString
        program = parser tokens
    _ <- evaluate (length (show program))
    return ()
  case result of
    Prelude.Right () -> return True
    Prelude.Left (_ :: SomeException) -> return False

-- | Parse a program or throw an exception
parseProgram :: String -> IO Program
parseProgram arrowString = do
  let tokens = alexScanTokens arrowString
      program = parser tokens
  _ <- evaluate (length (show program))
  return program