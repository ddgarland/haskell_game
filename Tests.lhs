Dustin Garland / dgarland / Tests file
------------------
This file checks the program without a terminal. It runs every case
in Cases.lhs through the validator, checks the command parser, the
game rules and the board. Some checks are exact, and others are
QuickCheck properties that run on many random inputs. Each test is a
name and an action that says whether it passed. The QuickCheck
library is not part of base, so install it first, then run the file
with runghc Tests.lhs.

> {-# OPTIONS_GHC -Wall -Werror #-} -- warnings are errors
> module Tests (main) where         -- exports the test runner

Imports
------------------

> import Board (empty, member, pin, pinned)  -- the board operations
> import Cases (allCases)                    -- every case in the game
> import Data.Char (toUpper)                 -- upper-case a name
> import qualified Murder                     -- the murder case
> import qualified Sovereign                  -- the unsolvable case
> import System.Exit (exitFailure)           -- stop with a failure code
> import Test.QuickCheck
>   ( Property, choose, elements, forAll, isSuccess, listOf1  -- random inputs
>   , quickCheckResult )                                      -- run a property
> import Game
>   ( Case (..), Command (..), Difficulty (..), Outcome (..)  -- game types
>   , Validation (..), ClueId (..), SuspectId (..)            -- more game types
>   , startGame, respond, parseCommand, validateCase )        -- game functions

Each test has a name and an action. The action gives True when the
test passes.

> type Test = (String, IO Bool)  -- a name and an action that says whether it passed

Helpers
------------------
These small functions read the results that the game returns, so the
tests can ask yes or no questions about them.

> isValid :: Validation a -> Bool        -- the type of a check result
> isValid (Valid _) = True               -- a value means it passed
> isValid (Invalid _) = False            -- problems mean it failed
>
> isInvalid :: Validation a -> Bool
> isInvalid = not . isValid
>
> isSolved :: Outcome -> Bool
> isSolved (Solved _) = True
> isSolved _ = False
>
> isLost :: Outcome -> Bool
> isLost (Lost _) = True
> isLost _ = False
>
> isUnsolved :: Outcome -> Bool
> isUnsolved (Unsolved _) = True
> isUnsolved _ = False
>
> isOpen :: Outcome -> Bool
> isOpen (Continue _ _) = True
> isOpen _ = False

runLines starts a new game for the case and difficulty, then gives
each typed line to respond in turn. It stops early once the game is
no longer Continue.

> runLines :: Case -> Difficulty -> [String] -> Outcome
> runLines c d inputs = foldl step (Continue (startGame "Tester" d) "") inputs
>   where
>     step (Continue st _) line = respond c st line
>     step done _ = done

Case tests
------------------
Every case in the list must pass validation. Each one gets its own
test, named by its title.

> caseTests :: [Test]
> caseTests =
>   [ (caseTitle c ++ " passes validation", return (isValid (validateCase c)))
>   | c <- allCases ]

Properties
------------------
QuickCheck generates random inputs for each property and checks that
it holds for all of them. When a property fails, it prints the input
that broke it.

> prop_pinThenMember :: Int -> Bool
> prop_pinThenMember x = member x (pin x empty)
>
> prop_pinnedIsTheMatch :: [Int] -> Int -> Bool
> prop_pinnedIsTheMatch xs x = pinned xs (pin x empty) == filter (== x) xs
>
> prop_everyPinIsAMember :: [Int] -> Bool
> prop_everyPinIsAMember xs = all (`member` foldr pin empty xs) xs
>
> prop_examineParsesAnyNumber :: Int -> Bool
> prop_examineParsesAnyNumber n = parseCommand ("examine " ++ show n) == Valid (Examine (ClueId n))
>
> prop_accuseIgnoresCapitals :: Property
> prop_accuseIgnoresCapitals = forAll (listOf1 (elements ['a' .. 'z'])) $ \name ->
>   parseCommand ("ACCUSE " ++ map toUpper name) == Valid (Accuse (SuspectId name))
>
> prop_easyNeverLoses :: Property
> prop_easyNeverLoses = forAll (choose (1, 20 :: Int)) $ \n ->
>   isOpen (runLines Murder.theCase Easy (replicate n "accuse tomas"))
>
> prop_normalLosesAtThree :: Property
> prop_normalLosesAtThree = forAll (choose (1, 20 :: Int)) $ \n ->
>   isLost (runLines Murder.theCase Normal (replicate n "accuse tomas")) == (n >= 3)
>
> prop_hardLosesAtTwo :: Property
> prop_hardLosesAtTwo = forAll (choose (1, 20 :: Int)) $ \n ->
>   isLost (runLines Murder.theCase Hard (replicate n "accuse tomas")) == (n >= 2)
>
> prop_wrongSuspectsStayOpen :: Property
> prop_wrongSuspectsStayOpen = forAll (elements ["marguerite", "iris", "tomas"]) $ \s ->
>   isOpen (runLines Murder.theCase Normal ["accuse " ++ s])

Command tests
------------------

> commandTests :: [Test]
> commandTests =
>   [ ("examine 1 parses", return (parseCommand "examine 1" == Valid (Examine (ClueId 1))))
>   , ("examine parses any number", isSuccess <$> quickCheckResult prop_examineParsesAnyNumber)
>   , ("accuse ignores capitals", isSuccess <$> quickCheckResult prop_accuseIgnoresCapitals)
>   , ("examine needs a number", return (isInvalid (parseCommand "examine x")))
>   , ("an empty line is rejected", return (isInvalid (parseCommand "")))
>   , ("an unknown word is rejected", return (isInvalid (parseCommand "dance")))
>   ]

Rule tests
------------------
These tests play typed lines against the murder and sovereign cases.
The properties play many random sequences of wrong accusations.

> ruleTests :: [Test]
> ruleTests =
>   [ ("the right accusation solves the murder", return (isSolved (runLines Murder.theCase Normal ["accuse victor"])))
>   , ("a wrong accusation keeps the murder open", return (isOpen (runLines Murder.theCase Normal ["accuse tomas"])))
>   , ("the solvable case cannot be closed", return (isOpen (runLines Murder.theCase Normal ["close"])))
>   , ("the unsolvable case closes unsolved", return (isUnsolved (runLines Sovereign.theCase Normal ["close"])))
>   , ("the unsolvable case cannot be won", return (isOpen (runLines Sovereign.theCase Normal ["accuse ruben"])))
>   , ("easy never loses", isSuccess <$> quickCheckResult prop_easyNeverLoses)
>   , ("normal loses at three strikes", isSuccess <$> quickCheckResult prop_normalLosesAtThree)
>   , ("hard loses at two strikes", isSuccess <$> quickCheckResult prop_hardLosesAtTwo)
>   , ("wrong suspects keep the case open", isSuccess <$> quickCheckResult prop_wrongSuspectsStayOpen)
>   ]

Board tests
------------------
The board must remember pinned clues and report only the pinned ids
from a list.

> boardTests :: [Test]
> boardTests =
>   [ ("an empty board pins nothing", return (not (member (1 :: Int) empty)))
>   , ("a pinned clue is a member", isSuccess <$> quickCheckResult prop_pinThenMember)
>   , ("pinned keeps only the matching ids", isSuccess <$> quickCheckResult prop_pinnedIsTheMatch)
>   , ("every pinned id is a member", isSuccess <$> quickCheckResult prop_everyPinIsAMember)
>   ]

Running the tests
------------------
report prints one line per test. main runs every group, prints the
totals, and exits with a failure code when any test fails.

> report :: Test -> IO Bool
> report (name, run) = do
>   ok <- run
>   putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)
>   return ok
>
> main :: IO ()
> main = do
>   results <- mapM report (caseTests ++ commandTests ++ ruleTests ++ boardTests)
>   let failures = length (filter not results)
>   putStrLn (show (length results - failures) ++ " passed, " ++ show failures ++ " failed.")
>   if failures == 0 then return () else exitFailure