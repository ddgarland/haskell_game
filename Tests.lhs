Dustin Garland / dgarland / Testing file
------------------

> {-# OPTIONS_GHC -Wall -Werror #-}
> module Main (main) where
>
> import Board (Board, FnBoard, TreeBoard, fromList, member, pin, treeToList)
> import CaseFile (theCase)
> import Data.List (isInfixOf)
> import Game
>   ( Case (..), Clue (..), ClueId (..), Command (..), GameState (..)
>   , Outcome (..), Suspect (..), Validation (..)
>   , idText, parseCommand, respond, startGame, validateCase, validateName )
> import Test.QuickCheck (Testable, isSuccess, quickCheckResult)
> -- System.Exit is not in the course slides. I use it for Week 6
> -- (IO), so a failed test can end the program with a failure
> -- code. Cited in the report.
> import System.Exit (exitFailure)

This file checks the game. First I test the board, then the case
file, the detective's name, and the commands. A test is either a
QuickCheck property, which I run on random input, or a plain check
that is True or False.

Objective 8 (equational reasoning) and the testing slides.
What: each board law is a QuickCheck property, and I run it on
      both implementations. B3 with B4, and B5, are also proved
      on paper at the end of this file.
How:  a property is a function that returns True when the law
      holds. QuickCheck tries it on random input.
Why:  a test only covers the inputs it was run on. A proof covers
      every input. I do both so I can see what each one can and
      cannot tell me.

Random numbers would almost never repeat, but the laws are most
interesting when the same item is pinned more than once. So I
squeeze every random number into 0 to 5 before I use it.

> -- The numbers I draw the test items from.
> universe :: [Int]
> universe = [0 .. 5]
>
> -- I squeeze any number into that range.
> small   :: Int -> Int
> small n = n `mod` 6

A Build b turns a list of numbers into a board of kind b. I pass
the builder into each property, so one property runs for both
boards.

> -- How I build a board from a list of numbers.
> type Build b = [Int] -> b Int
>
> -- The function board.
> buildFn :: Build FnBoard
> buildFn = fromList . map small
>
> -- The tree board.
> buildTree :: Build TreeBoard
> buildTree = fromList . map small

I count two boards as the same when they agree on every item in
the universe.

> sameMembers       :: Board b => b Int -> b Int -> Bool
> sameMembers b1 b2 = and [member u b1 == member u b2 | u <- universe]

The laws, one property each. A property takes the builder first,
then the random values.

B1. Nothing is on an empty board.

> prop_emptyHasNothing         :: Board b => Build b -> Int -> Bool
> prop_emptyHasNothing build c = not (member (small c) (build []))

B2. After pinning d, the item c is on the board exactly when it
is d, or it was already on the board.

> prop_memberPin              :: Board b => Build b -> Int -> Int -> [Int] -> Bool
> prop_memberPin build c d xs =
>   member c' (pin d' board) == (c' == d' || member c' board)
>   where
>     c'    = small c
>     d'    = small d
>     board = build xs

B3. Pinning the same item twice is the same as pinning it once.

> prop_pinTwice            :: Board b => Build b -> Int -> [Int] -> Bool
> prop_pinTwice build c xs = sameMembers (pin c' (pin c' board)) (pin c' board)
>   where
>     c'    = small c
>     board = build xs

B4. The order of pinning two items does not matter.

> prop_pinCommutes              :: Board b => Build b -> Int -> Int -> [Int] -> Bool
> prop_pinCommutes build c d xs =
>   sameMembers (pin c' (pin d' board)) (pin d' (pin c' board))
>   where
>     c'    = small c
>     d'    = small d
>     board = build xs

B5. An item is on a board built from a list exactly when it is
in that list.

> prop_fromListMembers            :: Board b => Build b -> Int -> [Int] -> Bool
> prop_fromListMembers build c xs = member c' (build xs) == elem c' (map small xs)
>   where
>     c' = small c

B6. The two boards agree on every item after the same pins.

> prop_agree    :: [Int] -> Bool
> prop_agree xs =
>   and [member u (buildFn xs) == member u (buildTree xs) | u <- universe]

Two more properties are about the shape of the tree. I call a
list strictly ascending when it is sorted and has no repeats.

> strictlyAscending                :: Ord a => [a] -> Bool
> strictlyAscending (x : y : rest) = x < y && strictlyAscending (y : rest)
> strictlyAscending _              = True

The tree lists its items in ascending order, with no repeats.

> prop_treeOrdered    :: [Int] -> Bool
> prop_treeOrdered xs = strictlyAscending (treeToList (buildTree xs))

The tree lists exactly the items that are members.

> prop_treeListMatchesMembers    :: [Int] -> Bool
> prop_treeListMatchesMembers xs =
>   treeToList board == filter (\u -> member u board) universe
>   where
>     board = buildTree xs

quickCheck prints a result, but it does not tell the program
whether it passed. I use quickCheckResult, and isSuccess turns
that answer into a Boolean. main uses that Boolean to fail the
whole run if any property fails.

> -- Run one property under a name, and say whether it passed.
> check               :: Testable p => String -> p -> IO Bool
> check name property = do
>   putStr (name ++ ": ")
>   result <- quickCheckResult property
>   return (isSuccess result)
>
> -- A plain True or False check, under a name.
> unitCheck         :: String -> Bool -> IO Bool
> unitCheck name ok = do
>   putStrLn (name ++ ": " ++ (if ok then "passed" else "FAILED"))
>   return ok
>
> -- Every board property, on both boards where it applies.
> boardTests :: IO Bool
> boardTests = fmap and (sequence
>   [ check "B1 FnBoard" (prop_emptyHasNothing buildFn)
>   , check "B1 TreeBoard" (prop_emptyHasNothing buildTree)
>   , check "B2 FnBoard" (prop_memberPin buildFn)
>   , check "B2 TreeBoard" (prop_memberPin buildTree)
>   , check "B3 FnBoard" (prop_pinTwice buildFn)
>   , check "B3 TreeBoard" (prop_pinTwice buildTree)
>   , check "B4 FnBoard" (prop_pinCommutes buildFn)
>   , check "B4 TreeBoard" (prop_pinCommutes buildTree)
>   , check "B5 FnBoard" (prop_fromListMembers buildFn)
>   , check "B5 TreeBoard" (prop_fromListMembers buildTree)
>   , check "B6 implementations agree" prop_agree
>   , check "Tree is ordered with no repeats" prop_treeOrdered
>   , check "Tree list matches the members" prop_treeListMatchesMembers
>   ])

The game tests
--------------

These are the checks for the case file and the detective's name.
The case file has to pass its checks. I accept a name exactly
when it has some text, and an accepted name is tidied. A new game
keeps the name it was started with, and the name is still there
after I examine clues and when the case is solved. I find the
culprit and an innocent suspect from the case itself, so the
checks still work if I change the story.

> -- The problems in the case file. Empty means it passes.
> caseProblems :: [String]
> caseProblems = case validateCase theCase of
>   Valid _    -> []
>   Invalid ps -> ps
>
> -- Did the validation succeed?
> isValid             :: Validation a -> Bool
> isValid (Valid _)   = True
> isValid (Invalid _) = False
>
> -- I accept a typed name exactly when it has some text.
> prop_nameAcceptedIffText   :: String -> Bool
> prop_nameAcceptedIffText s = isValid (validateName s) == not (null (words s))
>
> -- An accepted name has single spaces, and none on the ends.
> prop_nameTidy   :: String -> Bool
> prop_nameTidy s = case validateName s of
>   Valid name -> name == unwords (words name)
>   Invalid _  -> True
>
> -- A new game keeps the name I started it with.
> prop_startGameKeepsName   :: String -> Bool
> prop_startGameKeepsName n = detName (startGame n) == n
>
> -- One detective, Sam, for the checks below.
> sampleGame :: GameState
> sampleGame = startGame "Sam"
>
> -- Examining a clue pins it, and Sam's name stays.
> examineWorks                       :: Clue -> Bool
> examineWorks (Clue (ClueId n) _ _) =
>   case respond theCase sampleGame ("examine " ++ show n) of
>     Continue st' _ ->
>       detName st' == "Sam" && member (ClueId n) (pinnedClues st')
>     Solved _ -> False
>
> -- Every clue in the case can be examined that way.
> examineKeepsName :: Bool
> examineKeepsName = all examineWorks (caseClues theCase)
>
> -- The culprit's id, the way the player types it.
> culpritText :: String
> culpritText = idText (caseCulprit theCase)
>
> -- Accusing the culprit solves the case, and the win text
> -- names the detective.
> winNamesDetective :: Bool
> winNamesDetective =
>   case respond theCase sampleGame ("accuse " ++ culpritText) of
>     Solved text  -> "detective Sam" `isInfixOf` text
>     Continue _ _ -> False
>
> -- A suspect who is not the culprit, if there is one.
> innocentText :: Maybe String
> innocentText = case [ idText (suspectId s) | s <- caseSuspects theCase
>                     , suspectId s /= caseCulprit theCase ] of
>   (i : _) -> Just i
>   []      -> Nothing
>
> -- A wrong accusation keeps the game going, with the same name.
> wrongKeepsName :: Bool
> wrongKeepsName = case innocentText of
>   Nothing -> False
>   Just i  -> case respond theCase sampleGame ("accuse " ++ i) of
>     Continue st' _ -> detName st' == "Sam"
>     Solved _       -> False
>
> -- Every game test, each with its own check.
> gameTests :: IO Bool
> gameTests = fmap and (sequence
>   [ unitCheck "The case file passes its checks" (null caseProblems)
>   , unitCheck "Spaces are tidied in a name"
>       (validateName "  Sam   Spade " == Valid "Sam Spade")
>   , unitCheck "A name made only of spaces is refused"
>       (validateName "   " == Invalid ["Please type a name."])
>   , check "A name is accepted exactly when it has text" prop_nameAcceptedIffText
>   , check "An accepted name has no extra spaces" prop_nameTidy
>   , check "A new game keeps the name it was started with" prop_startGameKeepsName
>   , unitCheck "Examining every clue keeps the name" examineKeepsName
>   , unitCheck "Solving the case names the detective" winNamesDetective
>   , unitCheck "A wrong accusation keeps the same detective" wrongKeepsName
>   , unitCheck "Commands ignore capitals and extra spaces"
>       (parseCommand "  EXAMINE   3 " == Valid (Examine (ClueId 3)))
>   , unitCheck "A blank command is refused"
>       (parseCommand "   " == Invalid ["Please type a command."])
>   ])

I run the board tests and the game tests. Both have to pass. If
either fails, the run ends with a failure code.

> -- Run everything. End with a failure code if anything failed.
> main :: IO ()
> main = do
>   boardOk <- boardTests
>   gameOk  <- gameTests
>   if boardOk && gameOk
>     then putStrLn "PHEW! All tests passed."
>     else do
>       putStrLn "Some tests FAILED."
>       exitFailure

Proofs (still to be written)
----------------------------

Proof A. B3 and B4 follow from B2. I treat two boards as the same
when they agree on member u for every u. So I show that member u
gives the same answer on both sides. I unfold with B2 twice, then
use that || is idempotent, commutative, and associative.

Proof B. B5 by induction on the list xs. The cases are the empty
list, the undefined list, and x : xs. The base case uses B1. The
step uses B2 and the induction hypothesis.
