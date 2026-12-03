Dustin Garland / dgarland / Game file
------------------

> {-# OPTIONS_GHC -Wall -Werror #-}
> module Game where
>
> import Board (Board (..), TreeBoard)
> import Data.List (intercalate)

This file is everything the game knows and decides: the types, the
checks on the case, the reading of typed commands, the text shown
to the player, and the rules. It never prints or reads anything.

Objective 1 (pure functions and side effects).
What: every function in this file.
How:  each one only computes a result from its arguments. I do not
      change the game state in place. A rule takes the old state
      and returns a new one.
Why:  a function with no input or output can be tested by calling
      it, with no terminal. Only Main.lhs talks to the player, and
      it does that by calling respond below.

Objective 9 (polymorphism).
What: Validation a. One type that is either a value of type a, or
      a list of problems.
How:  I define it once, for any a. I use it for a whole case
      (validateCase), a command (parseCommand), a clue number
      (parseClueId), and the result of a rule (examine, accuse).
Why:  one way of reporting problems means one way of showing them,
      and one mapValid for all of them.

Types
------------------

Objective 4 (algebraic datatypes).
What: the types of the game. Command and Outcome are sums: a value
      is one of several shapes. Suspect, Clue, Case, and GameState
      are records: a value has several named parts. SuspectId and
      ClueId are wrappers, so a clue number cannot be used where a
      suspect name is expected.
How:  each type lists only the shapes that can actually occur.
Why:  the compiler then checks that every command is handled, and
      that a suspect name is never mixed up with a clue number.

> -- A lower-case name, such as "marguerite", typed to accuse.
> newtype SuspectId = SuspectId String
>   deriving (Eq, Ord, Show)
>
> -- A clue's number, starting at 1.
> newtype ClueId = ClueId Int
>   deriving (Eq, Ord, Show)
>
> -- A person who could be the culprit.
> data Suspect = Suspect
>   { suspectId   :: SuspectId  -- what the player types to accuse them
>   , suspectName :: String     -- full name, for display
>   , suspectBio  :: String     -- short description, for display
>   } deriving (Eq, Show)
>
> -- A piece of evidence. It weighs against every suspect in its list.
> data Clue = Clue
>   { clueId     :: ClueId
>   , clueText   :: String
>   , cluePoints :: [SuspectId]
>   } deriving (Eq, Show)
>
> -- The fixed content of the mystery.
> data Case = Case
>   { caseIntro    :: String      -- the opening story
>   , caseSuspects :: [Suspect]
>   , caseClues    :: [Clue]
>   , caseCulprit  :: SuspectId   -- never shown before a win
>   } deriving (Eq, Show)
>
> -- What the player has done so far: the clues pinned to the board.
> data GameState = GameState 
>                    { detName     :: String
>                      , pinnedClues :: TreeBoard ClueId
>                    } deriving (Show)
>
> -- A command the player can type.
> data Command
>   = ListSuspects
>   | Examine ClueId
>   | ShowBoard
>   | Accuse SuspectId
>   | Help
>   deriving (Eq, Show)
>
> -- After a typed line: keep playing, or the case is solved.
> data Outcome
>   = Continue GameState String
>   | Solved String
>   deriving (Show)
>
> -- Either a value, or a list of problems. The list is never empty.
> data Validation a
>   = Invalid [String]
>   | Valid a
>   deriving (Eq, Show)

Two small helpers. idText takes the text out of a SuspectId.
mapValid applies a function to the value inside a Valid and leaves
problems alone.

Objective 5 (folds and maps over a datatype).
What: mapValid, the map for Validation.
How:  it does the case analysis on Validation once, so the code
      that uses it does not repeat that analysis. foldTree in
      Board.lhs does the same job for the tree.
Why:  parseCommand can turn a Valid ClueId into a Valid Command
      with one call, and the problem messages pass through.

> idText               :: SuspectId -> String
> idText (SuspectId s) = s
>
> mapValid                      :: (a -> b) -> Validation a -> Validation b
> mapValid _ (Invalid problems) = Invalid problems
> mapValid f (Valid x)          = Valid (f x)

Checking the case
------------------

The case file is data I wrote by hand, so I check it before the
game starts. Names and ids are compared with capitals ignored, so
lower turns a string into lower case. I wrote it with lookup and
zip from the Prelude, so I do not need another library for it.

Objective 3 (higher-order functions and composition).
What: lower, and later the functions that build the player's text.
How:  lower is map applied to a function that changes one letter.
      duplicates and the checks use filter, any, all, and list
      comprehensions.
Why:  the loop over the characters is written once, inside map.
      Here I only write the part that differs: one character.

> lowerChar   :: Char -> Char
> lowerChar c = case lookup c (zip ['A' .. 'Z'] ['a' .. 'z']) of
>   Just l  -> l
>   Nothing -> c
>
> lower :: String -> String
> lower = map lowerChar

duplicates lists each item that appears more than once, once.

Objective 2 (lists).
What: duplicates, written by recursion on the list.
How:  the first item is a duplicate when it appears again later.
      If it does, I remove every copy from the rest, then go on.
Why:  this is the list recursion from class, and it needs no
      library function.

> duplicates      :: Eq a => [a] -> [a]
> duplicates []   = []
> duplicates (x : xs)
>   | x `elem` xs = x : duplicates (filter (/= x) xs)
>   | otherwise   = duplicates xs

A check looks at a whole case and returns the problems it finds,
or the empty list when the case passes.

> type Check = Case -> [String]
>
> -- Three or four suspects, four to six clues.
> checkCounts   :: Check
> checkCounts c =
>   [ "A case needs three or four suspects, but this one has "
>       ++ show suspects ++ "." | suspects < 3 || suspects > 4 ]
>   ++
>   [ "A case needs four to six clues, but this one has "
>       ++ show clues ++ "." | clues < 4 || clues > 6 ]
>   where
>     suspects = length (caseSuspects c)
>     clues    = length (caseClues c)
>
> -- Ids are not empty, lower case and unique. Names are unique.
> checkSuspects   :: Check
> checkSuspects c =
>   [ "A suspect has an empty id." | any null ids ]
>   ++ [ "The id " ++ i ++ " must be in lower case." | i <- ids, i /= lower i ]
>   ++ [ "Two suspects share the id " ++ i ++ "." | i <- duplicates ids ]
>   ++ [ "Two suspects share the name " ++ n ++ " (ignoring capital letters)."
>      | n <- duplicates names ]
>   where
>     ids   = map (idText . suspectId) (caseSuspects c)
>     names = map (lower . suspectName) (caseSuspects c)
>
> -- Numbered 1, 2, 3, ..., and each points at a real suspect.
> checkClues   :: Check
> checkClues c =
>   [ "The clues must be numbered 1, 2, 3 and so on, in order."
>   | numbers /= [1 .. length (caseClues c)] ]
>   ++ [ "Clue " ++ show n ++ " points at nobody."
>      | Clue (ClueId n) _ [] <- caseClues c ]
>   ++ [ "Clue " ++ show n ++ " points at an unknown suspect, " ++ idText s ++ "."
>      | Clue (ClueId n) _ targets <- caseClues c, s <- targets
>      , s `notElem` known ]
>   where
>     numbers = [ n | Clue (ClueId n) _ _ <- caseClues c ]
>     known   = map suspectId (caseSuspects c)
>
> -- The culprit is one of the suspects.
> checkCulprit   :: Check
> checkCulprit c =
>   [ "The culprit " ++ idText culprit ++ " is not one of the suspects."
>   | culprit `notElem` map suspectId (caseSuspects c) ]
>   where
>     culprit = caseCulprit c
>
> -- No empty text anywhere the player will read.
> checkNoEmptyText   :: Check
> checkNoEmptyText c =
>   [ "The case has no introduction." | null (caseIntro c) ]
>   ++ [ "A suspect has an empty name or bio."
>      | any (\s -> null (suspectName s) || null (suspectBio s))
>            (caseSuspects c) ]
>   ++ [ "A clue has empty text." | any (null . clueText) (caseClues c) ]

Objective 6 (functions as data).
What: allChecks, a list whose items are the checks themselves.
How:  each check is an ordinary function, so I can put them in a
      list. validateCase applies every function in that list to
      the case.
Why:  a new check is one new item in the list. Nothing else
      changes, and I cannot forget a check by accident.

> allChecks :: [Check]
> allChecks =
>   [checkCounts, checkSuspects, checkClues, checkCulprit, checkNoEmptyText]
>
> -- Run every check. Valid when none finds a problem.
> validateCase   :: Case -> Validation Case
> validateCase c = case concatMap (\check -> check c) allChecks of
>   []       -> Valid c
>   problems -> Invalid problems

Reading what the player types (input)
------------------

A handler takes the words after the command word and gives back a
command, or the problems with those words.

> type Handler = [String] -> Validation Command
>
> -- A clue number: a whole number with nothing after it.
> parseClueId   :: String -> Validation ClueId
> parseClueId s = case reads s of
>   [(n, "")] -> Valid (ClueId n)
>   _         -> Invalid ["\"" ++ s ++ "\" is not a clue number."]
>
> -- A command that takes no extra words.
> noArgs        :: Command -> Handler
> noArgs cmd [] = Valid cmd
> noArgs _ _    = Invalid ["That command takes no extra words."]
>
> -- A command that takes exactly one extra word. The first
> -- argument is the usage line, shown when that word is missing
> -- or when there are too many words.
> oneArg           :: String -> (String -> Validation Command) -> Handler
> oneArg _ f [a]   = f a
> oneArg usage _ _ = Invalid ["Usage: " ++ usage]

Objective 6 (functions as data), again.
What: commandTable, a list of pairs. Each pair is a command word
      and the handler for it.
How:  parseCommand looks the first word up in the table with
      lookup.
Why:  a new command is one new line in the table, and the table
      is the one place that says which commands exist.

> commandTable :: [(String, Handler)]
> commandTable =
>   [ ("suspects", noArgs ListSuspects)
>   , ("board",    noArgs ShowBoard)
>   , ("help",     noArgs Help)
>   , ("examine",  oneArg "examine <clue number>"
>                    (\a -> mapValid Examine (parseClueId a)))
>   , ("accuse",   oneArg "accuse <suspect name>"
>                    (\a -> Valid (Accuse (SuspectId (lower a)))))
>   ]
>
> -- A detective's name. Extra spaces are removed; a blank name is a problem.
> validateName :: String -> Validation String
> validateName raw = case unwords (words raw) of
>  ""   -> Invalid ["Please type a name."]
>  name -> Valid name
>
> -- Turn a typed line into a command. Capitals and extra spaces
> -- do not matter. An empty line or an unknown word is an error.
> parseCommand      :: String -> Validation Command
> parseCommand line = case words line of
>   []         -> Invalid ["Please type a command."]
>   (w : rest) -> case lookup (lower w) commandTable of
>     Nothing      -> Invalid ["I do not know the command \"" ++ w ++ "\"."]
>     Just handler -> handler rest

Text for the player
------------------

Every piece of text the player sees is made here, apart from the
rules, so changing a message never changes how the game works.
None of these functions ever say who the culprit is. This is the
other place I use map, from objective 3.

> helpText :: String
> helpText = intercalate "\n"
>   [ "Commands:"
>   , "  suspects           list the suspects"
>   , "  examine <number>   examine a clue and pin it to the board"
>   , "  board              show the clues pinned so far"
>   , "  accuse <name>      accuse a suspect of the crime"
>   , "  help               show this list"
>   ]
>
> renderWelcome   :: Case -> String
> renderWelcome c = intercalate "\n"
>   [ caseIntro c
>   , ""
>   , "Your goal: find the culprit. Examine the clues, then accuse one suspect."
>   , "A wrong accusation costs you nothing, but the case stays open."
>   , ""
>   , helpText
>   ]
>
> renderSuspects   :: Case -> String
> renderSuspects c = intercalate "\n" ("Suspects:" : map line (caseSuspects c))
>   where
>     line s = "  " ++ idText (suspectId s) ++ " - " ++ suspectName s
>              ++ ": " ++ suspectBio s
>
> renderClue                          :: Clue -> String
> renderClue (Clue (ClueId n) text _) = "Clue " ++ show n ++ ": " ++ text

I show the board by asking it which of the case's clues are
pinned (pinned, from the Board class), then looking each one up.
It works the same way for either kind of board.

> renderBoard      :: Case -> GameState -> String
> renderBoard c st = case shown of
>   [] -> "The case board is empty. Examine a clue to pin it."
>   _  -> intercalate "\n" (heading : map renderClue shown)
>   where
>     ids     = pinned (map clueId (caseClues c)) (pinnedClues st)
>     shown   = [ clue | i <- ids, clue <- caseClues c, clueId clue == i ]
>     heading = "Case board: " ++ show (length shown) ++ " of "
>               ++ show (length (caseClues c)) ++ " clues pinned."
>
> -- Problem lines followed by a hint.
> renderProblems          :: [String] -> String
> renderProblems problems =
>   intercalate "\n" (problems ++ ["Type help to see the commands."])
>
> msgNoSuchClue              :: Case -> ClueId -> String
> msgNoSuchClue c (ClueId n) =
>   "There is no clue " ++ show n ++ ". The clues are numbered 1 to "
>   ++ show (length (caseClues c)) ++ "."
>
> msgAlreadyPinned            :: ClueId -> String
> msgAlreadyPinned (ClueId n) = "Clue " ++ show n ++ " is already on the board."
>
> -- The full name, or the typed id when there is no such suspect.
> nameOf     :: Case -> SuspectId -> String
> nameOf c s = case findSuspect c s of
>   Just suspect -> suspectName suspect
>   Nothing      -> idText s
>
> msgNoSuchSuspect     :: Case -> SuspectId -> String
> msgNoSuchSuspect c s =
>   "There is no suspect called " ++ idText s ++ ". The suspects are: "
>   ++ intercalate ", " (map (idText . suspectId) (caseSuspects c)) ++ "."
>
> msgWrongAccusation     :: Case -> SuspectId -> String
> msgWrongAccusation c s =
>   "The evidence does not support accusing " ++ nameOf c s
>   ++ ". The case stays open - keep investigating."
>
> msgWin :: Case -> String -> SuspectId -> String
> msgWin c name s =
>  "Case closed! " ++ nameOf c s ++ " is the culprit. Well done, detective " ++ name ++ "."

The rules
------------------

> -- A new game for the named detective: nothing pinned yet.
> startGame :: String -> GameState
> startGame name = GameState 
>                   { detName = name 
>                     , pinnedClues = empty }
>
> findClue     :: Case -> ClueId -> Maybe Clue
> findClue c i = case filter (\clue -> clueId clue == i) (caseClues c) of
>   (clue : _) -> Just clue
>   []         -> Nothing
>
> findSuspect     :: Case -> SuspectId -> Maybe Suspect
> findSuspect c s = case filter (\x -> suspectId x == s) (caseSuspects c) of
>   (suspect : _) -> Just suspect
>   []            -> Nothing

Examining a clue pins it to the board and returns the clue, or
says why it cannot be done. I never change the old state. I
return a new one.

> examine        :: Case -> GameState -> ClueId -> Validation (GameState, Clue)
> examine c st i = case findClue c i of
>   Nothing -> Invalid [msgNoSuchClue c i]
>   Just clue
>     | member i (pinnedClues st) -> Invalid [msgAlreadyPinned i]
>     | otherwise -> Valid (st { pinnedClues = pin i (pinnedClues st) }, clue)

An accusation is Valid True when the suspect is the culprit,
Valid False for any other suspect, and Invalid when there is no
such suspect.

> accuse     :: Case -> SuspectId -> Validation Bool
> accuse c s = case findSuspect c s of
>   Nothing -> Invalid [msgNoSuchSuspect c s]
>   Just _  -> Valid (s == caseCulprit c)

applyCommand is the center: one command in, one outcome out.
respond is one whole turn: a typed line in, an outcome out. The
game ends only when Solved comes back, and that happens only for
the culprit.

> applyCommand                   :: Case -> GameState -> Command -> Outcome
> applyCommand c st ListSuspects = Continue st (renderSuspects c)
> applyCommand c st ShowBoard    = Continue st (renderBoard c st)
> applyCommand _ st Help         = Continue st helpText
> applyCommand c st (Examine i)  = case examine c st i of
>   Invalid problems  -> Continue st (renderProblems problems)
>   Valid (st', clue) ->
>     Continue st' ("You pin it to the board.\n" ++ renderClue clue)
> applyCommand c st (Accuse s)   = case accuse c s of
>   Invalid problems -> Continue st (renderProblems problems)
>   Valid True       -> Solved (msgWin c (detName st) s)
>   Valid False      -> Continue st (msgWrongAccusation c s)
>
> respond           :: Case -> GameState -> String -> Outcome
> respond c st line = case parseCommand line of
>   Invalid problems -> Continue st (renderProblems problems)
>   Valid cmd        -> applyCommand c st cmd
