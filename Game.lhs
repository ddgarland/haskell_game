Dustin Garland / dgarland / Game file
------------------
This file is the part of the game that knows the case and decides
what happens. It has the types, the checks on a case, the reading of
typed commands, the text shown to the player, and the rules. I do not
print or read anything in here. Main.lhs handles that.

> {-# OPTIONS_GHC -Wall -Werror #-}  -- warnings are errors
> module Game where                  -- exports everything in this file
>
> import Board (TreeBoard, empty, member, pin, pinned)  -- the pinned-clue operations
> import Data.List (intercalate)     -- Joins lines with separators

Objective 1 (pure functions and side effects).
Every function here only computes a result from its arguments. I do
not change the game state in place. A rule takes the old state and
returns a new one, so I can test it by calling it, with no terminal.
Only Main.lhs talks to the player.

Objective 9 (polymorphism).
Validation a is one type. It is either a value of type a or a list
of problems. I define it once, for any a, and use it for a whole
case, a command, a clue number, and the result of a rule. Problems
get reported one way, so I only have to show them one way.

Types
------------------
Objective 4 (algebraic datatypes).
Command, Outcome, Difficulty, and Solvability are sums, so a value
is one of the shapes listed for that type. Suspect, Clue, Case, and
GameState are records, so a value has named parts. SuspectId and
ClueId each wrap one value, so a clue number cannot go where a
suspect name belongs. With the shapes written down, the compiler
checks that every command is handled.

> -- A lower-case name the player types to accuse someone, like "marguerite".
> newtype SuspectId = SuspectId String  -- wraps the typed name
>   deriving (Eq, Ord, Show)
>
> -- A clue's number, starting at 1.
> newtype ClueId = ClueId Int  -- wraps the clue number
>   deriving (Eq, Ord, Show)
>
> -- A person who could be the culprit.
> data Suspect = Suspect  -- one person in the case
>   { suspectId   :: SuspectId    -- the name the player types to accuse them
>   , suspectName :: String       -- full name, shown to the player
>   , suspectBio  :: String       -- short description, shown to the player
>   } deriving (Eq, Show)
>
> -- A piece of evidence. It points at every suspect in its list.
> data Clue = Clue  -- one piece of evidence
>   { clueId     :: ClueId       -- the number of the clue
>   , clueText   :: String       -- the text of the clue
>   , cluePoints :: [SuspectId]    -- the suspects this clue points to
>   } deriving (Eq, Show)
>
> -- Whether the clues are enough to name the culprit.
> -- checkSolvability uses guards for this.
> data Solvability = Solvable | Unsolvable  -- the clues either name the culprit or tie
>   deriving (Eq, Show)

Each mystery is represented by a complete Case, with every field
supplied. GHC warns when record fields are omitted (-Wmissing-fields);
because warnings are errors (-Werror), an incomplete Case fails to
compile. I learned this from GHC error GHC-20125:
https://errors.haskell.org/messages/GHC-20125/index.html

> data Case = Case  -- one mystery
>   { caseTitle       :: String       -- the title of the case
>   , caseRole        :: String       -- the role, like "culprit" or "thief"
>   , caseSolvability :: Solvability  -- whether the clues alone can name the culprit
>   , caseIntro       :: String       -- introduction text for the case
>   , caseSuspects    :: [Suspect]    -- list of suspects in the case
>   , caseClues       :: [Clue]       -- list of clues in the case
>   , caseCulprit     :: SuspectId    -- the culprit's ID, hidden until a win or a close
>   } deriving (Eq, Show)
>
> -- What the player has done so far.
> data GameState = GameState  -- the progress of one game
>   { detName     :: String        -- the detective's name
>   , detDiff     :: Difficulty    -- the chosen difficulty level
>   , strikes     :: Int           -- wrong accusations so far made by the player
>   , pinnedClues :: TreeBoard ClueId  -- clues pinned to the board
>   } deriving (Show)

How hard the case is. This sets how many wrong accusations are
allowed. I derived Bounded and Enum from the base library, GHC.Enum.
https://hackage-content-origin.haskell.org/package/base-4.16.1.0/docs/src/GHC-Enum.html
minBound is the first value and maxBound is the last, so the menu
can use [minBound .. maxBound].

> data Difficulty = Easy | Normal | Hard  -- the three levels
>   deriving (Eq, Show, Enum, Bounded)
>
> -- A command the player can type.
> data Command          -- every action the player can take
>   = ListSuspects      -- list the suspects
>   | Examine ClueId    -- pin a clue to the board
>   | ShowBoard         -- show the pinned clues
>   | Accuse SuspectId  -- accuse a suspect
>   | Close             -- close the file
>   | Help              -- show the commands
>   deriving (Eq, Show)
>
> -- What comes back from a typed line: keep playing, or the case is
> -- solved, lost, or closed with no solution.
> data Outcome  -- the result of one line of input
>   = Continue GameState String  -- keep playing, with the new state and text
>   | Solved String              -- the case is won
>   | Lost String                -- the case is lost
>   | Unsolved String            -- the case is closed unsolved
>   deriving (Show)
>
> -- Either a value, or a list of problems. That list is never empty.
> data Validation a  -- a value, or the problems with it
>   = Invalid [String]  -- the problems found
>   | Valid a           -- the value, when it passes
>   deriving (Eq, Show)

Two small helpers. idText takes the text out of a SuspectId.
mapValid applies a function to the value inside a Valid and leaves
an Invalid alone.

> idText               :: SuspectId -> String
> idText (SuspectId s) = s  -- the typed name inside
>
> mapValid                      :: (a -> b) -> Validation a -> Validation b
> mapValid _ (Invalid problems) = Invalid problems  -- problems pass through unchanged
> mapValid f (Valid x)          = Valid (f x)       -- transform the value

Checking the case
------------------

> lowerChar   :: Char -> Char
> lowerChar c = case lookup c (zip ['A' .. 'Z'] ['a' .. 'z']) of  -- find the lower-case letter
>   Just l  -> l  -- a capital letter, made lower case
>   Nothing -> c  -- not a capital, unchanged
>
> lower :: String -> String
> lower = map lowerChar  -- lower-case every letter

> -- If items show up more than once, only list it once
> duplicates      :: Eq a => [a] -> [a]
> duplicates []   = []  -- nothing to find
> duplicates (x : xs)
>   | x `elem` xs = x : duplicates (filter (/= x) xs)  -- list it once, drop the rest
>   | otherwise   = duplicates xs                      -- not repeated, keep looking

A check looks at one whole case and returns the problems it finds.
The list is empty when the case passes.

> type Check = Case -> [String]  -- a check returns its problems
>
> -- Three to six suspects, and four to eight clues.
> -- The biggest scenario needs six suspects and eight clues, so
> -- that is as high as the counts go.
> checkCounts   :: Check
> checkCounts c =
>   [ "A case needs three to six suspects, but this one has "
>       ++ show suspects ++ "." | suspects < 3 || suspects > 6 ]
>   ++
>   [ "A case needs four to eight clues, but this one has "
>       ++ show clues ++ "." | clues < 4 || clues > 8 ]
>   where
>     suspects = length (caseSuspects c)  -- how many suspects
>     clues    = length (caseClues c)     -- how many clues
>
> -- An id cannot be empty, it has to be lower case, and it has to be
> -- unique. Names also have to be unique.
> checkSuspects   :: Check
> checkSuspects c =
>   [ "A suspect has an empty id." | any null ids ]
>   ++ [ "The id " ++ i ++ " must be in lower case." | i <- ids, i /= lower i ]
>   ++ [ "Two suspects share the id " ++ i ++ "." | i <- duplicates ids ]
>   ++ [ "Two suspects share the name " ++ n ++ " (ignoring capital letters)."
>      | n <- duplicates names ]
>   where
>     ids   = map (idText . suspectId) (caseSuspects c)   -- every suspect id
>     names = map (lower . suspectName) (caseSuspects c)  -- every name, lower case
>
> -- Numbered 1, 2, 3, and so on, and each one points at a real suspect.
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
>     numbers = [ n | Clue (ClueId n) _ _ <- caseClues c ]  -- the clue numbers in order
>     known   = map suspectId (caseSuspects c)              -- the real suspects
>
> -- The culprit has to be one of the suspects.
> checkCulprit   :: Check
> checkCulprit c =
>   [ "The culprit " ++ idText culprit ++ " is not one of the suspects."
>   | culprit `notElem` map suspectId (caseSuspects c) ]
>   where
>     culprit = caseCulprit c  -- the hidden answer
>
> -- No empty text in anything the player is going to read.
> checkNoEmptyText   :: Check
> checkNoEmptyText c =
>   [ "The case has no introduction." | null (caseIntro c) ]
>   ++ [ "A suspect has an empty name or bio."
>      | any (\s -> null (suspectName s) || null (suspectBio s))
>            (caseSuspects c) ]
>   ++ [ "A clue has empty text." | any (null . clueText) (caseClues c) ]

Guards were covered briefly in the course, so I researched how they
work in this context. Haskell 2010, section 3.17.2, describes guards
on case alternatives: http://haskell.org/onlinereport/exps.html#sect3.17.2

When a guard fails, matching continues with the next alternative. In
this case, a failed guard for a solvable case reaches `_ -> []`.

> -- A solvable case has one suspect with the most clue points, and
> -- that suspect is the culprit. An unsolvable case has a tie for
> -- the top, and the culprit is in that tie.
> checkSolvability   :: Check
> checkSolvability c =
>   case caseSolvability c of
>     Solvable
>       | top /= [culprit] ->                         -- guard: top suspects must be the culprit alone
>           [ "The clues must single out the culprit alone, but the top suspects are "
>               ++ intercalate ", " (map idText top) ++ "." ]
>     Unsolvable
>       | length top < 2 || culprit `notElem` top ->  -- guard: a tie that includes the culprit
>           [ "An unsolvable case needs a tie at the top that includes the culprit." ]
>     _ -> []                                         -- catch-all for any other case
>   where
>     culprit = caseCulprit c                         -- the hidden answer
>     points  = [ (suspectId s, length [ cl | cl <- caseClues c, suspectId s `elem` cluePoints cl ])
>               | s <- caseSuspects c ]               -- list of suspects with their clue points
>     best    = maximum (0 : map snd points)          -- the highest clue count
>     top     = [ s | (s, n) <- points, n == best ]   -- list of suspects with the highest clue points

Objective 6 (functions as data).
allChecks is a list of the check functions themselves. Each check
is an ordinary function, so validateCase can apply every one of
them. A new check is one new item in the list.

> allChecks :: [Check]  -- every check that runs on a case
> allChecks =
>   [ checkCounts, checkSuspects, checkClues, checkCulprit
>   , checkNoEmptyText, checkSolvability ]
>
> -- Run every check. The case is Valid when no problems are found
> validateCase   :: Case -> Validation Case
> validateCase c = case concatMap (\check -> check c) allChecks of  -- collect all problems
>   []       -> Valid c                                             -- no problems, the case passes
>   problems -> Invalid problems                                    -- report every problem found

Reading what the player types
------------------
A handler parses the words that follow a command word. It returns a
command if they are valid, or a list of problems if not.

> type Handler = [String] -> Validation Command  -- reads the words after a command
>
> -- A clue number is a whole number with nothing after it.
> parseClueId   :: String -> Validation ClueId
> parseClueId s = case reads s of                                   -- try to read a number
>   [(n, "")] -> Valid (ClueId n)                                   -- the whole word was a number
>   _         -> Invalid ["\"" ++ s ++ "\" is not a clue number."]  -- not a number
>
> -- A command that does not take any extra words.
> noArgs        :: Command -> Handler
> noArgs cmd [] = Valid cmd                                       -- no extra words, as expected
> noArgs _ _    = Invalid ["That command takes no extra words."]  -- extra words typed
>
> -- A command that takes exactly one extra word (the argument).
> oneArg           :: String -> (String -> Validation Command) -> Handler
> oneArg _ f [a]   = f a                                          -- exactly one word, as expected
> oneArg usage _ _ = Invalid ["Usage: " ++ usage]                 -- wrong number of words
>
> commandTable :: [(String, Handler)]  -- the command words and their handlers
> commandTable =
>   [ ("suspects", noArgs ListSuspects)
>   , ("board",    noArgs ShowBoard)
>   , ("help",     noArgs Help)
>   , ("close",    noArgs Close)
>   , ("examine",  oneArg "examine <clue number>"
>                    (\a -> mapValid Examine (parseClueId a)))
>   , ("accuse",   oneArg "accuse <suspect name>"
>                    (\a -> Valid (Accuse (SuspectId (lower a)))))
>   ]
>
> -- A detective's name, with extra spaces removed. A blank name is invalid.
> validateName :: String -> Validation String
> validateName raw = case unwords (words raw) of  -- remove extra spaces
>  "" -> Invalid ["Please type a name."]          -- nothing typed
>  name -> Valid name                             -- a usable name
>
> -- Turn a typed line into a command. Capitals and extra spaces do
> -- not matter. An empty line, or a word I do not know, is an error.
> parseCommand      :: String -> Validation Command
> parseCommand line = case words line of
>   []         -> Invalid ["Please type a command."]                          -- empty line
>   (w : rest) -> case lookup (lower w) commandTable of                       -- find the command word
>     Nothing      -> Invalid ["I do not know the command \"" ++ w ++ "\"."]  -- unknown word
>     Just handler -> handler rest                                            -- let the handler check the rest

Text for the player
------------------
The text shown to the player is defined here, separately from the
game rules.

> helpText :: String  -- the list of commands
> helpText = intercalate "\n"
>   [ "Commands:"
>   , "  suspects           list the suspects"
>   , "  examine <number>   examine a clue and pin it to the board"
>   , "  board              show the clues pinned so far"
>   , "  accuse <name>      accuse a suspect of the crime"
>   , "  close              close an unsolvable case, unsolved"
>   , "  help               show this list"
>   ]
>
> -- The opening screen shows the title, the story, the goal, and the
> -- rule(s) for this difficulty.
> renderWelcome         :: Case -> Difficulty -> String
> renderWelcome c d = intercalate "\n"
>   [ caseTitle c
>   , ""
>   , caseIntro c
>   , ""
>   , "Your goal: find the " ++ caseRole c ++ ". Examine the clues, then accuse one suspect."
>   , "Some cases cannot be solved. If the evidence is unclear about the culprit after"
>   , "examining all clues type close."
>   , rules         -- show the rules for this difficulty
>   , ""
>   , helpText      -- show the help text
>   ]
>   where
>     rules = case strikeLimit d of
>       Nothing -> "Wrong accusations cost you nothing, but the case stays open."  -- no limit
>       Just n  -> "You have " ++ show n ++ " wrong accusations. Use them all and the case goes cold."  -- a limit
>
> -- The list of suspects, with their ids, names, and bios.
> renderSuspects   :: Case -> String
> renderSuspects c = intercalate "\n" ("Suspects:" : map line (caseSuspects c))
>   where
>     line s = "  " ++ idText (suspectId s) ++ " - " ++ suspectName s  -- one suspect's line
>              ++ ": " ++ suspectBio s
>
> -- A single clue, with its id and text.
> renderClue                          :: Clue -> String
> renderClue (Clue (ClueId n) text _) = "Clue " ++ show n ++ ": " ++ text  -- number, then text
>
> -- The clues that are pinned. I ask the board which of this case's
> -- clues are on it, and then I show those.
> renderBoard      :: Case -> GameState -> String
> renderBoard c st = case shown of
>   [] -> "The case board is empty. Examine a clue to pin it."              -- nothing pinned yet
>   _  -> intercalate "\n" (heading : map renderClue shown)                 -- heading, then each clue
>   where
>     ids     = pinned (map clueId (caseClues c)) (pinnedClues st)          -- the pinned clue ids
>     shown   = [ clue | i <- ids, clue <- caseClues c, clueId clue == i ]  -- the matching clues
>     heading = "Case board: " ++ show (length shown) ++ " of "
>               ++ show (length (caseClues c)) ++ " clues pinned."
>
> -- The problems encountered by the player, with a reminder about the help command.
> renderProblems          :: [String] -> String
> renderProblems problems =
>   intercalate "\n" (problems ++ ["Type help to see the commands."])
>
> -- Messages about clues and suspects that do not exist or are already pinned.
> msgNoSuchClue              :: Case -> ClueId -> String
> msgNoSuchClue c (ClueId n) =
>   "There is no clue " ++ show n ++ ". The clues are numbered 1 to "
>   ++ show (length (caseClues c)) ++ "."
>
> -- The message for when a clue is already pinned.
> msgAlreadyPinned            :: ClueId -> String
> msgAlreadyPinned (ClueId n) = "Clue " ++ show n ++ " is already on the board."
>
> -- The full name of a suspect, or the id they typed when there is no such suspect.
> nameOf     :: Case -> SuspectId -> String
> nameOf c s = case findSuspect c s of
>   Just suspect -> suspectName suspect  -- the full name
>   Nothing      -> idText s             -- fall back to the typed id
>
> msgNoSuchSuspect     :: Case -> SuspectId -> String
> msgNoSuchSuspect c s =
>   "There is no suspect called " ++ idText s ++ ". The suspects are: "
>   ++ intercalate ", " (map (idText . suspectId) (caseSuspects c)) ++ "."

> -- A wrong accusation leaves the case open and 
> -- indicates how many wrong accusations are left.
> msgWrongAccusation               :: Case -> SuspectId -> Maybe Int -> String
> msgWrongAccusation c s remaining =
>   "The evidence does not support accusing " ++ nameOf c s
>   ++ ". The case stays open - keep investigating."
>   ++ maybe "" (\n -> " Wrong accusations left: " ++ show n ++ ".") remaining  -- only when a limit exists
>
> -- When there are no wrong accusations left, the culprit stays unnamed.
> msgLost     :: Case -> SuspectId -> String
> msgLost c s =
>   "You accused " ++ nameOf c s ++ " and have no wrong accusations left. The case goes cold."
>
> -- The win text. It names the detective and the role of the culprit.
> msgWin :: Case -> String -> SuspectId -> String
> msgWin c name s =
>   "Case closed! " ++ nameOf c s ++ " is the " ++ caseRole c
>   ++ ". Well done, detective " ++ name ++ "."
>
> -- Closing an unsolvable case. This message reveals the culprit.
> msgUnsolved :: Case -> String
> msgUnsolved c =
>   "You close the file unsolved. The evidence never singled out one person. "
>   ++ "Later the truth came out: " ++ nameOf c (caseCulprit c)
>   ++ " was the " ++ caseRole c ++ "."

The rules
------------------
These functions determine what happens next based on the case and
current state. They return the result without printing anything.

> -- How many wrong accusations are allowed. Nothing means no limit.
> strikeLimit :: Difficulty -> Maybe Int
> strikeLimit Easy   = Nothing  -- no limit
> strikeLimit Normal = Just 3   -- three strikes
> strikeLimit Hard   = Just 2   -- two strikes
>
> -- A new game for this detective, on the difficulty they picked.
> startGame :: String -> Difficulty -> GameState
> startGame name d = GameState
>   { detName = name, detDiff = d, strikes = 0, pinnedClues = empty }  -- nothing pinned yet
>
> findClue     :: Case -> ClueId -> Maybe Clue
> findClue c i = case filter (\clue -> clueId clue == i) (caseClues c) of
>   (clue : _) -> Just clue     -- Return the first matching clue, if any.
>   []         -> Nothing       -- no clue with that number
>
> findSuspect     :: Case -> SuspectId -> Maybe Suspect
> findSuspect c s = case filter (\x -> suspectId x == s) (caseSuspects c) of
>   (suspect : _) -> Just suspect  -- Return the first matching suspect, if any.
>   []            -> Nothing       -- no suspect with that id
>
> -- Looking at a clue pins it to the board. I return the new state
> -- and the clue, or I say why that clue cannot be pinned.
> examine        :: Case -> GameState -> ClueId -> Validation (GameState, Clue)
> examine c st i = case findClue c i of
>   Nothing -> Invalid [msgNoSuchClue c i]  -- no such clue
>   Just clue
>     | member i (pinnedClues st) -> Invalid [msgAlreadyPinned i]               -- Clue is already pinned.
>     | otherwise -> Valid (st { pinnedClues = pin i (pinnedClues st) }, clue)  -- Pin the clue and return the new state.
>
> -- Valid True means this suspect is the culprit. Valid False means
> -- it is somebody else. Invalid means there is no such suspect.
> accuse     :: Case -> SuspectId -> Validation Bool
> accuse c s = case findSuspect c s of
>   Nothing -> Invalid [msgNoSuchSuspect c s]   -- no such suspect
>   Just _  -> Valid (s == caseCulprit c)       -- True only for the culprit
>
> applyCommand                   :: Case -> GameState -> Command -> Outcome
> applyCommand c st ListSuspects = Continue st (renderSuspects c)     -- show the suspects
> applyCommand c st ShowBoard    = Continue st (renderBoard c st)     -- show the board
> applyCommand _ st Help         = Continue st helpText               -- show the commands
> applyCommand c st (Examine i)  = case examine c st i of
>   Invalid problems  -> Continue st (renderProblems problems)        -- report the problem
>   Valid (st', clue) ->
>     Continue st' ("You pin it to the board.\n" ++ renderClue clue)  -- pinned
> applyCommand c st (Accuse s) = case accuse c s of
>   Invalid problems -> Continue st (renderProblems problems)         -- no such suspect
>
>   -- The guard only lets a win through when the case is Solvable.
>   -- A right accusation on an Unsolvable case falls through to
>   -- wrongAccusation.
>   Valid True | caseSolvability c == Solvable -> Solved (msgWin c (detName st) s)                   -- the win
>   Valid _          -> wrongAccusation c st s                                                       -- wrong suspect, or unsolvable case
> applyCommand c st Close = case caseSolvability c of
>   Solvable   -> Continue st "This case can be solved. Keep investigating, then accuse a suspect."  -- not allowed yet
>   Unsolvable -> Unsolved (msgUnsolved c)                                                           -- close the file
>
> -- A wrong accusation uses up a strike. The last strike loses the case.
> wrongAccusation :: Case -> GameState -> SuspectId -> Outcome
> wrongAccusation c st s =
>
>   -- First check whether the new strike count reaches the limit.
>   -- Otherwise, the default alternative handles the accusation.
>   case strikeLimit (detDiff st) of
>     Just limit | strikes' >= limit -> Lost (msgLost c s)  -- out of strikes
>     _ -> Continue st' (msgWrongAccusation c s remaining)  -- still playing
>   where
>     strikes'  = strikes st + 1                                                -- one more strike
>     st'       = st { strikes = strikes' }                                     -- the new state
>     remaining = fmap (\limit -> limit - strikes') (strikeLimit (detDiff st))  -- strikes left
>
> -- Respond to a line of input by parsing it and applying the resulting command.
> respond           :: Case -> GameState -> String -> Outcome
> respond c st line = case parseCommand line of
>   Invalid problems -> Continue st (renderProblems problems)   -- not a valid command
>   Valid cmd        -> applyCommand c st cmd                   -- run the command