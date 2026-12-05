Dustin Garland / dgarland / Main file
------------------
This is the program's terminal interface: it is the only file that
reads keyboard input and prints output. Game.respond in Game.lhs
decides how the game state changes, while this file passes text between
the player and pure game logic.

> {-# OPTIONS_GHC -Wall -Werror #-}         -- warnings are errors
> module Main (main) where                  -- the program's entry point
>
> import Cases (allCases)                   -- the list of scenarios
> import Game
>   ( Case (..), Difficulty, Outcome (..), Validation (..), GameState (..)
>   , startGame, renderWelcome, respond, validateCase, validateName )
>
> import System.IO (hFlush, isEOF, stdout)  -- input and output helpers
> import System.Exit (exitFailure)          -- stop with a failure code

The first problem was handling input from the user. The program has 
to show a prompt before the player types, and it has to notice when 
the input ends (Ctrl-D). I searched for functions on handling input 
and buffers, "Haskell handle input buffering prompt end of input base 
library", and found the System.IO module in the base library. It says 
that isEOF works only on stdin, and that a buffer is flushed when a 
hFlush is issued: https://hackage-content-origin.haskell.org/package/base-4.9.0.0/docs/System-IO.html
This is why I use hFlush stdout after each prompt, and isEOF before 
each read.

The second problem was ending the program when the case file is
broken. The program should stop and report a failure, not keep
running. I searched for ways to stop a Haskell program with a failure
code, and found the System.Exit module in the base library. The source 
defines exitFailure as exitWith (ExitFailure 1):
https://hackage.haskell.org/package/base-4.8.1.0/src/System/Exit.hs
That is why main calls exitFailure when validateCase reports problems.

Objective 10 (IO).
I write readLineOrEnd, getName, runGame, chooseOption, play and main.
These are the only functions here with type IO. runGame shows a
prompt, reads one line, gives that line to respond, prints the text
that comes back, and calls itself with the new state. It stops when
the case is solved, lost, closed, or the input ends. I keep the loop
this small so that I can test nearly all of the game without a
terminal. The state is not stored anywhere. Each turn passes the new
state on.

> -- Read one line, or Nothing when the input has ended (Ctrl-D).
> readLineOrEnd :: IO (Maybe String)
> readLineOrEnd = do
>   done <- isEOF                                       -- has the input ended?
>   if done then return Nothing else fmap Just getLine  -- no more input, or the next line

Choosing from a numbered list is new for this version. I show each
option with a number, then read a number back. If the number is not
on the list, I ask again. Only the typed text decides the choice.

I use a pattern guard in the case alternative below. The variable n
is bound by `[(n, "")] <- reads w`, and the guards after it use n. I
searched "GHC user guide pattern guards case alternatives", and found
the GHC guide on syntactic extensions, which states that bindings from 
a pattern guard scope over the remaining guards and the right-hand
side: https://downloads.haskell.org/ghc/7.0.1/docs/html/users_guide/syntax-extns.html

reads returns a list of possible parses, each one a value and the
text left over. The pattern [(n, "")] only matches a parse that uses
the whole word, so "3x" and "x" are rejected. I searched "Haskell
Prelude reads function documentation", and found the Text.Read module
of the base library, which describes this:
https://hackage.haskell.org/package/base-4.10.0.0/docs/Text-Read.html

> -- Show a numbered list and read a choice. Repeats until the number is valid.
> -- Gives Nothing if the input ends first.
> chooseOption                 :: String -> [(String, a)] -> IO (Maybe a)
> chooseOption heading options = do
>   putStrLn heading                                -- Show the heading for the list of options
>   mapM_ showOption (zip [1 :: Int ..] options)    -- Show each option with a number
>   putStr "Choose a number: "                      -- Prompt for a choice
>   hFlush stdout                                   -- Flush the output
>   input <- readLineOrEnd                          -- Read line or detect end of input
>   case input of                                   -- Validate the input
>     Nothing  -> return Nothing                    -- input ended
>     Just raw -> case words raw of
>       [w] | [(n, "")] <- reads w, n >= 1, n <= length options ->             -- Valid number chosen
>               return (Just (snd (options !! (n - 1))))
>       _ -> do
>         putStrLn "Please type one of the numbers shown."                     -- not a valid choice
>         chooseOption heading options
>   where
>     showOption (n, (label, _)) = putStrLn ("  " ++ show n ++ ". " ++ label)  -- one numbered line

Asking for the detective's name is unchanged from the last version. It
repeats until the name is usable.

> -- Ask for the detective's name, repeating until a usable one is typed.
> -- Gives Nothing if the input ends first.
> getName :: IO (Maybe String)
> getName = do
>   putStr "What is your name, detective? "  -- the prompt
>   hFlush stdout                            -- show the prompt before reading
>   input <- readLineOrEnd
>   case input of
>     Nothing  -> return Nothing             -- input ended
>     Just raw -> case validateName raw of
>       Invalid problems -> do
>         mapM_ putStrLn problems            -- say what is wrong
>         getName                            -- ask again
>       Valid name -> return (Just name)     -- a usable name

runGame now also handles the Lost and Unsolved outcomes. Both end the
game, so each prints its text and stops.

> -- One turn after another until the case is solved, lost, closed, or the input ends.
> runGame :: Case -> GameState -> IO ()
> runGame c st = do
>   putStr "> "                                -- the turn prompt
>   hFlush stdout                              -- show the prompt before reading
>   input <- readLineOrEnd
>   case input of
>     Nothing   -> goodbye (detName st)        -- input ended
>     Just line -> case respond c st line of
>       Solved text       -> putStrLn text     -- Case solved, print the text
>       Lost text         -> putStrLn text     -- Case lost, print the text
>       Unsolved text     -> putStrLn text     -- Case unsolved, print the text
>       Continue st' text -> do                -- Game continues, update state and print text
>         putStrLn text
>         putStrLn ""
>         runGame c st'

> goodbye :: String -> IO ()  -- says goodbye to the named detective
> goodbye name = putStrLn ("\nGoodbye, detective " ++ name ++ ". The case remains open.")

The difficulty menu lists every level in order. I use the derived Enum
and Bounded instances, so [minBound .. maxBound] gives Easy, Normal and
Hard without my writing the list out. The citation for the derived instances is in Game.lhs.

> -- Set up one game for the chosen case and difficulty, then play it.
> play :: Case -> Difficulty -> IO ()
> play c d = do
>   putStrLn (renderWelcome c d)
>   putStrLn ""
>   mName <- getName
>   case mName of
>     Nothing -> putStrLn "\nGoodbye, detective. The case remains open."  -- no name given
>     Just name -> do
>       putStrLn ("Welcome, detective " ++ name ++ ".")
>       putStrLn ""
>       runGame c (startGame name d)

main checks every case first. If any of them is broken, it lists the
problems and stops with a failure code, so a broken case is never
played. Otherwise the player picks a case, then a difficulty, and the
game starts.

> -- Check every case first. If any is broken, list the problems and stop.
> -- Otherwise let the player choose a case and a difficulty.
> main :: IO ()
> main = do
>   let problems = [ caseTitle c ++ ": " ++ p           -- title, then the problem
>                  | c <- allCases, Invalid ps <- [validateCase c], p <- ps ]
>   if not (null problems)                              -- any broken case?
>     then do
>       putStrLn "The case file has problems:"
>       mapM_ putStrLn problems
>       exitFailure                                     -- stop with a failure code
>     else do
>       mCase <- chooseOption "Choose a case:" [ (caseTitle c, c) | c <- allCases ]
>       case mCase of
>         Nothing -> putStrLn "\nGoodbye, detective. The case remains open."      -- no case chosen
>         Just c  -> do
>           mDiff <- chooseOption "Choose a difficulty:"
>                      [ (show d, d) | d <- [minBound .. maxBound] ]
>           case mDiff of
>             Nothing -> putStrLn "\nGoodbye, detective. The case remains open."  -- no difficulty chosen
>             Just d  -> play c d