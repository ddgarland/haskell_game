Dustin Garland / dgarland / Main file
------------------

> {-# OPTIONS_GHC -Wall -Werror #-}
> module Main (main) where
>
> import CaseFile (theCase)
> import Game
>   ( Case, GameState, Outcome (..), Validation (..)
>   , startGame, renderWelcome, respond, validateCase
>   , validateName )
> -- System.IO is not in the course slides. I use it for Week 6
> -- (IO). isEOF tells me the input has ended, and hFlush makes
> -- the prompt appear before the program waits for a line.
> -- Cited in the report.
> import System.IO (hFlush, isEOF, stdout)
> -- System.Exit is not in the course slides. I use it for Week 6
> -- (IO). It ends the program with a failure code when the case
> -- file is broken. Cited in the report.
> import System.Exit (exitFailure)

This is the only file that reads from the keyboard or prints to
the screen. Everything it needs to decide is decided by respond
in Game.lhs. This file only moves text in and out, then repeats.

Objective 10 (IO).
What: readLineOrEnd, getName, runGame, and main. These are the only
      functions here with type IO.
How:  runGame shows a prompt, reads one line, gives that line to
      respond, prints the text that comes back, and calls itself
      with the new state. It stops when the case is solved or the
      input ends.
Why:  keeping the loop this small means I can test nearly all of
      the game with no terminal. The state is not stored
      anywhere. Each turn passes the new state on, which is how a
      loop works without variables that change.

> -- Read one line, or Nothing when the input has ended (Ctrl-D).
> readLineOrEnd :: IO (Maybe String)
> readLineOrEnd = do
>   done <- isEOF
>   if done then return Nothing else fmap Just getLine
>
> -- Ask for the detective's name, repeating until a usable one is typed.
> -- Gives Nothing if the input ends first.
> getName       :: IO (Maybe String)
> getName       = do
>   putStr "What is your name, detective? "
>   hFlush stdout
>   input <- readLineOrEnd
>   case input of
>     Nothing  -> return Nothing
>     Just raw -> case validateName raw of
>       Invalid problems -> do
>         mapM_ putStrLn problems
>         getName
>       Valid name -> return (Just name)
>
> -- One turn after another until the case is solved or the input ends.
> runGame       :: Case -> GameState -> IO ()
> runGame c st  = do
>   putStr "> "
>   hFlush stdout
>   input <- readLineOrEnd
>   case input of
>     Nothing   -> putStrLn "\nGoodbye, detective. The case remains open."
>     Just line -> case respond c st line of
>       Solved text         -> putStrLn text
>       Continue st' text   -> do
>         putStrLn text
>         putStrLn ""
>         runGame c st'

main checks the case file first. If it has problems, I list them
all and stop with a failure code, so a broken case is never played.

> main :: IO ()
> main = case validateCase theCase of
>   Invalid problems -> do
>     putStrLn "The case file has problems:"
>     mapM_ putStrLn problems
>     exitFailure
>   Valid c -> do
>     putStrLn (renderWelcome c)
>     putStrLn ""
>     mName <- getName
>     case mName of
>       Nothing   -> putStrLn "\nGoodbye, detective. The case remains open."
>       Just name -> do
>         putStrLn ("Welcome, detective " ++ name ++ ".")
>         putStrLn ""
>         runGame c (startGame name)
