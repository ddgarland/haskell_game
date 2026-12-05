# Haskell Project - Mystery Game

A text-based interactive mystery game written in Haskell. You are called to a crime, examine the clues, pin them to your case board, and accuse a suspect. Three cases are included, each with its own story, suspects, and clues.

The project is a learning exercise in functional programming. Each source file is literate Haskell (`.lhs`), so the explanations sit next to the code.

## Files

| File | Purpose |
| --- | --- |
| `Game.lhs` | Types, case validation, command parsing, player-facing text, and the rules. Pure functions only. |
| `Board.lhs` | The case board: a binary search tree of pinned clues. |
| `Murder.lhs` | The Smith Manor murder case. |
| `Ransom.lhs` | The Ashcombe ransom case. |
| `Sovereign.lhs` | The Sovereign Leaf robbery case. This one cannot be solved, so you must close it. |
| `Cases.lhs` | The list of all cases the game offers. |
| `Main.lhs` | The only file that reads input or prints output. Runs the menus and the game loop. |
| `Tests.lhs` | QuickCheck properties and checks for the cases, commands, rules, and board. |

## Download

Clone the repository with Git:

```
git clone git@github.com:ddgarland/haskell_game.git
cd haskell_game
```

If you don't have SSH keys set up with GitHub, use HTTPS instead:

```
git clone https://github.com/ddgarland/haskell_game.git
cd haskell_game
```

## Install

You need GHC, the Haskell compiler, and the QuickCheck library for the tests.

### macOS

Install GHC and cabal with Homebrew:

```
brew install ghc cabal-install
```

Then install QuickCheck:

```
cabal install --lib QuickCheck
```

### Linux and Windows

Install the Haskell toolchain with [ghcup](https://www.haskell.org/ghcup/), which installs GHC and cabal. Then install QuickCheck:

```
cabal install --lib QuickCheck
```

Check the install with:

```
ghc --version
```

## Playing the game

The game first checks every case. If any case has problems, it lists them and stops, so you never play a broken case.

Start the game using one of these methods.

### macOS and Linux

**Option 1: run without compiling**

```
runghc Main.lhs
```

**Option 2: compile to `mystery`, then run it**

```
ghc -o mystery Main.lhs
./mystery
```

**Option 3: compile with `--make`, then run the program it creates**

```
ghc --make Main.lhs
./Main
```

### Windows

Run these in PowerShell from the project folder.

**Option 1: run without compiling**

```
runghc Main.lhs
```

**Option 2: compile to `mystery.exe`, then run it**

```
ghc -o mystery.exe Main.lhs
.\mystery.exe
```

**Option 3: compile with `--make`, then run the program it creates**

```
ghc --make Main.lhs
.\Main.exe
```

### Setup

The game then walks you through the setup:

1. Choose a case from the numbered list.
2. Choose a difficulty: Easy, Normal, or Hard.
3. Enter your detective name. A blank name is refused and the prompt repeats.

Each case begins with its story and a summary of the rules.

### Difficulty

The difficulty sets how many wrong accusations you can make before the case goes cold:

| Difficulty | Wrong accusations allowed |
| --- | --- |
| Easy | No limit |
| Normal | 3 |
| Hard | 2 |

A wrong accusation keeps the case open and tells you how many are left. Using them all loses the game.

### Commands

Type these at the `>` prompt:

| Command | Effect |
| --- | --- |
| `suspects` | List the suspects, with their ids and descriptions |
| `examine <number>` | Read a clue and pin it to the board. Each clue can be pinned once. |
| `board` | Show the clues pinned so far, out of the total |
| `accuse <id>` | Accuse a suspect. Use the id shown by `suspects`, such as `victor`, not the full name. |
| `close` | Close the file as unsolved. Only allowed in cases that cannot be solved. |
| `help` | Show the command list |

Commands ignore capital letters and extra spaces, so `EXAMINE   3` works. Clue numbers run from 1 up to the number of clues in the case.

### Winning and losing

- Accusing the right suspect in a solvable case wins, and the game names you as the detective.
- Accusing the right suspect in an unsolvable case does not win. The clues never single out one person, so you have to close the file.
- In a solvable case, `close` is refused and tells you to keep investigating.
- Closing an unsolvable case ends the game and reveals who was responsible.

To quit early, press Ctrl-D (end of input). On Windows, press Ctrl-Z and then Enter. The game says the case remains open.

## The cases

| Case | Role to find | Can be solved? |
| --- | --- | --- |
| The Smith Manor Murder | culprit | Yes |
| The Ashcombe Ransom | kidnapper | Yes |
| The Sovereign Leaf Robbery | thief | No. Close the file. |

## Running the tests

The tests check that every case passes validation, that commands parse correctly, that the rules work at each difficulty, and that the board behaves as specified. The program prints one line per test and exits with a failure code if any test fails.

### macOS and Linux

**Option 1: run without compiling**

```
runghc Tests.lhs
```

**Option 2: compile to `tests`, then run it**

```
ghc -o tests Tests.lhs
./tests
```

**Option 3: compile with `--make`, then run the program it creates**

```
ghc --make Tests.lhs
./Tests
```

### Windows

**Option 1: run without compiling**

```
runghc Tests.lhs
```

**Option 2: compile to `tests.exe`, then run it**

```
ghc -o tests.exe Tests.lhs
.\tests.exe
```

**Option 3: compile with `--make`, then run the program it creates**

```
ghc --make Tests.lhs
.\Tests.exe
```

## Design notes

- Every case is checked at startup. The checks cover the number of suspects and clues, unique and lower-case ids, clue numbering, that each clue points at real suspects, that the culprit exists, and whether the clues can actually single out the culprit.
- The game logic never prints or reads. Only `Main.lhs` does IO, which keeps the rules easy to test.
- Each case lives in its own module, and `Cases.lhs` collects them. The game never has to know a case's contents.
- The case board is a binary search tree. `Board.lhs` exports only its operations, so the tree's internals stay hidden.

## License

This project is licensed under the MIT License.

Copyright (c) 2026 Dustin Garland

Permission is hereby granted, free of charge, to any person obtaining a copy of this software and associated documentation files (the "Software"), to deal in the Software without restriction, including without limitation the rights to use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of the Software, and to permit persons to whom the Software is furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
