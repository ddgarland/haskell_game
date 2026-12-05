Dustin Garland / dgarland / Cases file
------------------
This file lists every case in the game. Main.lhs shows the list when
the game starts, and Tests.lhs check each case in it. It has to be a
separate file. Each scenario imports Game for the Case type, so Game
cannot import the scenarios back without creating a loop.

> {-# OPTIONS_GHC -Wall -Werror #-}  -- warnings are errors
> module Cases (allCases) where      -- exports the list of cases
>
> import Game (Case)                 -- the type every case has
> import qualified Murder            -- the murder scenario
> import qualified Ransom            -- the kidnapping scenario
> import qualified Sovereign         -- the museum robbery scenario

Each scenario exports a value named theCase. Because importing all
three scenarios unqualified would create name clashes, they are
imported as qualified modules and accessed as Murder.theCase,
Ransom.theCase, and Sovereign.theCase. Imports are fixed at compile
time, so a new scenario must be added here with both a matching module
name and file name. I found further guidance on qualified imports in
the Dalhousie course notes:
https://web.cs.dal.ca/~nzeh/Teaching/3137/haskell/modules/import/qualified/
and on separate compilation in the GHC user guide:
https://downloads.haskell.org/ghc/9.4.6/docs/users_guide/_sources/separate_compilation.rst.txt

> allCases :: [Case]
> allCases = [Murder.theCase, Ransom.theCase, Sovereign.theCase]