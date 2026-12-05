Dustin Garland / dgarland / Ransom case file
------------------
This file contains the suspects, clues, and solution for a fictional
kidnapping mystery. I prompted AI (ChatGPT and Claude) to generate 
a scenario with these elements and loosely based the result on a 1970s 
ransom case. I then converted the scenario into Haskell data. All 
names and details are re-invented. The inspiration comes from the John 
Paul Getty kidnapping case of the 1970s.

> {-# OPTIONS_GHC -Wall -Werror #-}  -- warnings are errors
> module Ransom (theCase) where
>
> import Game
>   ( Case (..), Clue (..), ClueId (..), Solvability (..)
>   , Suspect (..), SuspectId (..) )

Objective 4 (algebraic datatypes) -- same as in Murder.lhs
I write the case as plain values, using the same constructors as the
rest of the game. Every field of Case must be given. 

The culprit is Felix Harrow, the dismissed bodyguard. He has the most
clue points (clues 1, 2 and 5), so checkSolvability accepts the case
as Solvable.

> felixId, helenaId, cyrusId :: SuspectId
> felixId  = SuspectId "felix"             -- the bodyguard
> helenaId = SuspectId "helena"            -- the tutor
> cyrusId  = SuspectId "cyrus"             -- the uncle
>
> theCase :: Case  -- the kidnapping case
> theCase = Case
>   { caseTitle       = "The Ashcombe Ransom"  -- shown at the start
>   , caseRole        = "kidnapper"            -- what/who the player is looking for
>   , caseSolvability = Solvable               -- the clues name Felix alone
>   , caseIntro       = unwords                -- intro text for the case
>       [ "Early afternoon at the Ashcombe villa above the coast."
>       , "Tobias Ashcombe, sixteen and heir to his grandfather's oil fortune,"
>       , "has vanished from the grounds."
>       , "A ransom letter reached the family's newspaper office within the hour."
>       , "Three people had regular access to the villa that day." ]
>   , caseSuspects    =
>       [ Suspect felixId "Felix Harrow"                            -- first suspect
>           "The former bodyguard. The family dismissed him last spring."
>       , Suspect helenaId "Helena Marsh"                           -- the tutor
>           "Tobias's tutor. She has a key to the east gate."
>       , Suspect cyrusId "Cyrus Ashcombe"                          -- the uncle
>           "The boy's uncle. He runs the family's Rome office and is short of money."
>       ]
>   , caseClues       =
>       [ Clue (ClueId 1)  -- points at Felix
>           "The ransom letter was typed on a machine that the family's old security firm used for its reports."
>           [felixId]
>       , Clue (ClueId 2)  -- points at Felix and Helena
>           "The east gate was unlocked from inside at 3:10 p.m. The tutor had a key, and so did Felix Harrow, who kept a spare."
>           [felixId, helenaId]
>       , Clue (ClueId 3)  -- points at Cyrus
>           "A grey car matching Cyrus Ashcombe's rental was seen on the coast road at 2:50 p.m."
>           [cyrusId]
>       , Clue (ClueId 4)  -- points at Cyrus
>           "Cyrus Ashcombe's loan papers, found in his coat, show his debts were called in last month."
>           [cyrusId]
>       , Clue (ClueId 5)  -- points at Felix
>           "The alarm log shows the east perimeter sensor was disabled at 2:45 p.m. with a maintenance code. That code was issued to Felix Harrow and never changed."
>           [felixId]
>       , Clue (ClueId 6)  -- points at Helena
>           "Helena Marsh told police she was reading with Tobias until 3 p.m. The reading room camera shows the room empty from 2:30 p.m."
>           [helenaId]
>       ]
>   , caseCulprit     = felixId  -- the culprit's id, hidden until a win or close
>   }