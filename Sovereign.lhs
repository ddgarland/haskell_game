Dustin Garland / dgarland / Sovereign case file
------------------
This file contains the suspects, clues, and solution for a fictional
museum robbery. I prompted AI (ChatGPT and Claude) to generate a
scenario with these elements, and inspiration comes from the Big Maple Leaf
gold coin theft in 2017 from a Berlin museum. I then converted the scenario 
into Haskell data. All names and details are re-invented. This is the 
largest/ hardest case, with six suspects and eight clues.

> {-# OPTIONS_GHC -Wall -Werror #-}
> module Sovereign (theCase) where
>
> import Game
>   ( Case (..), Clue (..), ClueId (..), Solvability (..)
>   , Suspect (..), SuspectId (..) )

Objective 4 (algebraic datatypes) -- same as in Murder.lhs and Ransom.lhs
I write the case as plain values, using the same constructors as the
rest of the game. Every field of Case must be given.

This case is unsolvable. Ruben Haas is the thief, but three suspects
have two clue points each: Ruben (clues 1 and 5), Ines (clues 2 and 7)
and Hana (clues 2 and 8). No clue breaks the tie. So checkSolvability
accepts the case as Unsolvable, and accusing anyone cannot win it. The
player has to close the file.

> inesId, rubenId, doraId, aldoId, hanaId, simonId :: SuspectId
> inesId                                           = SuspectId "ines"   -- the conservator
> rubenId                                          = SuspectId "ruben"  -- the thief
> doraId                                           = SuspectId "dora"   -- the director's assistant
> aldoId                                           = SuspectId "aldo"   -- the alarm installer
> hanaId                                           = SuspectId "hana"   -- the insurance assessor
> simonId                                          = SuspectId "simon"  -- the collector
>
> theCase :: Case  -- the museum robbery case
> theCase = Case
>   { caseTitle       = "The Sovereign Leaf Robbery"  -- shown at the start
>   , caseRole        = "thief"                       -- what/who the player is looking for
>   , caseSolvability = Unsolvable                    -- the clues tie three suspects
>   , caseIntro       = unwords                       -- intro text for the case
>       [ "Sunday morning at the Hartwell Museum."
>       , "The Sovereign Leaf, a hundred-kilogram gold coin, is missing from"
>       , "its case in the east gallery."
>       , "The case lock was not forced, and the alarm was reset in the early hours."
>       , "Six people had keys, codes or reasons to be in the museum that week." ]
>   , caseSuspects    =
>       [ Suspect inesId "Ines Corvo"   -- first suspect
>           "The conservator. She holds one of the two keys to the coin's case."
>       , Suspect rubenId "Ruben Haas"  -- the thief
>           "The freight foreman who supervised the loading bay during the renovation."
>       , Suspect doraId "Dora Finch"   -- the director's assistant
>           "The director's assistant, who manages the museum's diary and visitor book."
>       , Suspect aldoId "Aldo Pryce"   -- the alarm installer
>           "The alarm installer, who still holds the system's engineer code."
>       , Suspect hanaId "Hana Liang"   -- the insurance assessor
>           "An insurance assessor who inspected the coin's case the week before."
>       , Suspect simonId "Simon Vale"  -- the collector
>           "A private collector who tried to buy the coin last year."
>       ]
>   , caseClues       =
>       [ Clue (ClueId 1)  -- points at Ruben
>           "The coin left through the east window, which was opened from outside with a freight-lift key. Only the loading bay crew held those keys."
>           [rubenId]
>       , Clue (ClueId 2)  -- points at Ines and Hana
>           "The case lock was opened without damage, so someone had the combination. The conservator and the insurance assessor both knew it."
>           [inesId, hanaId]
>       , Clue (ClueId 3)  -- points at Simon
>           "A collector's card with a private number was found in the director's bin. The number belongs to Simon Vale."
>           [simonId]
>       , Clue (ClueId 4)  -- points at Aldo
>           "The alarm was reset at 1:12 a.m. using the installer's engineer code. Aldo Pryce installed the system and still holds that code."
>           [aldoId]
>       , Clue (ClueId 5)  -- points at Ruben
>           "The freight lift log shows it opened at 11:40 p.m. on badge RH-22, which belongs to Ruben Haas."
>           [rubenId]
>       , Clue (ClueId 6)  -- points at Dora
>           "Dora Finch told police she left the museum at 10 p.m. Her car is logged leaving the car park at 1:30 a.m."
>           [doraId]
>       , Clue (ClueId 7)  -- points at Ines
>           "A taxi receipt in the conservator's coat shows a late-night ride to the street behind the museum at 11:30 p.m."
>           [inesId]
>       , Clue (ClueId 8)  -- points at Hana
>           "Hana Liang's assessment notes list the case lock as weak and open to a skilled hand. She had no reason to visit after closing."
>           [hanaId]
>       ]
>   , caseCulprit     = rubenId  -- the culprit's id, hidden until a win or close
>   }