Dustin Garland / dgarland / Murder case file
------------------
This file contains the suspects, clues, and solution for the murder
mystery. I prompted AI (ChatGPT and Claude) to generate a murder
scenario with the above elements, then converted the resulting 
theory into Haskell data.

> {-# OPTIONS_GHC -Wall -Werror #-}
> module Murder (theCase) where
> import Game
>   ( Case (..), Clue (..), ClueId (..), Solvability (..)
>   , Suspect (..), SuspectId (..) )

This file is the murder mystery, moved out of CaseFile.lhs. The story
is unchanged, and I have not added or removed any clues. It is data
only, with no rules and no printing. The validator in Game.lhs checks
it every time the game starts.

Objective 4 (algebraic datatypes).
I write the story as plain values, using the same constructors as the
rest of the game. Every field of Case must be given.

The culprit is Victor Hale. He is the only suspect with no alibi,
and he has the most clue points, so checkSolvability accepts the
case as Solvable.

> maidId, victorId, irisId, tomasId :: SuspectId
> maidId   = SuspectId "marguerite"               -- the housekeeper
> victorId = SuspectId "victor"                   -- the culprit
> irisId   = SuspectId "iris"                     -- the niece
> tomasId  = SuspectId "tomas"                    -- the gardener
>
> theCase :: Case  -- the murder case
> theCase = Case
>   { caseTitle       = "The Smith Manor Murder"  -- shown at the start
>   , caseRole        = "culprit"                 -- what/who the player is looking for
>   , caseSolvability = Solvable                  -- the clues name Victor alone
>   , caseIntro       = unwords                   -- intro text for the case
>       [ "Saturday night at Smith Manor."
>       , "Dr. Edmund Smith has been found dead in his study, struck on the head."
>       , "You are the detective called in around midnight."
>       , "Four people were in the house." ]
>   , caseSuspects    =
>       [ Suspect maidId "Marguerite Brown"                     -- first suspect
>           "The housekeeper. She has worked at the manor for twenty years."
>       , Suspect victorId "Victor Hale"                        -- the culprit
>           "Dr. Smith's business partner at Smith & Hale."
>       , Suspect irisId "Iris Smith"                           -- the victim's niece
>           "The victim's niece and, until recently, his heir."
>       , Suspect tomasId "Tomas Reed"                          -- the gardener
>           "The gardener, who lives in the cottage by the gate."
>       ]
>   , caseClues       =
>       [ Clue (ClueId 1)  -- points at Victor
>           "A torn ledger page in the fireplace shows large payments from the firm to an account that is not the firm's. Only a partner could have made them."
>           [victorId]
>       , Clue (ClueId 2)  -- points at Tomas
>           "A muddy boot print from the rose garden is on the study carpet."
>           [tomasId]
>       , Clue (ClueId 3)  -- points at Marguerite
>           "Miss Brown's key ring was found on the floor beside the body."
>           [maidId]
>       , Clue (ClueId 4)  -- points at Iris
>           "A new unsigned will leaves everything to charity. Iris would have lost her inheritance."
>           [irisId]
>       , Clue (ClueId 5)  -- points at Victor and Iris
>           "Dr. Smith's pocket watch is smashed and stopped at 9:15. The dinner log shows Marguerite and Tomas serving eleven guests in the dining room from 9:00 to 9:30."
>           [victorId, irisId]
>       , Clue (ClueId 6)  -- points at Victor
>           "A phone record shows Iris on a call with her sister from 9:05 to 9:25. Victor told the police he was alone in the library the whole evening."
>           [victorId]
>       ]
>   , caseCulprit     = victorId  -- the culprit's id, hidden until a win or close
>   }