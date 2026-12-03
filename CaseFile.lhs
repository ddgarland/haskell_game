Dustin Garland / dgarland / Case file
------------------

> {-# OPTIONS_GHC -Wall -Werror #-}
> module CaseFile (theCase) where
>
> import Game (Case (..), Clue (..), ClueId (..), Suspect (..), SuspectId (..))

This file is the one mystery for version 1. It is data only. There
are no rules and no printing, so I can change the story without
touching the game. validateCase checks it every time the game
starts.

Objective 4 (algebraic datatypes), again.
What: theCase, a Case built from Suspect and Clue records.
How:  I wrote the story as plain values, using the same
      constructors as the rest of the game.
Why:  the compiler checks that every clue and suspect has all of
      its parts. validateCase checks the rest: the counts, the
      numbering, and who the clues point at.

I worked the solution out before I wrote the clues. The culprit
is Victor Hale. Dr. Smith's watch stopped at 9:15 p.m. Clue 5
puts maid and Tomas in the dining room then, so they are cleared,
even though clues 2 and 3 point at them. Clue 6 puts Iris on a
recorded phone call, so she is cleared, even though clue 4 gives
her a motive. Only Victor has no alibi, and clue 1 gives him a
motive. Each clue lists the suspects it weighs against.

> maidId, victorId, irisId, tomasId :: SuspectId
> maidId                            = SuspectId "marguerite"
> victorId                          = SuspectId "victor"
> irisId                            = SuspectId "iris"
> tomasId                           = SuspectId "tomas"
>
> theCase :: Case
> theCase = Case
>   { caseIntro    =
>       "Saturday night at Smith Manor. Dr. Edmund Smith has been found dead\n\
>       \in his study, struck on the head. You are the detective called in around\n\
>       \midnight. Four people were in the house."
>   , caseSuspects =
>       [ Suspect maidId "Marguerite Brown"
>           "The housekeeper. She has worked at the manor for twenty years."
>       , Suspect victorId "Victor Hale"
>           "Dr. Smith's business partner at Smith & Hale."
>       , Suspect irisId "Iris Smith"
>           "The victim's niece and, until recently, his heir."
>       , Suspect tomasId "Tomas Reed"
>           "The gardener, who lives in the cottage by the gate."
>       ]
>   , caseClues    =
>       [ Clue (ClueId 1)
>           "A torn ledger page in the fireplace shows large payments from the firm to an account that is not the firm's. Only a partner could have made them."
>           [victorId]
>       , Clue (ClueId 2)
>           "A muddy boot print from the rose garden is on the study carpet."
>           [tomasId]
>       , Clue (ClueId 3)
>           "Miss Brown's key ring was found on the floor beside the body."
>           [maidId]
>       , Clue (ClueId 4)
>           "A new unsigned will leaves everything to charity. Iris would have lost her inheritance."
>           [irisId]
>       , Clue (ClueId 5)
>           "Dr. Smith's pocket watch is smashed and stopped at 9:15. The dinner log shows Marguerite and Tomas serving eleven guests in the dining room from 9:00 to 9:30."
>           [victorId, irisId]
>       , Clue (ClueId 6)
>           "A phone record shows Iris on a call with her sister from 9:05 to 9:25. Victor told the police he was alone in the library the whole evening."
>           [victorId]
>       ]
>   , caseCulprit  = victorId
>   }
