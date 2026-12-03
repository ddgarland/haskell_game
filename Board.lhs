Dustin Garland / dgarland / Board file
------------------

> {-# OPTIONS_GHC -Wall -Werror #-}
> module Board
>   ( Board (..)
>   , FnBoard
>   , TreeBoard
>   , fromList
>   , treeToList
>   ) where

This file is the case board: the clues the detective has pinned.
Nothing here prints or reads, so every function is pure. I describe
the board by what it has to do first, the class Board and its laws,
and only then build it two ways. The rest of the game only uses the
class, so I can swap either board in without touching the rules.

Objective 7 (abstract data types and laws).
What: the class Board, with empty, pin, member, and pinned.
How:  I list the operations here and the laws just below. FnBoard
      and TreeBoard are two different ways of obeying those laws.
Why:  the game only asks "is this clue pinned?", so the rules do
      not care how the board is stored. The tests can check both
      versions against the same laws.

Objective 9 (polymorphism).
What: Board b works for any board type b, and the items are any
      ordered type a.
How:  the class is over the type constructor b, and any operation
      that compares items asks for Ord a.
Why:  one set of laws and one fromList cover both boards and any
      kind of item. The tests use numbers. The game uses clue ids.

The laws. For any board b and any items c and d:

  * B1: member c empty = False.
  * B2: member c (pin d b) = (c == d) || member c b.
  * B3: pin c (pin c b) has the same members as pin c b.
  * B4: pin c (pin d b) has the same members as pin d (pin c b).
  * B5: member c (fromList xs) = elem c xs.

B1 and B2 are the real specification. B3 and B4 follow from B2.
That is proof A in Tests.lhs. B5 follows from B1 and B2 by
induction on the list. That is proof B.

empty is a board with nothing pinned. pin adds an item, and
pinning one that is already there changes nothing. member asks
if an item is pinned. pinned returns the pinned candidates, in
that same order. A function board cannot list itself, so the
caller passes the candidates. In the game, that list is every
clue.

> class Board b where
>   empty                   :: b a
>   pin                     :: Ord a => a -> b a -> b a
>   member                  :: Ord a => a -> b a -> Bool
>   pinned                  :: Ord a => [a] -> b a -> [a]
>   pinned candidates board = filter (\c -> member c board) candidates

Objective 6 (functions as data).
What: FnBoard, a board that is only a function from an item to
      a Boolean.
How:  the function answers "is this item pinned?". The empty
      board answers False for everything. Pinning an item wraps
      the old function in a new one that says True for that item
      and otherwise asks the old function.
Why:  empty and pin are just B1 and B2 written as code, so those
      two laws hold by reading the definitions.

> newtype FnBoard a      = FnBoard (a -> Bool)
>
> instance Board FnBoard where
>   empty                = FnBoard (\_ -> False)
>   pin x (FnBoard f)    = FnBoard (\y -> y == x || f y)
>   member y (FnBoard f) = f y

Objective 4 (algebraic datatypes).
What: TreeBoard, a binary search tree. A value is a Leaf, or a
      Node with a left tree, an item, and a right tree.
How:  items on the left are smaller than the item in the node,
      items on the right are larger, and no item appears twice.
      empty is a Leaf, which is B1. If the item is already in the
      node, pin leaves the tree as it is. member searches by
      comparing with the item in the node, which is B2.
Why:  unlike FnBoard, this board can list what is on it, and a
      lookup only walks one branch at each step.

> data TreeBoard a = Leaf | Node (TreeBoard a) a (TreeBoard a)
>   deriving (Show)
>
> instance Board TreeBoard where
>   empty         = Leaf
>   pin x Leaf    = Node Leaf x Leaf
>   pin x t@(Node l v r)
>     | x < v     = Node (pin x l) v r
>     | x > v     = Node l v (pin x r)
>     | otherwise = t
>   member _ Leaf = False
>   member x (Node l v r)
>     | x < v     = member x l
>     | x > v     = member x r
>     | otherwise = True

Objective 5 (folds).
What: foldTree, the fold for TreeBoard. treeToList is defined
      from it.
How:  each Leaf becomes the starting value z. Each Node becomes
      a call to f on the left result, the item, and the right
      result.
Why:  once the fold is written, a question about the whole tree
      is one short definition. I do not write a new recursion.

> foldTree                  :: (b -> a -> b -> b) -> b -> TreeBoard a -> b
> foldTree _ z Leaf         = z
> foldTree f z (Node l v r) = f (foldTree f z l) v (foldTree f z r)

Objective 2 (lists).
What: treeToList, the items of a tree board in ascending order.
How:  the fold joins the left list, the one item, and the right
      list with ++.
Why:  the tests use it to check that the tree is ordered and has
      no repeats. It is also the only way I can see inside a
      TreeBoard.

> treeToList :: TreeBoard a -> [a]
> treeToList = foldTree (\l v r -> l ++ [v] ++ r) []

fromList builds either kind of board from a list, by pinning each
item in turn. It only uses empty and pin, so it works for every
board that obeys the laws. Claim B5 is proved from those laws.

> fromList :: (Board b, Ord a) => [a] -> b a
> fromList = foldr pin empty
