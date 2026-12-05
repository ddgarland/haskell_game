Dustin Garland / dgarland / Board file
------------------
This file holds the case board: the clues the player has pinned.
It is a binary search tree, so checking whether a clue is pinned
or adding one takes a few steps down the tree, not a scan of the
whole list. Every function here is pure. Game.lhs passes the old
board in and gets a new one back.

> {-# OPTIONS_GHC -Wall -Werror #-}                          -- warnings are errors
> module Board (TreeBoard, empty, member, pin, pinned) where -- exports the board operations

Only the names in the export list are visible to Game.lhs, so Leaf
and Node stay hidden. The tree does not rebalance. A case has at most
eight clues, so that is fine.

> data TreeBoard a                       -- a binary search tree of pinned clues
>   = Leaf                               -- an empty part of the tree
>   | Node (TreeBoard a) a (TreeBoard a) -- a pinned clue, smaller clues left and larger right
>   deriving (Show)                      -- lets GameState be shown

> empty :: TreeBoard a         -- the board with nothing pinned
> empty = Leaf                 -- a tree with no clues

Checking whether a clue is pinned goes left or right at each node
until it finds the clue or runs out of tree.

> member :: Ord a => a -> TreeBoard a -> Bool       -- is this clue pinned?
> member _ Leaf = False                             -- an empty board pins nothing
> member x (Node l v r)                             -- look in the tree
>   | x < v     = member x l                        -- smaller clues are on the left
>   | x > v     = member x r                        -- larger clues are on the right
>   | otherwise = True                              -- found it

Adding a clue rebuilds only the path down to where it goes. A clue
that is already pinned is returned unchanged, so pinning twice does
nothing.

> pin :: Ord a => a -> TreeBoard a -> TreeBoard a  -- add a clue to the board
> pin x Leaf = Node Leaf x Leaf                    -- the first clue starts the tree
> pin x t@(Node l v r)                             -- insert into a non-empty tree
>   | x < v     = Node (pin x l) v r               -- smaller clues go left
>   | x > v     = Node l v (pin x r)               -- larger clues go right
>   | otherwise = t                                -- already pinned, nothing changes

Game.lhs asks which of the case's clues are pinned. This keeps only
the ids in the list that are in the tree, in the same order.

> pinned :: Ord a => [a] -> TreeBoard a -> [a]  -- the ids from the list that are pinned
> pinned xs t = filter (`member` t) xs          -- those in the list that are pinned