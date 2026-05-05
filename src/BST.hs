module BST where

-- Parametrically polymorphic Binary Search Tree
-- k = key type, v = value type
data BST k v = Empty
             | Node k v (BST k v) (BST k v)
             deriving (Show, Eq)

-- Insert a key/value pair into the Binary search Tree
-- If key already existsthrn it overwrite the value
-- Uses recursive approach from Week 11/12 labs
insert :: Ord k => k -> v -> BST k v -> BST k v
insert key val Empty = Node key val Empty Empty
insert key val (Node k v left right)
    | key < k   = Node k v (insert key val left) right
    | key > k   = Node k v left (insert key val right)
    | otherwise = Node k val left right