module BST where

-- Parametrically polymorphic Binary Search Tree
-- k = key type, v = value type
data BST k v = Empty
             | Node k v (BST k v) (BST k v)
             deriving (Show, Eq)

-- Insert a key/value pair into the BST
-- If key already exists, overwrite the value
-- Uses recursive approach from Week 11/12 labs
insert :: Ord k => k -> v -> BST k v -> BST k v
insert key val Empty = Node key val Empty Empty
insert key val (Node k v left right)
    | key < k   = Node k v (insert key val left) right
    | key > k   = Node k v left (insert key val right)
    | otherwise = Node k val left right

-- Lookup a key in the BST
-- Returns Just value if found then nothing if not found and uses recursive wrapper pattern from Week 12
lookupBST :: Ord k => k -> BST k v -> Maybe v
lookupBST _ Empty = Nothing
lookupBST key (Node k v left right)
    | key < k   = lookupBST key left
    | key > k   = lookupBST key right
    | otherwise = Just v


-- Display all entries in key order (in-order traversal)
-- Returns a String instead of printing to console and uses worker pattern from Week 12 traversals lab
displayEntries :: (Show k, Show v) => BST k v -> String
displayEntries tree = displayWorker tree

displayWorker :: (Show k, Show v) => BST k v -> String
displayWorker Empty = ""
displayWorker (Node k v left right) =
    displayWorker left ++
    show k ++ " " ++ show v ++ "\n" ++
    displayWorker right