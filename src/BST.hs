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


-- Display all entries in key order in traversal
-- Returns a String instead of printing to console and uses worker pattern from Week 12 traversals lab
displayEntries :: (Show k, Show v) => BST k v -> String
displayEntries = displayWorker

displayWorker :: (Show k, Show v) => BST k v -> String
displayWorker Empty = ""
displayWorker (Node k v left right) =
    displayWorker left ++
    show k ++ " " ++ show v ++ "\n" ++
    displayWorker right


-- Remove a key from the BST, Three cases from Week 13 lab:
--Node not found  return tree unchanged
--Node has one or no children replace with child
--Node has two children replace with minimum of right subtree
remove :: Ord k => k -> BST k v -> BST k v
remove _ Empty = Empty
remove key (Node k v left right)
    | key < k   = Node k v (remove key left) right
    | key > k   = Node k v left (remove key right)
    | otherwise = removeNode left right

-- Helper remove a node given its left and right subtrees
removeNode :: Ord k => BST k v -> BST k v -> BST k v
removeNode Empty right = right
removeNode left Empty  = left
removeNode left right  =
    let (minKey, minVal) = findMin right
    in Node minKey minVal left (remove minKey right)

-- Helper find the minimum key/value in a BST
findMin :: BST k v -> (k, v)
findMin (Node k v Empty _) = (k, v)
findMin (Node _ _ left _)  = findMin left
findMin Empty = error "findMin called on empty tree"


-- Rotate left operation from 
-- Only applies when root has a right child
-- If no right child exists then tree is returned unchanged
rotateLeft :: BST k v -> BST k v
rotateLeft Empty = Empty
rotateLeft (Node bKey bVal alpha (Node aKey aVal beta gamma)) =
    Node aKey aVal (Node bKey bVal alpha beta) gamma
rotateLeft (Node k v left Empty) = Node k v left Empty


-- Rotate right operation from Week 15 lecture
-- Mirror image of rotateLeft
-- Only applies when root has a left child
-- If no left child exists then tree is returned unchanged
rotateRight :: BST k v -> BST k v
rotateRight Empty = Empty
rotateRight (Node bKey bVal (Node aKey aVal alpha beta) gamma) =
    Node aKey aVal alpha (Node bKey bVal beta gamma)
rotateRight (Node k v Empty right) = Node k v Empty right


-- Higher order function that counts entries matching a predicate
-- Takes a two parameter predicate 
-- Returns count of all entries where predicate returns True
countIf :: (k -> v -> Bool) -> BST k v -> Int
countIf _ Empty = 0
countIf predicate (Node k v left right) =
    (if predicate k v then 1 else 0)
    + countIf predicate left
    + countIf predicate right

-- Count the number of entries in the BST
-- Implemented as a special case of countIf
sizeTree :: BST k v -> Int
sizeTree = countIf (\_ _ -> True)

-- Check if a key exists in the BST
memberBST :: Ord k => k -> BST k v -> Bool
memberBST _ Empty = False
memberBST key (Node k _ left right)
    | key < k   = memberBST key left
    | key > k   = memberBST key right
    | otherwise = True

-- Return all keys in the BST in ascending order
-- Uses in-order traversal same pattern as displayWorker
keysBST :: BST k v -> [k]
keysBST Empty = []
keysBST (Node k _ left right) = keysBST left ++ [k] ++ keysBST right