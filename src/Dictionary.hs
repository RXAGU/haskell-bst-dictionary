module Dictionary
    ( Dictionary
    , empty
    , insert
    , lookupDict
    , displayDict
    , remove
    , countIf
    , sizeDict
    , memberDict
    , keysDict
    ) where

import qualified BST as B

-- Abstract Dictionary type
-- Internally uses a BST but hides this from the user as required by the  specification
-- a second module providing abstract dictionary functionality while encapsulating the internal implementation
newtype Dictionary k v = Dict (B.BST k v)
    deriving (Show, Eq)

-- Create an empty dictionary
-- Delegates to BST.Empty internally
empty :: Dictionary k v
empty = Dict B.Empty

-- Insert a key/value pair into the dictionary
-- Delegates to BST.insert internally
-- If key already exists, overwrites the value
insert :: Ord k => k -> v -> Dictionary k v -> Dictionary k v
insert k v (Dict t) = Dict (B.insert k v t)

-- Lookup a key in the dictionary
-- Delegates to BST.lookupBST internally
-- Returns Just value if found, Nothing if not found
lookupDict :: Ord k => k -> Dictionary k v -> Maybe v
lookupDict k (Dict t) = B.lookupBST k t

-- Display all entries in key order
-- Delegates to BST.displayEntries internally
-- Returns a String as required by the assignment specification
displayDict :: (Show k, Show v) => Dictionary k v -> String
displayDict (Dict t) = B.displayEntries t

-- Remove a key from the dictionary
-- Delegates to BST.remove internally
-- If key does not exist, dictionary is unchanged
remove :: Ord k => k -> Dictionary k v -> Dictionary k v
remove k (Dict t) = Dict (B.remove k t)

-- Count entries matching a two parameter predicate
-- Delegates to BST.countIf internally
-- As required by the assignment specification
countIf :: (k -> v -> Bool) -> Dictionary k v -> Int
countIf p (Dict t) = B.countIf p t

-- Count the number of entries in the dictionary
-- Delegates to BST.sizeTree internally
sizeDict :: Dictionary k v -> Int
sizeDict (Dict t) = B.sizeTree t

-- Check if a key exists in the dictionary
-- Implemented as a special case of lookupDict
memberDict :: (Ord k, Eq v) => k -> Dictionary k v -> Bool
memberDict k d = lookupDict k d /= Nothing

-- Return all keys in the dictionary in ascending order
-- Delegates to BST.keysBST internally
keysDict :: Dictionary k v -> [k]
keysDict (Dict t) = B.keysBST t