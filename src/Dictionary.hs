module Dictionary
    ( Dictionary
    , empty
    , insert
    , lookupDict
    , displayDict
    , remove
    , countIf
    ) where

import qualified BST as B

-- Abstract Dictionary type
-- Internally uses a BST but hides this from the user
newtype Dictionary k v = Dict (B.BST k v)
    deriving (Show, Eq)

-- Create an empty dictionary
empty :: Dictionary k v
empty = Dict B.Empty

-- Insert a key/value pair into the dictionary
insert :: Ord k => k -> v -> Dictionary k v -> Dictionary k v
insert k v (Dict t) = Dict (B.insert k v t)

-- Lookup a key in the dictionary
lookupDict :: Ord k => k -> Dictionary k v -> Maybe v
lookupDict k (Dict t) = B.lookupBST k t

-- Display all entries in key order
displayDict :: (Show k, Show v) => Dictionary k v -> String
displayDict (Dict t) = B.displayEntries t

-- Remove a key from the dictionary
remove :: Ord k => k -> Dictionary k v -> Dictionary k v
remove k (Dict t) = Dict (B.remove k t)

-- Count entries matching a predicate
countIf :: (k -> v -> Bool) -> Dictionary k v -> Int
countIf p (Dict t) = B.countIf p t