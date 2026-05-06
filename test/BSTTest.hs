import Test.HUnit
import BST

-- Helper: runs tests and returns output as String
-- Based on the provided HUnitOutputText.hs example
runTestForOutputText :: Test -> IO String
runTestForOutputText theTest = do
    (_, testOutputAccumulator) <- runTestText putTextToShowS theTest
    let testOutput = testOutputAccumulator ""
    return testOutput



-- CYCLE 1: Empty Tree


test_emptyTree :: Test
test_emptyTree = TestCase $ assertEqual
    "Empty tree should be Empty"
    (Empty :: BST Int String)
    Empty



-- CYCLE 2: Insert


test_insertIntoEmpty :: Test
test_insertIntoEmpty = TestCase $ assertEqual
    "Insert into empty tree"
    (Node 5 "Reuben" Empty Empty)
    (insert 5 "Reuben" Empty)

test_insertSmallerGoesLeft :: Test
test_insertSmallerGoesLeft = TestCase $ assertEqual
    "Smaller key goes left"
    (Node 5 "Reuben" (Node 3 "Dorcan" Empty Empty) Empty)
    (insert 3 "Dorcan" (Node 5 "Reuben" Empty Empty))

test_insertLargerGoesRight :: Test
test_insertLargerGoesRight = TestCase $ assertEqual
    "Larger key goes right"
    (Node 5 "Reuben" Empty (Node 7 "Jonah" Empty Empty))
    (insert 7 "Jonah" (Node 5 "Reuben" Empty Empty))

test_insertDuplicateOverwrites :: Test
test_insertDuplicateOverwrites = TestCase $ assertEqual
    "Duplicate key overwrites value"
    (Node 5 "Updated" Empty Empty)
    (insert 5 "Updated" (Node 5 "Reuben" Empty Empty))



-- CYCLE 3: Lookup


test_lookupEmpty :: Test
test_lookupEmpty = TestCase $ assertEqual
    "Lookup on empty tree returns Nothing"
    Nothing
    (lookupBST 5 (Empty :: BST Int String))

test_lookupFound :: Test
test_lookupFound = TestCase $ assertEqual
    "Lookup finds existing key"
    (Just "Reuben")
    (lookupBST 5 (Node 5 "Reuben" Empty Empty))

test_lookupNotFound :: Test
test_lookupNotFound = TestCase $ assertEqual
    "Lookup missing key returns Nothing"
    Nothing
    (lookupBST 99 (Node 5 "Reuben" Empty Empty))

test_lookupLeftSubtree :: Test
test_lookupLeftSubtree = TestCase $ assertEqual
    "Lookup finds key in left subtree"
    (Just "Dorcan")
    (lookupBST 3 (Node 5 "Reuben" (Node 3 "Dorcan" Empty Empty) Empty))

test_lookupRightSubtree :: Test
test_lookupRightSubtree = TestCase $ assertEqual
    "Lookup finds key in right subtree"
    (Just "Jonah")
    (lookupBST 7 (Node 5 "Reuben" Empty (Node 7 "Jonah" Empty Empty)))



-- CYCLE 4: Display Entries


test_displayEmpty :: Test
test_displayEmpty = TestCase $ assertEqual
    "Display empty tree returns empty string"
    ""
    (displayEntries (Empty :: BST Int String))

test_displaySingleNode :: Test
test_displaySingleNode = TestCase $ assertEqual
    "Display single node"
    "5 \"Reuben\"\n"
    (displayEntries (Node 5 "Reuben" Empty Empty))

test_displayInOrder :: Test
test_displayInOrder = TestCase $ assertEqual
    "Display shows entries in key order"
    "3 \"Dorcan\"\n5 \"Reuben\"\n7 \"Jonah\"\n"
    (displayEntries (insert 7 "Jonah" (insert 3 "Dorcan" (insert 5 "Reuben" Empty))))



-- CYCLE 5: Remove


-- RED: remove from empty tree returns empty tree
test_removeEmpty :: Test
test_removeEmpty = TestCase $ assertEqual
    "Remove from empty tree returns empty tree"
    (Empty :: BST Int String)
    (remove 5 Empty)

-- RED: remove leaf node
test_removeLeaf :: Test
test_removeLeaf = TestCase $ assertEqual
    "Remove leaf node"
    (Node 5 "Reuben" Empty Empty)
    (remove 3 (Node 5 "Reuben" (Node 3 "Dorcan" Empty Empty) Empty))

-- RED: remove node with one child
test_removeOneChild :: Test
test_removeOneChild = TestCase $ assertEqual
    "Remove node with one right child"
    (Node 5 "Reuben" (Node 4 "Jonah" Empty Empty) Empty)
    (remove 3 (Node 5 "Reuben" (Node 3 "Dorcan" Empty (Node 4 "Jonah" Empty Empty)) Empty))

-- RED: remove node with two children
test_removeTwoChildren :: Test
test_removeTwoChildren = TestCase $ assertEqual
    "Remove node with two children"
    (Node 5 "Reuben" (Node 4 "Jonah" Empty Empty) Empty)
    (remove 3 (Node 5 "Reuben" (Node 3 "Dorcan" Empty (Node 4 "Jonah" Empty Empty)) Empty))

-- RED: remove key that does not exist
test_removeNotFound :: Test
test_removeNotFound = TestCase $ assertEqual
    "Remove key not in tree leaves tree unchanged"
    (Node 5 "Reuben" Empty Empty)
    (remove 99 (Node 5 "Reuben" Empty Empty))



-- All Tests


allTests :: Test
allTests = TestList
    [ TestLabel "Empty Tree"            test_emptyTree
    , TestLabel "Insert Into Empty"     test_insertIntoEmpty
    , TestLabel "Insert Smaller Left"   test_insertSmallerGoesLeft
    , TestLabel "Insert Larger Right"   test_insertLargerGoesRight
    , TestLabel "Insert Duplicate"      test_insertDuplicateOverwrites
    , TestLabel "Lookup Empty"          test_lookupEmpty
    , TestLabel "Lookup Found"          test_lookupFound
    , TestLabel "Lookup Not Found"      test_lookupNotFound
    , TestLabel "Lookup Left Subtree"   test_lookupLeftSubtree
    , TestLabel "Lookup Right Subtree"  test_lookupRightSubtree
    , TestLabel "Display Empty"         test_displayEmpty
    , TestLabel "Display Single Node"   test_displaySingleNode
    , TestLabel "Display In Order"      test_displayInOrder
    , TestLabel "Remove Empty"          test_removeEmpty
    , TestLabel "Remove Leaf"           test_removeLeaf
    , TestLabel "Remove One Child"      test_removeOneChild
    , TestLabel "Remove Two Children"   test_removeTwoChildren
    , TestLabel "Remove Not Found"      test_removeNotFound
    ]



-- Main: run tests, save output to file AND print to console


main :: IO ()
main = do
    testOutput <- runTestForOutputText allTests
    writeFile "test/test-output.txt" testOutput
    putStrLn testOutput