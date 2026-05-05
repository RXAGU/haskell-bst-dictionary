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


-- RED: Test that an empty BST is represented as Empty
test_emptyTree :: Test
test_emptyTree = TestCase $ assertEqual
    "Empty tree should be Empty"
    (Empty :: BST Int String)
    Empty



-- CYCLE 2: Insert


-- RED: inserting into empty tree creates a single node
test_insertIntoEmpty :: Test
test_insertIntoEmpty = TestCase $ assertEqual
    "Insert into empty tree"
    (Node 5 "Reuben" Empty Empty)
    (insert 5 "Reuben" Empty)

-- RED: inserting smaller key goes left
test_insertSmallerGoesLeft :: Test
test_insertSmallerGoesLeft = TestCase $ assertEqual
    "Smaller key goes left"
    (Node 5 "Reuben" (Node 3 "Dorcan" Empty Empty) Empty)
    (insert 3 "Dorcan" (Node 5 "Reuben" Empty Empty))

-- RED: inserting larger key goes right
test_insertLargerGoesRight :: Test
test_insertLargerGoesRight = TestCase $ assertEqual
    "Larger key goes right"
    (Node 5 "Reuben" Empty (Node 7 "Jonah" Empty Empty))
    (insert 7 "Jonah" (Node 5 "Reuben" Empty Empty))

-- RED: inserting duplicate key overwrites value
test_insertDuplicateOverwrites :: Test
test_insertDuplicateOverwrites = TestCase $ assertEqual
    "Duplicate key overwrites value"
    (Node 5 "Updated" Empty Empty)
    (insert 5 "Updated" (Node 5 "Reuben" Empty Empty))



-- All Tests


allTests :: Test
allTests = TestList
    [ TestLabel "Empty Tree"            test_emptyTree
    , TestLabel "Insert Into Empty"     test_insertIntoEmpty
    , TestLabel "Insert Smaller Left"   test_insertSmallerGoesLeft
    , TestLabel "Insert Larger Right"   test_insertLargerGoesRight
    , TestLabel "Insert Duplicate"      test_insertDuplicateOverwrites
    ]



-- Main: run tests, save output to file AND print to console


main :: IO ()
main = do
    testOutput <- runTestForOutputText allTests
    writeFile "test/test-output.txt" testOutput
    putStrLn testOutput