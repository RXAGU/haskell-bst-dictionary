import Test.HUnit
import BST

-- Helper: runs tests and returns output as String
-- Based on the provided HUnitOutputText.hs example
runTestForOutputText :: Test -> IO String
runTestForOutputText theTest = do
    (_, testOutputAccumulator) <- runTestText putTextToShowS theTest
    let testOutput = testOutputAccumulator ""
    return testOutput

-- ============================================================
-- CYCLE 1: Empty Tree
-- ============================================================

-- RED: Test that an empty BST is represented as Empty
test_emptyTree :: Test
test_emptyTree = TestCase $ assertEqual
    "Empty tree should be Empty"
    (Empty :: BST Int String)
    Empty

-- ============================================================
-- All Tests
-- ============================================================

allTests :: Test
allTests = TestList
    [ TestLabel "Empty Tree" test_emptyTree
    ]

-- ============================================================
-- Main: run tests, save output to file AND print to console
-- ============================================================

main :: IO ()
main = do
    testOutput <- runTestForOutputText allTests
    writeFile "test-output.txt" testOutput
    putStrLn testOutput