import Test.QuickCheck
import Test.QuickCheck.Test
import Dictionary

-- Helper: runs a QuickCheck property and returns output as String
-- Based on the provided QuickCheckOutputText.hs example
runQuickCheckForOutputText :: Testable prop => prop -> IO String
runQuickCheckForOutputText prop = do
    testResult <- quickCheckResult prop
    let testOutput = output testResult
    return testOutput


-- CYCLE 9: Dictionary Property-Based Tests


-- RED: looking up a key after inserting it returns the value
prop_insertLookup :: Int -> String -> Bool
prop_insertLookup k v =
    lookupDict k (insert k v empty) == Just v

-- RED: looking up a key that was not inserted returns Nothing
prop_lookupEmpty :: Int -> Bool
prop_lookupEmpty k =
    lookupDict k (empty :: Dictionary Int String) == Nothing

-- RED: inserting same key twice keeps the latest value
prop_insertOverwrite :: Int -> String -> String -> Bool
prop_insertOverwrite k v1 v2 =
    lookupDict k (insert k v2 (insert k v1 empty)) == Just v2

-- RED: removing a key means it can no longer be found
prop_removeDelete :: Int -> String -> Bool
prop_removeDelete k v =
    lookupDict k (remove k (insert k v empty)) == Nothing

-- RED: countIf returns 0 for empty dictionary
prop_countIfEmpty :: Bool
prop_countIfEmpty =
    countIf (\k v -> True) (empty :: Dictionary Int String) == 0


-- Main: run all properties and save output to file


main :: IO ()
main = do
    out1 <- runQuickCheckForOutputText prop_insertLookup
    out2 <- runQuickCheckForOutputText prop_lookupEmpty
    out3 <- runQuickCheckForOutputText prop_insertOverwrite
    out4 <- runQuickCheckForOutputText prop_removeDelete
    out5 <- runQuickCheckForOutputText prop_countIfEmpty
    let allOutput = concat [out1, out2, out3, out4, out5]
    writeFile "test/test-output-dictionary.txt" allOutput
    putStrLn allOutput