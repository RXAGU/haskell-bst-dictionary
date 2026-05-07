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



-- CYCLE 9: Basic Dictionary Properties


-- looking up a key after inserting it returns the value
prop_insertLookup :: Int -> String -> Bool
prop_insertLookup k v =
    lookupDict k (insert k v empty) == Just v

-- looking up a key that was not inserted returns Nothing
prop_lookupEmpty :: Int -> Bool
prop_lookupEmpty k =
    lookupDict k (empty :: Dictionary Int String) == Nothing

-- inserting same key twice keeps the latest value
prop_insertOverwrite :: Int -> String -> String -> Bool
prop_insertOverwrite k v1 v2 =
    lookupDict k (insert k v2 (insert k v1 empty)) == Just v2

-- removing a key means it can no longer be found
prop_removeDelete :: Int -> String -> Bool
prop_removeDelete k v =
    lookupDict k (remove k (insert k v empty)) == Nothing

-- countIf returns 0 for empty dictionary
prop_countIfEmpty :: Bool
prop_countIfEmpty =
    countIf (\k v -> True) (empty :: Dictionary Int String) == 0



-- CYCLE 10: displayDict and size Properties


-- RED: display of empty dictionary returns empty string
prop_displayEmpty :: Bool
prop_displayEmpty =
    displayDict (empty :: Dictionary Int String) == ""

-- RED: after inserting one entry display is not empty
prop_displayNonEmpty :: Int -> String -> Bool
prop_displayNonEmpty k v =
    displayDict (insert k v empty) /= ""

-- RED: empty dictionary has size 0
prop_sizeEmpty :: Bool
prop_sizeEmpty =
    sizeDict (empty :: Dictionary Int String) == 0

-- RED: inserting one entry increases size by 1
prop_sizeInsert :: Int -> String -> Bool
prop_sizeInsert k v =
    sizeDict (insert k v empty) == 1

-- RED: inserting duplicate key does not increase size
prop_sizeDuplicate :: Int -> String -> String -> Bool
prop_sizeDuplicate k v1 v2 =
    sizeDict (insert k v2 (insert k v1 empty)) == 1



-- Main: run all properties and save output to file


main :: IO ()
main = do
    out1  <- runQuickCheckForOutputText prop_insertLookup
    out2  <- runQuickCheckForOutputText prop_lookupEmpty
    out3  <- runQuickCheckForOutputText prop_insertOverwrite
    out4  <- runQuickCheckForOutputText prop_removeDelete
    out5  <- runQuickCheckForOutputText prop_countIfEmpty
    out6  <- runQuickCheckForOutputText prop_displayEmpty
    out7  <- runQuickCheckForOutputText prop_displayNonEmpty
    out8  <- runQuickCheckForOutputText prop_sizeEmpty
    out9  <- runQuickCheckForOutputText prop_sizeInsert
    out10 <- runQuickCheckForOutputText prop_sizeDuplicate
    let allOutput = concat [out1, out2, out3, out4, out5,
                            out6, out7, out8, out9, out10]
    writeFile "test/test-output-dictionary.txt" allOutput
    putStrLn allOutput