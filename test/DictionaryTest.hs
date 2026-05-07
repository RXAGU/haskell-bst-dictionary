import Test.QuickCheck
import Test.QuickCheck.Test
import Dictionary

runQuickCheckForOutputText :: Testable prop => prop -> IO String
runQuickCheckForOutputText prop = do
    testResult <- quickCheckResult prop
    let testOutput = output testResult
    return testOutput



-- CYCLE 9: Basic Dictionary Properties


prop_insertLookup :: Int -> String -> Bool
prop_insertLookup k v =
    lookupDict k (insert k v empty) == Just v

prop_lookupEmpty :: Int -> Bool
prop_lookupEmpty k =
    lookupDict k (empty :: Dictionary Int String) == Nothing

prop_insertOverwrite :: Int -> String -> String -> Bool
prop_insertOverwrite k v1 v2 =
    lookupDict k (insert k v2 (insert k v1 empty)) == Just v2

prop_removeDelete :: Int -> String -> Bool
prop_removeDelete k v =
    lookupDict k (remove k (insert k v empty)) == Nothing

prop_countIfEmpty :: Bool
prop_countIfEmpty =
    countIf (\k v -> True) (empty :: Dictionary Int String) == 0



-- CYCLE 10: displayDict and sizeDict Properties


prop_displayEmpty :: Bool
prop_displayEmpty =
    displayDict (empty :: Dictionary Int String) == ""

prop_displayNonEmpty :: Int -> String -> Bool
prop_displayNonEmpty k v =
    displayDict (insert k v empty) /= ""

prop_sizeEmpty :: Bool
prop_sizeEmpty =
    sizeDict (empty :: Dictionary Int String) == 0

prop_sizeInsert :: Int -> String -> Bool
prop_sizeInsert k v =
    sizeDict (insert k v empty) == 1

prop_sizeDuplicate :: Int -> String -> String -> Bool
prop_sizeDuplicate k v1 v2 =
    sizeDict (insert k v2 (insert k v1 empty)) == 1



-- CYCLE 11: Abstract remove and memberDict Properties


prop_removeSizeDecreases :: Int -> String -> Bool
prop_removeSizeDecreases k v =
    sizeDict (remove k (insert k v empty)) == 0

prop_removeNonExistent :: Int -> String -> Int -> Property
prop_removeNonExistent k v k2 =
    k /= k2 ==>
    sizeDict (remove k2 (insert k v empty)) == 1

prop_removeIsolation :: Int -> Int -> String -> String -> Property
prop_removeIsolation k1 k2 v1 v2 =
    k1 /= k2 ==>
    lookupDict k1 (remove k2 (insert k2 v2 (insert k1 v1 empty))) == Just v1

prop_memberExists :: Int -> String -> Bool
prop_memberExists k v =
    memberDict k (insert k v empty) == True

prop_memberEmpty :: Int -> Bool
prop_memberEmpty k =
    memberDict k (empty :: Dictionary Int String) == False



-- CYCLE 12: Abstract countIf Properties


-- RED: countIf with always-true predicate equals sizeDict
prop_countIfAllEqualsSize :: Int -> String -> Bool
prop_countIfAllEqualsSize k v =
    countIf (\_ _ -> True) (insert k v empty) == sizeDict (insert k v empty)

-- RED: countIf with always-false predicate returns 0
prop_countIfNoneZero :: Int -> String -> Bool
prop_countIfNoneZero k v =
    countIf (\_ _ -> False) (insert k v empty) == 0

-- RED: countIf counts only matching entries
prop_countIfSpecific :: Int -> String -> Bool
prop_countIfSpecific k v =
    countIf (\k2 _ -> k2 == k) (insert k v empty) == 1

-- RED: keysDict returns empty list for empty dictionary
prop_keysDictEmpty :: Bool
prop_keysDictEmpty =
    keysDict (empty :: Dictionary Int String) == []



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
    out11 <- runQuickCheckForOutputText prop_removeSizeDecreases
    out12 <- runQuickCheckForOutputText prop_removeNonExistent
    out13 <- runQuickCheckForOutputText prop_removeIsolation
    out14 <- runQuickCheckForOutputText prop_memberExists
    out15 <- runQuickCheckForOutputText prop_memberEmpty
    out16 <- runQuickCheckForOutputText prop_countIfAllEqualsSize
    out17 <- runQuickCheckForOutputText prop_countIfNoneZero
    out18 <- runQuickCheckForOutputText prop_countIfSpecific
    out19 <- runQuickCheckForOutputText prop_keysDictEmpty
    let allOutput = concat [out1,  out2,  out3,  out4,  out5,
                        out6,  out7,  out8,  out9,  out10,
                        out11, out12, out13, out14, out15,
                        out16, out17, out18, out19]
    writeFile "test/test-output-dictionary.txt" allOutput
    putStrLn allOutput