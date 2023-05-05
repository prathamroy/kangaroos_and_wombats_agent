module Dragons.TestMain where

import AITests
import KangaroosAndWombatsTests
import Testing

allTests :: Test
allTests = TestGroup "All Tests"
  [ kangaroosAndWombatsTests,
    aiTests
  ]

testMain :: IO ()
testMain = runTests allTests
