{-|
Module      : AITests
Description : Tests for your AI functions
Copyright   : (c) 2023 Pratham Roy
License     : AllRightsReserved
-}
module AITests where

import           AI
import           KangaroosAndWombats
import           Testing


aiTests :: Test
aiTests = TestGroup "AI"
  [nextRoundTest1, nextRoundTest2,
  evaluateStateTest,
  getPlayerTest1, getPlayerTest2
  ]

{-
greedyTest1, greedyTest2
  ,heuristicTest1, heuristicTest2 
  ,nextMoveTest1,nextMoveTest2


-- | Tests for 'greedy'
greedyTest1 :: Test
greedyTest1 = Test "greedy 1" (assertEqual () ( :: Move))

greedyTest2 :: Test
greedyTest2 = Test "greedy 2" (assertEqual () ( :: Move))


-- | Tests for 'heuristic'
heuristicTest1 :: Test
heuristicTest1 = Test "heuristic 1" (assertEqual () ( :: Int))

heuristicTest2 :: Test
heuristicTest2 = Test "heuristic 2" (assertEqual () ( :: Int))


-- | Tests for 'bestOpponentHeuristic'
bestOpponentHeuristic1 :: Test
bestOpponentHeuristic1 = Test "bestOpponentHeuristic 1" (assertEqual () ( :: Int))

bestOpponentHeuristic2 :: Test
bestOpponentHeuristic2 = Test "bestOpponentHeuristic 2" (assertEqual () ( :: Int))


-- | Tests for 'nextMove'
nextMoveTest1 :: Test
nextMoveTest1 = Test "nextMove 1" (assertEqual () ( :: Player))

nextMoveTest2 :: Test
nextMoveTest2 = Test "nextMove 2" (assertEqual () ( :: Player))
-}


-- | Tests for 'nextRound'.
nextRoundTest1 :: Test
nextRoundTest1 = Test "nextRound 1" (assertEqual (nextRound 
                 (State  (Turn Player1) (Just (Captor (Location 1 3)))
                 (1,5) [[Empty],[Piece Player1],[Empty],[Empty],
                 [Piece Player2]] (Just (Move Walk (Location 1 2) 
                 (Location 1 3)), Just (Move Walk (Location 1 4) 
                 (Location 1 5))) 2) [Move Walk (Location 1 1) 
                 (Location 1 2), Move Jump (Location 1 2) 
                 (Location 1 4)]) ([(Nothing,Move Walk (Location 1 1) 
                 (Location 1 2)),(Nothing,Move Jump (Location 1 2) 
                 (Location 1 4))] :: [((Maybe GameState),Move)]))

nextRoundTest2 :: Test
nextRoundTest2 = Test "nextRound 2" (assertEqual (nextRound (State  
                 (Turn Player1) (Just (Captor (Location 1 3))) (1,5) 
                 [[Empty],[Piece Player1],[Empty],[Empty],[Piece Player2]]
                 (Just (Move Walk (Location 1 2) (Location 1 3)), Just 
                 (Move Walk (Location 1 4) (Location 1 5))) 2) [Move Walk 
                 (Location 1 1) (Location 1 2)]) ([(Nothing,Move Walk 
                 (Location 1 1) (Location 1 2))] :: 
                 [((Maybe GameState),Move)]))


-- | Test for 'evaluateState'.
evaluateStateTest :: Test
evaluateStateTest = Test "evaluateState 1" (assertEqual (evaluateState 
                    Player1 (State  (Turn Player1) (Just (Captor 
                    (Location 1 3))) (1,5) [[Empty],[Piece Player1],
                    [Empty],[Empty],[Piece Player2]] (Just (Move Walk 
                    (Location 1 2) (Location 1 3)), Just (Move Walk 
                    (Location 1 4) (Location 1 5))) 2)) (1 :: Int))


-- | Tests for 'getPlayer'.
getPlayerTest1 :: Test
getPlayerTest1 = Test "getPlayer 1" (assertEqual (getPlayer (State  
                 (GameOver (Winner Player1)) (Just (Captor (Location 1 3))) 
                 (1,5) [[Empty],[Piece Player1],[Empty],[Empty],
                 [Piece Player2]] (Just (Move Walk (Location 1 2) 
                 (Location 1 3)), Just (Move Walk (Location 1 4) 
                 (Location 1 5))) 2)) (Player2 :: Player))

getPlayerTest2 :: Test
getPlayerTest2 = Test "getPlayer 2" (assertEqual (getPlayer (State  
                 (Turn Player2) (Just (Captor (Location 1 3))) (1,5) 
                 [[Empty],[Piece Player1],[Empty],[Empty],[Piece Player2]]
                  (Just (Move Walk (Location 1 2) (Location 1 3)), 
                  Just (Move Walk (Location 1 4) (Location 1 5))) 2)) 
                  (Player2 :: Player))
