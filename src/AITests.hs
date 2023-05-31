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
  [greedyTest1, greedyTest2,
  bestOpponentHeuristicTest1, bestOpponentHeuristicTest2,
  nextMoveTest1,nextMoveTest2,
  heuristicTest1, heuristicTest2,
  nextRoundTest1, nextRoundTest2,
  evaluateStateTest,
  getPlayerTest1, getPlayerTest2
  ]


-- | Tests for 'greedy'.
greedyTest1 :: Test
greedyTest1 = Test "greedy 1" (assertEqual (greedy (State  
              (Turn Player1) (Nothing) (4,5) [[Piece Player1,
              Piece Player1,Piece Player1,Piece Player1],
              [Piece Player1,Piece Player1,Piece Player1,Empty],
              [Empty,Empty,Empty,Empty],[Empty,Piece Player2,Piece 
              Player2,Piece Player2],[Piece Player2,Piece Player2,
              Piece Player2,Piece Player2]] (Nothing, Nothing) 10)) 
              (Move Walk (Location 2 0) (Location 3 1) :: Move))

greedyTest2 :: Test
greedyTest2 = Test "greedy 2" (assertEqual (greedy (State  
              (Turn Player2) (Nothing) (4,5) [[Piece Player1,
              Piece Player1,Piece Player1,Piece Player1],[Piece 
              Player1,Piece Player1,Piece Player1,Empty],[Empty,
              Empty,Empty,Empty],[Empty,Piece Player2,Piece 
              Player2,Piece Player2],[Piece Player2,Piece Player2,
              Piece Player2,Piece Player2]] (Nothing, Nothing) 10)) 
              (Move Walk (Location 1 3) (Location 0 3) :: Move))


-- | Tests for 'bestOpponentHeuristic'.
bestOpponentHeuristicTest1 :: Test
bestOpponentHeuristicTest1 = Test "bestOpponentHeuristic 1" (assertEqual 
                             (bestOpponentHeuristic 2 Player1 (State  
                             (Turn Player1) (Nothing) (4,5) [[Piece Player1,
                             Piece Player1,Piece Player1,Piece Player1],
                             [Piece Player1,Piece Player1,Piece Player1,
                             Empty],[Empty,Empty,Empty,Empty],[Empty,
                             Piece Player2,Piece Player2,Piece Player2],
                             [Piece Player2,Piece Player2,Piece Player2,
                             Piece Player2]] (Nothing, Nothing) 10) ) 
                             (0 :: Int))

bestOpponentHeuristicTest2 :: Test
bestOpponentHeuristicTest2 = Test "bestOpponentHeuristic 2" (assertEqual 
                             (bestOpponentHeuristic 2 Player2 (State  
                             (Turn Player1) (Nothing) (4,5) [[Piece Player1,
                             Piece Player1,Piece Player1,Piece Player1],
                             [Piece Player1,Piece Player1,Piece Player1,
                             Empty],[Empty,Empty,Empty,Empty],[Empty,
                             Piece Player2,Piece Player2,Piece Player2],
                             [Piece Player2,Piece Player2,Piece Player2,
                             Piece Player2]] (Nothing, Nothing) 10)) 
                             (0 :: Int))


-- | Tests for 'nextMove'.
nextMoveTest1 :: Test
nextMoveTest1 = Test "nextMove 1" (assertEqual (nextMove (State  
                (Turn Player1) (Nothing) (4,5) [[Piece Player1,
                Piece Player1,Piece Player1,Piece Player1],[Piece 
                Player1,Piece Player1,Piece Player1,Empty],[Empty,
                Empty,Empty,Empty],[Empty,Piece Player2,Piece Player2,
                Piece Player2],[Piece Player2,Piece Player2,Piece 
                Player2,Piece Player2]] (Nothing, Nothing) 10) 2) 
                (Move Walk (Location 2 0) (Location 3 1) :: Move))

nextMoveTest2 :: Test
nextMoveTest2 = Test "nextMove 2" (assertEqual (nextMove (State  
                (Turn Player2) (Nothing) (4,5) [[Piece Player1,
                Piece Player1,Piece Player1,Piece Player1],[Piece 
                Player1,Piece Player1,Piece Player1,Empty],[Empty,
                Empty,Empty,Empty],[Empty,Piece Player2,Piece Player2,
                Piece Player2],[Piece Player2,Piece Player2,
                Piece Player2,Piece Player2]] (Nothing, Nothing) 10) 2) 
                (Move Walk (Location 1 3) (Location 0 3) :: Move))


-- | Tests for 'heuristic'.
heuristicTest1 :: Test
heuristicTest1 = Test "heuristic 1" (assertEqual (heuristic 2 Player2 
                 (State  (GameOver (Winner Player1)) (Nothing) (2,3) 
                 [[Piece Player1],[Piece Player1],[Piece Player2],
                 [Piece Player2],[Empty],[Piece Player1]] 
                 (Nothing, Nothing) 1)) (2 :: Int))

heuristicTest2 :: Test
heuristicTest2 = Test "heuristic 2" (assertEqual (heuristic 2 Player1 
                 (State  (Turn Player1) (Nothing) (4,5) [[Piece Player1,
                 Piece Player1,Piece Player1,Piece Player1],[Piece 
                 Player1,Piece Player1,Piece Player1,Empty],[Empty,
                 Empty,Empty,Empty],[Empty,Piece Player2,Piece Player2,
                 Piece Player2],[Piece Player2,Piece Player2,Piece 
                 Player2,Piece Player2]] (Nothing, Nothing) 10)) 
                 (-7 :: Int))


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
