{-|
Module      : KangaroosAndWombatsTests
Description : Tests for the Kangaroos And Wombats game
Copyright   : (c) 2023 The Australian National University
License     : AllRightsReserved
-}
module KangaroosAndWombatsTests where

import           KangaroosAndWombats
import           Dragons.KangaroosAndWombats      ()
import           Testing

kangaroosAndWombatsTests :: Test
kangaroosAndWombatsTests = TestGroup "KangaroosAndWomabts" 
   [ initialStateTests COMP1100 0 0 (4, 5) 
   , legalMovesTests
   , countPiecesTests
   , applyMoveTests
   ]

boardWidths :: GameState -> [Int]
boardWidths = map length . board

initialStateTests :: Course -> Int -> Int -> (Int, Int) -> Test
initialStateTests course x y (a,b) = TestGroup "initialState"
  [ Test "Correct Height"
      (assertEqual (length (board testState)) b)
  , Test "Correct Widths"
      (assertEqual (boardWidths testState) (replicate (b) (a)))
  , Test "Equal Numbers of Pieces"
       (assertEqual 
       (length . filter (== Piece Player1) . concat . board $ testState)
       (length . filter (== Piece Player2) . concat . board $ testState))
  ]
  where testState = initialState course x y (a,b)

legalMovesTests :: Test
legalMovesTests = TestGroup "legalMoves"
  [ Test "on intialState"
      (assertEqual (legalMoves (initialState COMP1100 0 0 (4, 5)))
        -- Approaches
        [ Move Walk (Location 3 1) (Location 3 2)
        , Move Walk (Location 3 1) (Location 2 2)
        , Move Walk (Location 2 1) (Location 1 2)
        , Move Walk (Location 2 1) (Location 2 2)
        , Move Walk (Location 2 1) (Location 3 2) 
        , Move Walk (Location 1 1) (Location 0 2) 
        , Move Walk (Location 1 1) (Location 1 2) 
        , Move Walk (Location 1 1) (Location 2 2) 
        , Move Walk (Location 0 1) (Location 1 2)
        , Move Walk (Location 0 1) (Location 0 2)
        , Move Walk (Location 1 0) (Location 0 0)
        ])
  ]

countPiecesTests :: Test
countPiecesTests = TestGroup "countPieces"
   [ Test "on ordinary board"
       (assertEqual 
         (countPieces (State (Turn Player1) Nothing (4, 5) testBoard 
           (Nothing, Nothing) 0))
         (7, 7))
   ]

-- | A small example board
testBoard :: Board
testBoard = toBoard
  [
-- ABCDE
  "xxx ", -- 0
  "xxxx", -- 1
  "    ", -- 2
  "oooo", -- 3
  " ooo"  -- 4
  ]

-- | B1 to B2
testBoard' :: Board
testBoard' = toBoard
  [
-- ABCDE
  "xxx ", -- 0
  "x xx", -- 1
  " x  ", -- 2
  "oooo", -- 3
  " ooo"  -- 4
  ]

-- | B3 to B1
testBoard'' :: Board
testBoard'' = toBoard
  [
-- ABCDE
  "xxx ", -- 0
  "xoxx", -- 1
  "    ", -- 2
  "o oo", -- 3
  " ooo"  -- 4
  ]

toBoard :: [String] -> Board
toBoard = (map . map) parsePiece
  where
   parsePiece c = case c of
    ' ' -> Empty
    'x' -> Piece Player1
    'o' -> Piece Player2
    _   -> error ("parsePiece: " ++ show c ++ "is not a piece.")

applyMoveTests :: Test
applyMoveTests = TestGroup "applyMove" $ concat
  [ [ Test "first move, walking. turn changing"
        (assertEqual
          (applyMove COMP1100
            (Move Walk (Location 1 1) (Location 1 2))
            (State (Turn Player1) Nothing (4, 5) testBoard 
              (Nothing, Nothing) 0))
          (Just 
            (State (Turn Player2) Nothing (4, 5) testBoard'
              (Just (Move Walk (Location 1 1) (Location 1 2)), Nothing) 1)))
    ], 
    [ Test "second player, first move, jump, turn changing, captor update"
        (assertEqual
          (applyMove COMP1100
            (Move Jump (Location 1 3) (Location 1 1))
            (State (Turn Player2) Nothing (4, 5) testBoard'
              (Just (Move Walk (Location 1 1) (Location 1 2)), Nothing) 1))
            (Just (State (Turn Player1) Nothing (4, 5)
            testBoard'' (Just (Move Walk (Location 1 1) (Location 1 2)),
                         Just (Move Jump (Location 1 3) (Location 1 1))) 0)))

    ]
  ]  


