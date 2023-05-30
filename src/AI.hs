{-# LANGUAGE ScopedTypeVariables #-}

{-|
Module      : AI
Description : AIs for KangaroosAndWombats
Copyright   : (c) 2023 Pratham Roy
License     : AllRightsReserved
-}
module AI where

import           KangaroosAndWombats
import           Data.List
import           Data.Maybe

-- | Type of AI functions you can choose to write.
data AIFunc
  = NoLookahead (GameState -> Move)
    -- ^ Simple AIs that do not need lookahead.
  | WithLookahead (GameState -> Int -> Move)
    -- ^ AIs that want to look ahead. The assignment framework will
    -- call the function over and over with increasing integer
    -- arguments @1, 2, 3, ...@ until your AI's time limit is up.

-- | The table of all AIs that your assignment provides. The AI named
-- "default" in this table is the one your tutor will dedicate most of
-- their attention to marking.
ais :: [(String, AIFunc)]
ais = [ ("FLM", NoLookahead firstLegalMove),
        ("default",NoLookahead greedy)
      ]

-- | A very simple AI, which picks the first move returned by the
-- 'legalMoves' function. AIs can rely on the 'legalMoves' list being
-- non-empty; if there were no legal moves, the framework would have
-- ended the game.
firstLegalMove :: GameState -> Move
firstLegalMove state = head (legalMoves state)


-- | A greedy algorithm implementation that uses a fixed lookahead depth.
greedy :: GameState -> Move
greedy state = nextMove state 2


-- | A heuristic function with lookahead.
heuristic :: Int -> Player -> GameState -> Int
heuristic depth player state
  | depth <= 0 = evaluateState player state
  | null moves = evaluateState player state 
  | otherwise = (bestOpponentHeuristic depth player state) - 
                 evaluateState player state
  where
    moves = legalMoves state


-- | A method that returns the heuristic value based on the defined 
-- game logic.
bestOpponentHeuristic :: Int -> Player -> GameState -> Int
bestOpponentHeuristic depth player state = maximum (map (\nextState -> 
                                     heuristic (depth - 1) 
                                     (otherPlayer player) nextState) (map 
                                     (\move -> fromJust (applyMove 
                                     COMP1100 move state)) moves))
    where
      moves = legalMoves state


-- | Evaluates the game state based on the number of pieces for the player.
evaluateState :: Player -> GameState -> Int
evaluateState player state = case player of
  Player1 -> fst (countPieces state)
  Player2 -> snd (countPieces state)


-- | Chooses the move with the highest heuristic value.
nextMove :: GameState -> Int -> Move
nextMove state depth = snd $ maximumBy (\(h1, _) (h2, _) -> 
                       compare h1 h2) moves
  where
    moves = [(heuristic depth (getPlayer state) nextState, move) | 
            (Just nextState, move) <- nextRound state (legalMoves state)]


-- | Generates a list of tuples where each tuple represents a possible 
-- resulting game state and the corresponding move.
nextRound :: GameState -> [Move] -> [((Maybe GameState),Move)]
nextRound state list = case list of
  [] -> []
  x:xs ->[((applyMove COMP1100 x state),x)] ++ (nextRound state xs)

-- | Returns the current player based on the given game state.
getPlayer :: GameState -> Player
getPlayer state = case (turn state) of
  Turn a -> a
  _ -> Player2
