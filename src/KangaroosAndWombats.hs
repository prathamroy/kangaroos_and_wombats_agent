{-|
Module      : KangaroosAndWombats
Description : The logic and rules of the Kangaroos And Wombats board game
Copyright   : (c) 2023 The Australian National University
License     : AllRightsReserved

This module contains the data types, rules, and logic for the
Kangaroos And Wombats game. You should skim through the functions and look
at the type signatures.

You don't need to understand how the code in this file works
in order to complete the assignment, but it will be necessary
to understand what some of the functions in this file do
so that you can use them in your code in AI.hs. In particular
you should look out for functions that update the game state.

You are welcome to ask questions about the code in this
module in public posts on Ed.
-}
module KangaroosAndWombats where

import           Control.DeepSeq
import           Data.Foldable
import           GHC.Generics    (Generic)

-- | There are slightly differing rules between courses.
-- In a few functions, we will differentiate between them
-- by adding the course as an argument.
data Course = COMP1100 | COMP1130

-- | The game state contains
--   1. The current turn state
--   2. Whether or not a captor is in the middle of their successive jumps.
--   3. The board dimensions.
--   4. The Board (matrix of all nodes/squares).
--   5. A tuple containing the last Walk moves of (player1, player2).
--   6. An Int representing the numebr of Walks in a row
--      (when the limit is hit here, the game ends in a draw).
data GameState = 
  State Turn (Maybe Captor) (Int, Int) Board (Maybe Move, Maybe Move) Int
  deriving (Eq, Show)

-- | It is either a player's turn, or the game is over.
data Turn = Turn Player | GameOver Outcome deriving (Eq, Show)


data Player
  = Player1 -- ^ Kangaroos
  | Player2 -- ^ Wombats
  deriving (Eq, Show)

-- | A Piece is a captor if it successfully makes a jump move.
data Captor = Captor Location
  deriving (Eq, Show)

data Outcome = Winner Player | Draw deriving (Eq, Show)

-- | A location on the board is an X then a Y coordinate.
data Location = Location Int Int
    deriving (Eq, Generic, NFData, Show)

-- | A 'Board' always consists of 'gameHeight' rows, each of length
-- 'gameWidth'. The top-left corner is 'Location' 0 0.
type Board = [[Square]]

-- | A square on the board.
data Square
  = Piece Player -- ^ Occupied by a player's piece.
  | Empty -- ^ Empty space.
  deriving (Eq, Show)

turn :: GameState -> Turn
turn (State trn _ _ _ _ _) = trn

-- | Given a function to update a Turn, update a whole GameState
adjustTurn :: (Turn -> Turn) -> GameState -> GameState
adjustTurn f (State trn cap bnds brd history walks) = 
  State (f trn) cap bnds brd history walks

-- | Given a Turn, set Turn in a GameState to that value.
setTurn :: Turn -> GameState -> GameState
setTurn trn = adjustTurn (\_ -> trn)

bounds :: GameState -> (Int, Int)
bounds (State _ _ bnds _ _ _) = bnds

board :: GameState -> Board
board (State _ _ _ brd _ _) = brd

setBoard :: Board -> GameState -> GameState
setBoard brd (State trn cap bnds _ history walks) = 
  State trn cap bnds brd history walks

-- | Given two random numbers x and y, and a board (colummns, rows)
-- initialise the gamestate, filling the first two and last two rows
-- with Kangaroos and Wombats respectively except for positions (x, y)
-- and positions (y, x) on the board, which are left blank.
initialState :: Course -> Int -> Int -> (Int, Int) -> GameState
initialState course x y (c',r') = finishedSetup
  where
    c :: Int
    c = case course of
          COMP1100 -> c'
          COMP1130 -> c' + 2

    r :: Int
    r = case course of
          COMP1100 -> r'
          COMP1130 -> r' + 2

    finishedSetup :: GameState
    finishedSetup = -- removes a wombat at the mirror diagonal
      adjustSquareAt (Location (c - x - 1) (r - y - 1)) mtsq removeARoo

    removeARoo :: GameState
    removeARoo =
      adjustSquareAt (Location x y) mtsq fullstate

    -- empty square
    mtsq :: Square -> Square
    mtsq _ = Empty

    fullstate :: GameState
    fullstate = 
      State (Turn Player1) Nothing (c,r) blocks (Nothing, Nothing) 0
    
    blocks :: Board
    blocks = kangaroos ++ middle ++ wombats
    
    wombats :: Board
    wombats = replicate 2 (replicate c (Piece Player2))

    kangaroos :: Board
    kangaroos = replicate 2 (replicate c (Piece Player1))
    
    middle :: Board
    middle = replicate (r - 4) (replicate c Empty)

otherPlayer :: Player -> Player
otherPlayer p = case p of
  Player1 -> Player2
  Player2 -> Player1

-- | Apply integer operations between Locations.
operate :: (Int -> Int -> Int) -> Location -> Location -> Location
operate op (Location x y) (Location x' y') = Location (x `op` x') (y `op` y') 

-- | Is the 'Location' on our board?
onBoard :: GameState -> Location -> Bool
onBoard state (Location x y) = x >= 0 && x < w && y >= 0 && y < h
  where (w, h) = bounds state

-- | Given a GameState and a Location, 'get' the Square at that location
-- if the Location is valid for that GameState. 
get :: GameState -> Location -> Maybe Square
get state (Location x y)
  | onBoard state (Location x y) = Just (board state !! y !! x)
  | otherwise = Nothing

-- | Given a Location and a function that adjusts a square,
-- adjust a GameState to change the square at that location as
-- specified. 
adjustSquareAt :: Location -> (Square -> Square) -> GameState -> GameState
adjustSquareAt loc@(Location x y) adjust state = case get state loc of
  Nothing -> state
  Just square -> state'
    where
      state' :: GameState
      state' = setBoard newBoard state

      newBoard :: Board
      newBoard = beforeRows ++ changedRow:afterRows

      changedRow :: [Square]
      changedRow = beforeSquares ++ adjust square:afterSquares

      beforeSquares :: [Square]
      beforeSquares = fst $ splitAt x changingRow

      afterSquares :: [Square]
      afterSquares = 
        case (snd $ splitAt x changingRow) of
          [] -> []
          (_ : xs) -> xs

      beforeRows :: [[Square]]
      beforeRows = fst $ splitAt y (board state)

      changingRow :: [Square]
      changingRow = 
        case (snd $ splitAt y (board state)) of
          [] -> []
          (row : _) -> row

      afterRows :: [[Square]]
      afterRows = 
        case (snd $ splitAt y (board state)) of
          [] -> []
          (_ : xss) -> xss
          
setSquare :: Location -> Square -> GameState -> GameState
setSquare loc s = adjustSquareAt loc (const s)

clearSquare :: Location -> GameState -> GameState
clearSquare loc = setSquare loc Empty

setCaptor :: Captor -> GameState -> GameState
setCaptor c (State trn _ dims brd history walks) = 
  State trn (Just c) dims brd history walks

clearCaptor :: GameState -> GameState
clearCaptor (State trn _ dims brd history walks) = 
  State trn Nothing dims brd history walks

-- | filter neighbourhood of a given location with this predicate
-- to get the half of the neighbours that are either right of or
-- directly below the given point.
half :: Location -> Location -> Bool
half (Location x y) (Location x' y') = x < x' || (x == x' && y > y')

-- | Given a GameState and a Location, return all the Locations
-- adjacent to that Location in the given GameState, i.e
-- [Location 0 0, Location 1 0, Location 2 0, Location 1 0]
neighbourhood :: GameState -> Location -> [Location]
neighbourhood state loc = 
  case state of
    (State _ _ dimensions _ _ _)
      | fst (missingEdges dimensions loc) ->
          snd (missingEdges dimensions loc)
      | otherwise -> filter (onBoard state) (map (operate (+) loc) directions)
        where
            directions :: [Location]
            directions = [ Location (-1) 1   , Location 0 1   , Location 1 1
                         , Location (-1) 0                    , Location 1 0
                         , Location (-1) (-1), Location 0 (-1), Location 1 (-1)
                         ]

-- Given the dimensions of the board, configure the neighbourhoods
-- for the nodes with missing edges in the standard K&W game config.
--
-- This is grossly inelegant and my programming license should be revoked,
-- but we're short on time and this has minimal impact on the structure
-- of the rest of the code.
-- The tuple here is a bit strange, but it saves me guarding
-- through all these guards twice. Really we should redesign this 
-- properly by representing the board as a graph via adjacency matrices
-- or adjacency lists.
missingEdges :: (Int, Int) -> Location -> (Bool, [Location])
missingEdges (c, r) (Location x y)
  -- top left corner
  | x == 0 && y == 0 = (True, [Location 1 0])
  -- top right corner
  | x == (c - 1) && y == 0 = (True, [Location (c - 2) 0])
  -- botton left corner
  | x == 0 && y == (r - 1) = (True, [Location 1 (r - 1)])
  -- bottom right corner
  | x == (c - 1) && y == (r - 1) = 
    (True, [Location (c - 2) (r - 1)])
  -- south of top left
  | x == 0 && y == 1 = 
    (True, [Location 1 0, Location 1 1, Location 1 2, Location 0 2])
  -- south of top right
  | x == (c - 1) && y == 1 = 
    (True, [Location (c - 1) 2, Location (c - 2) 2, 
            Location (c - 2) 1, Location (c -2) 0])
  -- north of bottom left
  | x == 0 && y == (r - 2) = 
    (True, [Location 0 (r - 3), Location 1 (r - 3),
            Location 1 (r - 2), Location 1 (r - 1)])
  -- north of bottom right
  | x == (c - 1) && y == (r - 2) = 
    (True, [Location (c - 2) (r - 1), Location (c - 2) (r - 2),
            Location (c - 2) (r - 3), Location (c - 1) (r - 3)])
  -- south east of top left corner
  | x == 1 && y == 1 =
    (True, [              Location 1 0, Location 2 0, 
            Location 0 1,               Location 2 1,
            Location 0 2, Location 1 2, Location 2 2])
  -- south west of top right corner
  | x == (c - 2) && y == 1 =
    (True, [Location (c - 3) 0, Location (c - 2) 0, 
            Location (c - 3) 1,                     Location (c - 1) 1,
            Location (c - 3) 2, Location (c - 2) 2, Location (c - 1) 2])
  -- north east of bottom left corner
  | x == 1 && y == (r - 2) =
    (True, [Location 0 (r - 3), Location 1 (r - 3), Location 2 (r - 3),
            Location 0 (r - 2),                     Location 2 (r - 2),
                                Location 1 (r - 1), Location 2 (r - 1)])
  -- north west of bottom right corner
  | x == (c - 2) && y == (r - 2) =
    (True, [Location (c - 3) (r - 3), Location (c - 2) (r - 3), 
              Location (c - 1) (r - 3), -- wrapping NE of node here.
            Location (c - 3) (r - 2),            Location (c - 1) (r - 2),
            Location (c - 3) (r - 1), Location (c - 2) (r - 1)])
  -- other cases are calculated in neighbourhood
  | otherwise = (False, [])


-- | Given a type of Square and a GameState, return the Locations of each
-- of those squares in the given gameState.
locationsOf :: Square -> GameState -> [Location]
locationsOf square state = snd (foldl' go (Location 0 0, []) (concat (board state)))
    where
        go (location, matches) square' = (next location
            , if square == square' then location:matches else matches)
        
        next loc
          | onBoard state loc' = loc'
          | otherwise = operate (+) loc' (Location (-w) 1)
          where loc' = operate (+) (Location 1 0) loc

        (w, _) = bounds state

-- | Kangaroos And Wombats has two main move types.
--   1. A Walk, which moves a piece into an adjacent free space.
--   2. A Jump, which moves a piece into a free space -over-
--      adjacent enemy piece. 
--      * If a jump can be taken it must be.
--      * If multiple jumps can be taken, players are free to choose.
--      * Jumps are made successively until no more can be made.
data Move = Move MoveType Location Location
         deriving (Eq, Generic, NFData, Show)

data MoveType = Walk | Jump
   deriving (Eq, Generic, NFData, Show)

moveFrom :: Move -> Maybe Location
moveFrom (Move _ from _) = Just from

moveTo :: Move -> Maybe Location
moveTo (Move _ _ to) = Just to

setLastMove :: Move -> GameState -> GameState
setLastMove move state =
  case state of
    State trn cap dims brd (p1move, p2move) walks -> 
      case trn of
        Turn Player1 -> State trn cap dims brd (Just move, p2move) walks
        Turn Player2 -> State trn cap dims brd (p1move, Just move) walks
        _ -> state

-- | Only apply a move if it is valid.
applyMove :: Course -> Move -> GameState -> Maybe GameState
applyMove course move state
  | validateMove course state move = 
      fmap (nextTurn move) (makeMove move state)
  | otherwise = Nothing

-- | Check whether a Move is legal in a given GameState.
validateMove :: Course -> GameState -> Move -> Bool
validateMove _ state move = move `elem` legalMoves state


-- | increase the number of successive walks if necessary, reset them
--   to zero.
checkWalks :: Move -> GameState -> GameState
checkWalks move state =
  case move of
    Move Walk _ _ -> succCount state
    _ -> zeroCount state

  where
  succCount :: GameState -> GameState
  succCount s =
    case s of
      (State trn cap dims brd hstry walks) ->
        (State trn cap dims brd hstry (walks + 1))

  zeroCount :: GameState -> GameState
  zeroCount s =
    case s of
      (State trn cap dims brd history _) ->
        State trn cap dims brd history 0
          

-- | Given a Move and a GameState, make that move in the GameState.
-- Note that this function does not check the validity of the input Move
-- with respect to the input GameState, nor does it update the turn.
makeMove :: Move -> GameState -> Maybe GameState
makeMove move state =
  case turn state of
     Turn player ->  
       case move of
          Move moveType from to -> 
              Just . eat .
              setSquare to (Piece player) .
              clearSquare from $ state
            where
              eat :: GameState -> GameState
              eat = 
                case moveType of
                  Walk -> (checkWalks move) . (setLastMove move)
                  Jump -> (checkWalks move) 
                            . (setLastMove move) 
                            . (clearSquare loc) 
                            . (setCaptor (Captor to))
              
              loc :: Location
              loc = 
                case (from, to) of
                  (Location x y, Location x' y')
                    | x > x' && y > y' -> Location (x - 1) (y - 1)
                    | x < x' && y < y' -> Location (x + 1) (y + 1)
                    | x > x' && y < y' -> Location (x - 1) (y + 1)
                    | x < x' && y > y' -> Location (x + 1) (y - 1)
                    | x > x' && y == y' -> Location (x - 1) y
                    | x < x' && y == y' -> Location (x + 1) y
                    | x == x' && y < y' -> Location x (y + 1)
                    | x == x' && y > y' -> Location x (y - 1)
                    | otherwise -> from
     _ -> Nothing

-- | Set the next turn in the game state:
--
-- 1. If the number of successive walks exceeds the dimension of the board
--    draw the game.
-- 2. If a current jumping piece has more jumps, it may make them.
--    (This does not end the turn, rather they take an 'extra' turn.)
-- 3. If the other player can move, it is their turn.
-- 4. If the other player cannot, the game is over; the current player wins. 
nextTurn :: Move -> GameState -> GameState
nextTurn move state
  | tooManyWalks state = 
    case state of
      (State _ cap dim brd hstry walks) -> 
        (State (GameOver Draw) cap dim brd hstry walks)
  | otherwise =
    case state of
      (State (Turn p) (Just (Captor _)) dim brd hstry walks) -> 
        case (legalMoves state) of
          [] -> nextTurn move (State (Turn p) Nothing dim brd hstry walks)
          (_ : _) -> state
      (State (Turn p) Nothing dim brd hstry walks) -> 
        case (legalMoves 
            (State (Turn (otherPlayer p)) Nothing dim brd hstry walks)) of
          [] -> State (GameOver (Winner p)) Nothing dim brd hstry walks
          (_ : _) -> State (Turn (otherPlayer p)) Nothing dim brd hstry walks
      _ -> state    
    where
      tooManyWalks :: GameState -> Bool
      tooManyWalks s =
        case s of
          (State _ _ dims _ _ walks) -> walks > (fst dims * snd dims)

-- | Given a GameState, what moves are possible?
-- This list will be empty only if the game is over,
-- OR if there is an active captor that can make no
-- legal captures. 
legalMoves :: GameState -> [Move]
legalMoves state =
  case state of
    (State (GameOver _) _ _ _ _ _) -> []
    (State (Turn _) (Just (Captor loc)) _ _ _ _) -> moreJumps
      where
        moreJumps :: [Move]
        moreJumps = filter jumpTest (possibleCaptures state)

        jumpTest :: Move -> Bool
        jumpTest (Move Jump from _) = from == loc
        jumpTest _ = False

    (State (Turn player) Nothing _ _ _ _) -> 
      case (possibleCaptures state) of
        [] -> filter (not . lastMove) (moves player)
        _ -> possibleCaptures state

    where
      lastMove :: Move -> Bool
      lastMove (Move _ from to) = 
        case state of
          State (Turn Player1) _ _ _ (Just (Move _ from' to'), _ ) _ ->
            from == to' && to == from'      
          State (Turn Player2) _ _ _ (_, Just (Move _ from' to')) _ -> 
            from == to' && to == from'
          _ -> False

      moves :: Player -> [Move]
      moves p = 
        concatMap 
          (\from -> map (Move Walk from)  
             (filter ((Just Empty ==) . get state) (neighbourhood state from)))
             (locationsOf (Piece p) state)


validJumpDirection :: Location -> Location -> Location -> Bool
validJumpDirection me enemy neighbour = 
  case (operate (+) delta1 delta2) of
    Location 0 0 -> True
    _            -> False
  where
    delta1 :: Location
    delta1 = operate (-) enemy me

    delta2 :: Location
    delta2 = operate (-) enemy neighbour

-- get all possible captures that could be made
possibleCaptures :: GameState -> [Move]
possibleCaptures state = 
  case state of
    (State (GameOver _) _ _ _ _ _) -> []
    (State (Turn p) _ _ _ _ _) -> jumps
      where
      -- locations of all player's pieces
      playerPieces :: [Location]
      playerPieces = locationsOf (Piece p) state

      -- get the neighbours of a location
      neighbours :: Location -> [Location]
      neighbours loc = neighbourhood state loc
 
      -- given a location, get the neighbours that are enemies.
      enemyNeighbours :: Location -> [Location]
      enemyNeighbours loc = 
        filter ((Just (Piece (otherPlayer p)) ==) . get state) (neighbours loc)

      -- for all player pieces associate with that piece, a list of
      -- enemy neighbours.
      adjacents :: [(Location, [Location])]
      adjacents = map (\x -> (x, enemyNeighbours x)) playerPieces

      -- for all enemy neighbours, associate with that neighbour its 
      -- list of neighbours.
      neighbourEnemyNeighbours :: [(Location, [(Location, [Location])])]
      neighbourEnemyNeighbours = 
        map (\(me, ns) -> (me, map (\n -> (n, neighbours n)) ns)) adjacents

      -- filter the enemy neighbour lists by empty squares.
      -- this gives us an list of 
      -- (me, (my neighbouring enemies, those enemies' neighbouring blanks))
      -- this is to ease the calculation for valid jump directions.
      enemyBlankNeighbours :: [(Location, [(Location, [Location])])]
      enemyBlankNeighbours = 
        map 
          (\(me, enemies) -> 
            (me, map (\(enemy, ns) -> 
              (enemy, filter ((Just Empty ==) . get state) ns)) enemies))
          neighbourEnemyNeighbours

      -- check that blank neighbours are in-line with our original piece
      jumps :: [Move]
      jumps = 
            map (\(from, to) -> Move Jump from to) $
            concat $ map (\(me, enemylist) -> 
            concat $ map (\(enemy, blanklist) -> 
              map (\x -> (me, x)) $
              filter (\blank -> validJumpDirection me enemy blank) blanklist)
            enemylist)
           enemyBlankNeighbours

-- | Give a simple score of the GameState. This is only used
-- in the UI, but is included in this file so that it can be accessed
-- in AI.hs if you wish to use it. 
countPieces :: GameState -> (Int, Int)
countPieces st = foldl' count (0, 0) (concat (board st))
  where
    count :: (Int, Int) -> Square -> (Int, Int)
    count (p1,p2) sq = case sq of
      Piece Player1 -> (p1 + 1, p2)
      Piece Player2 -> (p1, p2 + 1)
      _             -> (p1, p2)
