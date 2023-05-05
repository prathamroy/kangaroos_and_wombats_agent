{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}

{-|
Module      : Dragons.KangaroosAndWombats.Codeworld
Description : CodeWorld interface for the Kangaroos And Wombats game
Copyright   : (c) 2023 The Australian National University
License     : AllRightsReserved
-}
module Dragons.KangaroosAndWombats.CodeWorld where

import           KangaroosAndWombats
import           CodeWorld
import           Data.List
import           Data.Maybe
import           Data.Text (Text)
import qualified Data.Text as T
import           Dragons.KangaroosAndWombats ()
import           Dragons.Game
import           Dragons.Game.UI.CodeWorld as UI

-- | Our UI-specific state.
data UIModel
  = Idle
    -- ^ Waiting for something interesting to happen (AI move, network
    -- move, etc.).
  | SelectPiece
    -- ^ Player needs to choose a piece to move
  | MovePiece Location Bool
    -- ^ Player needs to choose a square to move to.
  deriving (Eq, Show)

-- | Most events CodeWorld sends to us are uninteresting, so we parse
-- down into this structure.
data SimpleEvent
  = Esc
  | ClickLocation Location
  | SetMoveType MoveType
  deriving (Eq, Show)

codeWorldUI :: GameConfig GameState Move -> IO (GameUI GameState Move)
codeWorldUI config = UI.codeWorldUI config $ CodeWorldUI
  { cwInitialModel = Idle
  , cwView = view
  , cwUpdate = update
  }

-- | Render the whole scene as a 'Picture'.
view :: UIMode Move -> GameState -> UIModel -> Picture
view mode state model = pictures
  [ drawModeText mode
  , drawModelText model
  , drawScore state
  , drawHighlights model state
  , drawLastMove state mode
  , drawBoard state
  ]

-- | Describe the 'UIMode', which is what the framework is currently
-- doing, or what it is asking of the user.
drawModeText :: UIMode Move -> Picture
drawModeText mode = translated (-6) 7 . scaled 0.5 0.5 . lettering $ case mode of
  Started -> "Initialising"
  AwaitingMove p _ _ -> pieceName p <> " to move"
  AIThinking p name -> pieceName p <> " (" <> T.pack name <> ") is thinking"
  AIFailedToMove p name -> pieceName p <> " (" <> T.pack name <> ") failed to move"
  AIIllegalMove p name -> pieceName p <> " (" <> T.pack name <> ") made an illegal move"
  NetworkIllegalMove p -> pieceName p <> " (network) made an illegal move"
  Finished o _ -> "Game over. " <> case o of
    Winner p -> pieceName p <> " wins!"
    Draw -> "It's a draw!"

-- | Additional labels from the 'UIModel', which tracks exactly what
-- we're asking of the player as he or she builds up a move.
drawModelText :: UIModel -> Picture
drawModelText model = translated (-6) 6 . scaled 0.5 0.5 $ case model of
  Idle-> blank
  SelectPiece -> lettering "Click a piece to move"
  MovePiece _ _ -> lettering . T.pack $ "Click a point to move this piece into (ESC to cancel)" 

-- | Show current scores (number of pieces controlled by each player).
drawScore :: GameState -> Picture
drawScore state
  = translated 6 7 (scaled 0.5 0.5 (lettering p1))
  & translated 6 6 (scaled 0.5 0.5 (lettering p2))
  where
    p1 = pieceName Player1 <> ": " <> T.pack (show p1count)
    p2 = pieceName Player2 <> ": " <> T.pack (show p2count)
    (p1count, p2count) = countPieces state

-- | Draw highlights (which pieces are selectable).
drawHighlights :: UIModel -> GameState -> Picture
drawHighlights model state = case model of
  Idle -> blank
  SelectPiece -> centreGrid state $ foldMap highlight playerPieceLocs
  MovePiece loc _ -> centreGrid state . foldMap highlight $ destinationLocs loc

  where
    highlight :: Location -> Picture
    highlight (Location x y) = translated (fromIntegral x) (fromIntegral (-y)) $
      colored grey (thickCircle 0.1 0.25)

    playerPieceLocs :: [Location]
    playerPieceLocs = nub . mapMaybe moveFrom $ legalMoves state

    destinationLocs :: Location -> [Location]
    destinationLocs loc = nub . mapMaybe fromHere $ legalMoves state
      where
        fromHere :: Move -> Maybe Location
        fromHere mv
          | moveFrom mv == Just loc = moveTo mv
          | otherwise = Nothing

-- | Draw the previous move, if there is one.
drawLastMove :: GameState -> UIMode Move -> Picture
drawLastMove state mode = case mode of
  AwaitingMove _ (Just (_, Move _ (Location fx fy) (Location tx ty))) _ ->
    centreGrid state $ pictures (map showCapture visited ++
      [ translated fx' (-fy') (coloured grey (solidCircle 0.1))
      , translated tx' (-ty') (colored grey (solidCircle 0.15))
      , colored grey (thickPolyline 0.1 [(fx', -fy'), (tx', -ty')])
      ])
    where
      
      visited = []

      showCapture (Location x y) = translated x' (-y') $ coloured red $ solidCircle 0.1
         where (x', y') = (fromIntegral x, fromIntegral y)
      
      (fx', fy') = (fromIntegral fx, fromIntegral fy)
      (tx', ty') = (fromIntegral tx, fromIntegral ty)

  _ -> blank

-- | Draw the board and all its pieces to the centre of the screen.
drawBoard :: GameState -> Picture
drawBoard state = centreGrid state $
  pictures (zipWith draw (concat (board state)) (allLocations state)) & grid state
  where
    draw :: Square -> Location -> Picture
    draw sp (Location x y) = translated rx (-ry) (drawSpace sp)
      where 
        rx = fromIntegral x
        ry = fromIntegral y
    
allLocations :: GameState -> [Location]
allLocations state = [Location x y | y <- [0..h-1], x <- [0..w-1]]
  where (w,h) = bounds state

-- | Draw a board square in a square 1.0 units each side.
drawSpace :: Square -> Picture
drawSpace sp = case sp of
  Empty -> coloured white $ solidCircle 0.25
  Piece p -> case p of
    Player1 -> 
     scaled 0.3 0.3 (lettering (T.pack "K")) &
     (coloured (yellow) $ (solidCircle 0.25) & circle 0.25)
    Player2 -> 
     scaled 0.3 0.3 (lettering (T.pack "W")) &
     (coloured (green) $ (solidCircle 0.25) & circle 0.25)

                 
-- | Labels for pieces that match how we draw them.
pieceName :: Player -> Text
pieceName = player "Kangaroos" "Wombats"

-- | The grid that makes up the board.
grid :: GameState -> Picture
grid state = pictures (map web (allLocations state))
  & coloured (brown) $ solidPolygon [(-0.5,0.5),(w-0.5,0.5),(w-0.5,-h+0.5),(-0.5,-h+0.5)] 
  
  where
    web :: Location -> Picture
    web loc = 
      coloured white $ pictures 
        (map (connect loc) (filter (half loc) (neighbourhood state loc))) 

    connect :: Location -> Location -> Picture
    connect (Location x y) (Location x' y') = polyline 
      [ (fromIntegral x, fromIntegral (-y)), 
        (fromIntegral x', fromIntegral (-y'))
      ]

    (w, h) = (\(x,y) -> (fromIntegral x, fromIntegral y)) $ bounds state

-- | Translate the grid into the centre of the screen.
centreGrid :: GameState -> Picture -> Picture
centreGrid state = scaled sf sf . translated ((-w'+1)/2) ((h'-1)/2)
  where
    sf = min (18/w') (10/h')
    (w, h) = bounds state
    (w', h') = (fromIntegral w, fromIntegral h)

-- | This is like the update function given to CodeWorld's
-- 'activityOf' function, but we take additional arguments for the
-- game state and 'UIMode', and return additional information to the
-- framework when we have a completed move.
update
  :: UIMode Move
  -> GameState
  -> UIModel
  -> Event
  -> (UIModel, Maybe (UIResponse Move))
update mode state model ev = case mode of
  Started -> idle
  Finished _ quit -> (Idle, Just quit)
  AIThinking _ _ -> idle
  AIFailedToMove _ _ -> idle
  AIIllegalMove _ _ -> idle
  NetworkIllegalMove _ -> idle
  AwaitingMove _ _ respond -> case model of
    Idle -> (SelectPiece, Nothing)
    SelectPiece -> withSimpleEvent $ \case
        ClickLocation loc -> case find ok (legalMoves state) of
          Nothing -> ignore
          Just _ -> (MovePiece loc False, Nothing)

          where 
            ok :: Move -> Bool
            ok mv = Just loc == moveFrom mv
        _ -> ignore
    MovePiece from _ -> withSimpleEvent $ \case
      ClickLocation to -> case find ok (legalMoves state) of 
        Nothing -> ignore
        Just move -> (Idle, Just . respond $ move)

        where 
          ok :: Move -> Bool
          ok mv = Just from == moveFrom mv && Just to == moveTo mv  
      Esc -> idle
      _ -> ignore

  where
    -- Parse CodeWorld event into SimpleEvent if possible.
    simpleEvent :: Maybe SimpleEvent
    simpleEvent = case ev of
      KeyPress "Esc" -> Just Esc
      PointerPress p -> ClickLocation <$> gridPoint state p
      _ -> Nothing

    -- If the current event parses to a SimpleEvent, feed it to the
    -- function. Otherwise do nothing.
    withSimpleEvent
      :: (SimpleEvent -> (UIModel, Maybe (UIResponse Move)))
      -> (UIModel, Maybe (UIResponse Move))
    withSimpleEvent f = maybe ignore f simpleEvent

    idle = (Idle, Nothing)
    ignore = (model, Nothing)

-- | Convert a 'Point' in screen space into a 'Location' on the game
-- board, if that makes sense.
gridPoint :: GameState -> Point -> Maybe Location
gridPoint state (px, py) = find onPoint (allLocations state)
  where
    onPoint (Location x y) =  dx2 + dy2 < 0.5 * 0.5
      where
        x', y' :: Double
        (x', y') = ((px * sf + w') / 2
                   , ((-py) * sf + h') / 2
                   )
        (dx, dy) =  (fromIntegral x - x', fromIntegral y - y')
        (dx2, dy2) = (dx * dx, dy * dy)
        
        sf = max (w' / 8) (h' / 4)

        (w', h') = (fromIntegral w - 1, fromIntegral h - 1)
        (w, h) = bounds state
