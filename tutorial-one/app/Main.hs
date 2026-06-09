module Main (main) where

import Graphics.Gloss


window :: Display
window = InWindow "Nice Window" (600, 600) (300, 300)

background :: Color
background = white 

pink :: Color
pink = let (r,g,b,a) = (255,52,32,125) in makeColorI r g b a 

poly = color pink $ polygon [(0,100),(200,-50),(-200,-50),(0,100)]

-- Graphics.Gloss.Data.Picture has translate , rotate , scale 
-- type Point = (Float, Float)
-- Path is a type alias for list of points
-- type Path = [Point]
-- polygon :: Path -> Picture
drawing :: Picture
drawing = pictures [
  translate 0 0 $ poly,
  translate 0 40 $ poly,
  rotate (-25) $ translate 0 80 $ poly,
  translate 0 120 $ poly,
  translate 0 160 $ poly ,
  circle 50 ,
  rotate 45 $ scale 0.1 0.1 $ text "hello world"]
  
                    

main :: IO ()
main = display window background drawing



{--
------------------------------------------
-- version 5
-- translated shapes
-- colored shapes and example using own color from int values 
window :: Display
window = InWindow "Nice Window" (200, 200) (10, 10)

background :: Color
background = white 

pink :: Color
pink = makeColorI 255 125 125 255 

drawing :: Picture
drawing = pictures [
  translate (-50) 50 $ color pink $ arcSolid 0 90 50 ,
  translate 50 0 $ color red $ circleSolid 30 ,
  translate (-50) 0 $ color blue $ circleSolid 30 ,
  color green $ rectangleSolid 10 50]

main :: IO ()
main = display window background drawing
---------------------------------------------
--}




{--
------------------------------------------
-- version 4 
window :: Display
window = InWindow "Nice Window" (200, 200) (10, 10)

background :: Color
background = blue

drawing :: Picture
drawing = pictures [color red $ circleSolid 30 , rectangleSolid 10 50]

main :: IO ()
main = display window background drawing
---------------------------------------------
--}


{--
------------------------------------------
-- version 3 
window :: Display
window = InWindow "Nice Window" (200, 200) (10, 10)

background :: Color
background = blue

drawing :: Picture
drawing = rectangleSolid 10 50

main :: IO ()
main = display window background drawing
---------------------------------------------
--}


{-- 
width, height, offset :: Int
width = 300
height = 300
offset = 100


-- | Data describing the state of the pong game. 
data PongGame = Game
  { ballLoc :: (Float, Float)  -- ^ Pong ball (x, y) location.
  , ballVel :: (Float, Float)  -- ^ Pong ball (x, y) velocity. 
  , player1 :: Float           -- ^ Left player paddle height.
                               -- Zero is the middle of the screen. 
  , player2 :: Float           -- ^ Right player paddle height.
  } deriving Show


-- | The starting state for the game of Pong.
initialState :: PongGame
initialState = Game
  { ballLoc = (-10, 30)
  , ballVel = (1, -3)
  , player1 = 40
  , player2 = -80
  }


-- | Convert a game state into a picture.
render :: PongGame  -- ^ The game state to render.
       -> Picture   -- ^ A picture of this game state.
render game =
  pictures [ball, walls,
            mkPaddle rose 120 $ player1 game,
            mkPaddle orange (-120) $ player2 game]
  where
    --  The pong ball.
    ball = uncurry translate (ballLoc game) $ color ballColor $ circleSolid 10
    ballColor = dark red

    --  The bottom and top walls.
    wall :: Float -> Picture
    wall offset =
      translate 0 offset $
        color wallColor $
          rectangleSolid 270 10

    wallColor = greyN 0.5
    walls = pictures [wall 150, wall (-150)]

    --  Make a paddle of a given border and vertical offset.
    mkPaddle :: Color -> Float -> Float -> Picture
    mkPaddle col x y = pictures
      [ translate x y $ color col $ rectangleSolid 26 86
      , translate x y $ color paddleColor $ rectangleSolid 20 80
      ]

    paddleColor = light (light blue)


-- | Update the ball position using its current velocity.
moveBall :: Float    -- ^ The number of seconds since last update
         -> PongGame -- ^ The initial game state
         -> PongGame -- ^ A new game state with an updated ball position
         
moveBall seconds game = game { ballLoc = (x', y') }
  where
    -- Old locations and velocities.
    (x, y) = ballLoc game
    (vx, vy) = ballVel game

    -- New locations.
    x' = x + vx * seconds
    y' = y + vy * seconds


-- | Number of frames to show per second.
fps :: Int
fps = 60

window :: Display
window = InWindow "Pongy" (width, height) (offset, offset)

background :: Color
background = white

-- | Detect a collision with a paddle. Upon collisions,
-- change the velocity of the ball to bounce it off the paddle.
paddleBounce :: PongGame -> PongGame

-- | Detect a collision with one of the side walls. Upon collisions,
-- update the velocity of the ball to bounce it off the wall.
wallBounce :: PongGame -> PongGame


type Radius = Float 
type Position = (Float, Float)

-- | Given position and radius of the ball, return whether a collision occurred.
wallCollision :: Position -> Radius -> Bool 
wallCollision (_, y) radius = topCollision || bottomCollision
  where
    topCollision    = y - radius <= -fromIntegral width / 2 
    bottomCollision = y + radius >=  fromIntegral width / 2

wallBounce :: PongGame -> PongGame
wallBounce game = game { ballVel = (vx, vy') }
  where
    -- Radius. Use the same thing as in `render`.
    radius = 10

    -- The old velocities.
    (vx, vy) = ballVel game

    vy' = if wallCollision (ballLoc game) radius
          then
             -- Update the velocity.
             -vy
           else
            -- Do nothing. Return the old velocity.
            vy


-- | Update the game by moving the ball and bouncing off walls.
update :: ViewPort -> Float -> PongGame -> PongGame
update _ seconds = wallBounce . moveBall seconds
            

main :: IO ()
main = simulate window background fps initialState render update
--}



{--
main :: IO ()
main = animate window background frame
  where
    frame :: Float -> Picture
    frame seconds = render $ moveBall seconds initialState
--}

{--
-- version 1 
main :: IO ()
main = display (InWindow "Nice Window" (200, 200) (10, 10)) white (Circle 80)
-- end of version 1 
--}

       

{--
-- version 2 
window :: Display
window = InWindow "Nice Window" (200, 200) (10, 10)

background :: Color
background = blue

drawing :: Picture
drawing = circle 80

main :: IO ()
main = display window background drawing
--}


--main = putStrLn "Hello, Haskell!"
{--
-- ghci repl 
-- :set -package gloss

drawing :: Picture
drawing = circle 80
--}

{--
-- Graphics.gloss.pictures  
drawing :: Picture
drawing = pictures
  [ circleSolid 30
  , rectangleSolid 10 50
  ]
--}

{--
drawing :: Picture
drawing = pictures [ color ballColor $ circleSolid 30  , color paddleColor $ rectangleSolid 10 50 ]
  where
    ballColor = dark red 
    paddleColor = light (light blue) 
--}

{--
drawing :: Picture
drawing = pictures
  [ translate (-20) (-100) $ color ballColor $ circleSolid 30 
  , translate 30 50 $ color paddleColor $ rectangleSolid 10 50
  ]
  where
    ballColor = dark red
    paddleColor = light (light blue)  
--}


{--
drawing :: Picture
drawing = pictures [ball, walls,
                    mkPaddle rose 120 (-20),
                    mkPaddle orange (-120) 40]
  where
    --  The pong ball.
    ball = translate (-10) 40 $ color ballColor $ circleSolid 10
    ballColor = dark red

    --  The bottom and top walls.
    wall :: Float -> Picture
    wall offset =
      translate 0 offset $
        color wallColor $
          rectangleSolid 270 10

    wallColor = greyN 0.5
    walls = pictures [wall 150, wall (-150)]

    --  Make a paddle of a given border and vertical offset.
    mkPaddle :: Color -> Float -> Float -> Picture
    mkPaddle col x y = pictures
      [ translate x y $ color col $ rectangleSolid 26 86
      , translate x y $ color paddleColor $ rectangleSolid 20 80
      ]

    paddleColor = light (light blue)
--}
