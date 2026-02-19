module Main (main) where

import System.Random
import Math.Geometry.Grid.Octagonal (rectOctGrid, RectOctGrid)
import Math.Geometry.Grid (size, distance, minimalPaths, Grid (viewpoint))
import Data.List (isPrefixOf)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State
{-
    TODO:
    multiple monsters
    bomb
-}
data GameState = GameState
    {
        playerHP :: Int
        , playerPos :: (Int, Int)
        , monsterHP :: Int
        , monsterPos :: (Int, Int)
        , board :: RectOctGrid
        , turnNumber :: Int
    }
type Game = StateT GameState IO

data Monster = Monster 
    {
        hp :: Int
        , pos :: (Int, Int)
    }

main :: IO ()
main = do
    putStrLn "Please enter your name:"
    name <- getLine
    print $ "Hello, " ++ name
    let initialState =
            GameState 10 (0,0) 10 (9,9) (rectOctGrid 10 10) 1

    evalStateT gameLoop initialState
--    runGame $ GameState 10 (0,0) 10 (9,9) (rectOctGrid 10 10) 0

gameLoop :: Game ()
gameLoop = do
    gs@(GameState pHP pPos mHP mPos brd turn) <- get
    liftIO $ putStrLn 
        $ "Your HP: " ++ show pHP ++ 
        "\nMonster HP: " ++ show mHP ++
        "\nWhat do you want to do?" ++
        "\n1. attack (range: 4)" ++
        "\n2. move (N/S/W/E/NW/NE/SW/SE)" ++
        "\n3. use item (syntax: item [type] e.g. item potion)" ++
        "\nPossible items: potion (heals 5 hp), jetpack (fly to a random location within 5 tiles), \n bomb (throw a bomb at a monster, has a chance to detonate when you're throwing it)" ++
        "\nThe monster moves or attacks every even (2, 4, 6...) turn and has range of 2" ++
        "\nTurn number: " ++ show turn ++
--        "\n" ++ show (size brd) ++
--        "\n" ++ show (distance brd pPos mPos) ++
--        "\n" ++ show (minimalPaths brd pPos mPos) ++
        "\n" ++ show (viewpoint brd pPos) ++
        "\n" ++ drawBoard gs
    cmd <- liftIO getLine
    case parseCommand cmd of
        Attack        -> handleAttack 
        Move dir      -> handleMove dir
        Item itemType -> handleItem itemType
        Invalid       -> gameLoop

handleAttack :: Game ()
handleAttack = do
    gs@(GameState pHP pPos mHP mPos brd turn) <- get

    if distance brd pPos mPos < 5
        then do
            playerDmg <- liftIO $ randomRIO (0,5)
            liftIO $ putStrLn $
                "You hit the monster for " ++ show playerDmg ++ " hitpoints!"

            if mHP - playerDmg <= 0
                then liftIO $
                    putStrLn "The monster is defeated! You won!"
                else do
                    handleMonsterAction
                    modify (\s -> s {
                        monsterHP = mHP - playerDmg,
                        turnNumber = turn + 1
                    })
                    gameLoop
        else do
            liftIO $ putStrLn "You are out of range!"
            gameLoop

handleMonsterAction :: Game ()
handleMonsterAction = do
    gs@(GameState pHP pPos mHP mPos brd turn) <- get
    let dist = distance brd pPos mPos

    if odd turn
        then return ()
        else if dist > 3
            then do
                let newMPos =
                        (minimalPaths brd mPos pPos !! 0) !! 1
                liftIO $ putStrLn "Monster moves closer!"
                modify (\s -> s { monsterPos = newMPos })
            else do
                monsterDmg <- liftIO $ randomRIO (0,2)
                liftIO $
                    putStrLn $
                        "Monster attacks you for " ++ show monsterDmg ++ " damage!"
                modify (\s -> s { playerHP = pHP - monsterDmg })

handleMove :: Direction -> Game ()
handleMove dir = do
    gs@(GameState pHP pPos mHP mPos brd turn) <- get
    let (dx, dy) = directionDelta dir
        newPos   = (fst pPos + dx, snd pPos + dy)

    if not (isInsideBoard brd newPos)
        then do
            liftIO $ putStrLn "Movement not possible."
            gameLoop
        else do
            liftIO $ putStrLn $ "You move " ++ show dir ++ "."
            handleMonsterAction
            modify (\s -> s { playerPos = newPos, turnNumber = turn + 1 })
    gameLoop

handleItem :: ItemType -> Game ()
handleItem itemType = do
    gs@(GameState pHP pPos mHP mPos brd turn) <- get
    case show itemType of 
        "potion" -> do 
            handleMonsterAction
            modify (\s -> s { playerHP = min (pHP + 5) 10, turnNumber = turn + 1 })
        "jetpack" -> do
            handleMonsterAction
            let possibleCoords = filter (\x -> ((snd x > 0 && snd x < 5) && fst x /= mPos) ) (viewpoint brd pPos)
            index <- randomRIO (0, ((length possibleCoords) - 1))
            modify (\s -> s { playerPos = fst (possibleCoords !! index), turnNumber = turn + 1 })
            liftIO $ putStrLn "You fly to a random location!"
        _ -> do
            liftIO $ putStrLn "Invalid item"
    gameLoop



{-runGame :: GameState -> IO ()
runGame gs@(GameState pHP pPos mHP mPos brd turn) = 
    do 
        putStrLn 
            $ "Your HP: " ++ show pHP ++ 
            "\nMonster HP: " ++ show mHP ++
            "\nWhat do you want to do?" ++
            "\n1. attack (range: 4)" ++
            "\n2. move (N/S/W/E/NW/NE/SW/SE)" ++
            "\n3. use item (syntax: item [type] e.g. item potion)" ++
            "\nThe monster moves or attacks every even (2, 4, 6...) turn and has range of 2" ++
            "\nTurn number: " ++ show turn ++
            "\n" ++ show (size brd) ++
            "\n" ++ show (distance brd pPos mPos) ++
            "\n" ++ show (minimalPaths brd pPos mPos) ++
            "\n" ++ drawBoard gs
        cmd <- getLine
        case parseCommand cmd of
            Attack        -> handleAttack gs
            Move dir      -> handleMove dir gs
            Item itemType -> handleItem itemType gs
            Invalid       -> runGame gs

handleItem :: ItemType -> GameState -> IO ()
handleItem itemType gs@(GameState pHP pPos mHP mPos brd turn)  =
    if show itemType == "potion" then do
        let updatedState = gs {playerHP = min (pHP + 5) 10 }
        newState <- handleMonsterAction updatedState
        runGame newState
    else if show itemType == "bomb" then do
        let updatedState = gs
        newState <- handleMonsterAction updatedState
        runGame newState
    else if show itemType == "jetpack" then do 
        let updatedState = gs
        newState <- handleMonsterAction updatedState
        runGame newState
    else runGame gs

{-handleAttack :: GameState -> IO ()
handleAttack gs@(GameState pHP pPos mHP mPos brd turn) = 
    if distance brd pPos mPos < 5 then                 
        do 
            playerDmg <- randomRIO (0 :: Int, 5)
            putStrLn $ "You hit the monster for " ++ show playerDmg ++ 
                " hitpoints!"
            if mHP - playerDmg <= 0 
                then putStrLn "The monster is defeated! You won!"
                else do
                    let updatedState = gs {
                        monsterHP = mHP - playerDmg,
                        turnNumber = turn + 1
                    }
                    newState <- handleMonsterAction updatedState
                    runGame newState
        else do
            putStrLn "You are out of range!"
            runGame $ gs
-}
handleMove :: Direction -> GameState -> IO ()
handleMove dir gs@(GameState pHP pPos mHP mPos brd turn) = do

    let (dx, dy) = directionDelta dir
        newPos   = (fst pPos + dx, snd pPos + dy)

    if not (isInsideBoard brd newPos)
        then do
            putStrLn "Movement not possible."
            runGame gs
        else do
            putStrLn $ "You move " ++ show dir ++ "."
            let updatedState = gs {
                    playerPos = newPos,
                    turnNumber = turn + 1
                }

            newState <- handleMonsterAction updatedState
            runGame newState

{-handleMonsterAction :: GameState -> IO GameState
handleMonsterAction gs@(GameState pHP pPos mHP mPos brd turn)
    | odd turn = return gs  
    | dist > 3 = do
        let newMPos = (minimalPaths brd mPos pPos !! 0) !! 1
        putStrLn "Monster moves closer!"
        return gs { monsterPos = newMPos }
    | otherwise = do
        monsterDmg <- randomRIO (0 :: Int, 2)
        putStrLn $ "Monster attacks you for " ++ show monsterDmg ++ " damage!"
        return gs { playerHP = pHP - monsterDmg }
  where
    dist = distance brd pPos mPos
-}-}
data Command = Attack | Move Direction | Item ItemType | Invalid
data ItemType = Potion | Bomb | Jetpack
instance Show ItemType where
    show Potion = "potion"
    show Bomb = "bomb"
    show Jetpack = "jetpack"
data Direction = N | S | W | E | NW | NE | SW | SE
instance Show Direction where
    show N  = "north"
    show S  = "south"
    show W  = "west"
    show E  = "east"
    show NE = "northeast"
    show NW = "northwest"
    show SE = "southeast"
    show SW = "southwest"
parseCommand :: String -> Command
parseCommand "attack" = Attack
parseCommand s
  | "item" `isPrefixOf` s =
    case drop 5 s of
        "potion" -> Item Potion
        "jetpack" -> Item Jetpack
        _ -> Invalid
  | "move " `isPrefixOf` s =
    case drop 5 s of
        "N"  -> Move N
        "S"  -> Move S
        "E"  -> Move E
        "W"  -> Move W
        "NE" -> Move NE
        "NW" -> Move NW
        "SE" -> Move SE
        "SW" -> Move SW
        _    -> Invalid
parseCommand _ = Invalid

drawBoard :: GameState -> String
drawBoard (GameState _ pPos _ mPos brd _) = 
    drawRows brd (0, 0) pPos [mPos]

drawRows :: RectOctGrid -> (Int, Int) -> (Int, Int) -> [(Int, Int)] -> String
drawRows brd curPos pPos msPos = 
    if size brd == (fst curPos + 1, snd curPos + 1) then drawPoint curPos pPos msPos ++ "\n"
    else if (fst (size brd)) == fst curPos + 1
        then drawPoint curPos pPos msPos ++ "\n" ++ drawRows brd (0, ((snd curPos) + 1)) pPos msPos
    else drawPoint curPos pPos msPos ++ drawRows brd (((fst curPos) + 1 ), (snd curPos)) pPos msPos

drawPoint :: (Int, Int) -> (Int, Int) -> [(Int, Int)] -> String
drawPoint curPos pPos msPos = 
    if curPos `elem` msPos then " M "
        else if curPos == pPos then " P "
    else " . "

findNextPos :: (Int, Int) -> (Int, Int) -> RectOctGrid -> (Int, Int)
findNextPos pPos mPos brd = (minimalPaths brd mPos pPos !! 0) !! 1

directionDelta :: Direction -> (Int, Int)
directionDelta N  = (0, -1)
directionDelta S  = (0, 1)
directionDelta W  = (-1, 0)
directionDelta E  = (1, 0)
directionDelta NE = (1, -1)
directionDelta NW = (-1, -1)
directionDelta SE = (1, 1)
directionDelta SW = (-1, 1)

isInsideBoard :: RectOctGrid -> (Int, Int) -> Bool
isInsideBoard brd (x, y) =
    x >= 0 && y >= 0 &&
    x < fst (size brd) &&
    y < snd (size brd)

createMonsters :: Int -> RectOctGrid -> [Monster]
createMonsters 0 brd = []
--createMonsters amount brd = Monster 5 

