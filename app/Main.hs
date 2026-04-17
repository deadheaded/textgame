module Main (main) where

import System.Random
import System.Random.Shuffle (shuffleM)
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
        , monsters :: [Monster]
        , board :: RectOctGrid
        , turnNumber :: Int
    }
type Game = StateT GameState IO

data Monster = Monster 
    {
        hp :: Int
        , pos :: (Int, Int)
    }
    deriving (Eq)

main :: IO ()
main = do
    putStrLn "Please enter your name:"
    name <- getLine
    print $ "Hello, " ++ name
    let brd = rectOctGrid 10 10
        pPos = (0, 0)
    ms <- createMonsters 3 brd pPos
    let initialState =
            GameState 10 (0,0) ms (rectOctGrid 10 10) 1
    
    evalStateT gameLoop initialState
--    runGame $ GameState 10 (0,0) 10 (9,9) (rectOctGrid 10 10) 0

gameLoop :: Game ()
gameLoop = do
    gs@(GameState pHP pPos ms brd turn) <- get
    liftIO $ putStrLn 
        $ "Your HP: " ++ show pHP ++ 
        "\nWhat do you want to do?" ++
        "\n1. attack (range: 4)" ++
        "\n2. move (N/S/W/E/NW/NE/SW/SE)" ++
        "\n3. use item (syntax: item [type] e.g. item potion)" ++
        "\nPossible items: potion (heals 5 hp), jetpack (fly to a random location within 5 tiles), \n bomb (throw a bomb at a monster, has a chance to detonate when you're throwing it)" ++
        "\nThe monsters move or attack every even (2, 4, 6...) turn and have a range of 2" ++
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

modifyMonsters :: ([Monster] -> [Monster]) -> Game ()
modifyMonsters f = modify (\s -> s { monsters = f (monsters s) })

applyDamage :: (Int, Int) -> Int -> [Monster] -> [Monster]
applyDamage targetPos dmg =
  map (\m -> if pos m == targetPos then m { hp = hp m - dmg } else m)

handleAttack :: Game ()
handleAttack = do
    gs@(GameState pHP pPos ms brd turn) <- get

    do
        let mon = findClosestMonster brd pPos ms
        if distance brd pPos (pos mon) < 5
            then do
                playerDmg <- liftIO $ randomRIO (0,5)
                liftIO $ putStrLn $
                    "You hit the monster for " ++ show playerDmg ++ " hitpoints!"

                -- Handle dead monster
                if (hp mon) - playerDmg <= 0
                    then 
                        modify (\s -> s {
                            monsters = filter (\x -> pos x /= pos mon) ms,
                            turnNumber = turn +1 
                        })
                    else do
                        modifyMonsters(applyDamage (pos mon) playerDmg)
                        modify (\s -> s {
                            --monsterHP = mHP - playerDmg,
                            turnNumber = turn + 1
                        })
                handleMonsterAction
                gameLoop            
            else do
                liftIO $ putStrLn "You are out of range!"
                gameLoop 

findClosestMonster :: RectOctGrid -> (Int, Int) -> [Monster] -> Monster
findClosestMonster brd pPos ms = foldr 
    (\x acc -> 
    if distance brd pPos (pos x) < distance brd pPos (pos acc) 
        then x
        else acc
    ) (ms !! 0) ms


handleMonsterAction :: Game ()
handleMonsterAction = do
    gs@(GameState pHP pPos ms brd turn) <- get
    if odd turn 
        then return ()
        else do
            totalDmg <- liftIO $ calculateMonsterDamage brd pPos ms
            liftIO $
                putStrLn ("Monsters deal " ++ show totalDmg ++ " total damage!")
            modify (\s -> s { playerHP = pHP - totalDmg })
            handleMonsterMovement 

monsterDamage :: RectOctGrid
              -> (Int, Int)
              -> Monster
              -> IO Int
monsterDamage brd pPos m =
    if distance brd pPos (pos m) <= 2
        then randomRIO (0,2)
        else return 0

calculateMonsterDamage :: RectOctGrid
                       -> (Int, Int)
                       -> [Monster]
                       -> IO Int
calculateMonsterDamage brd pPos ms = do
    damages <- mapM (monsterDamage brd pPos) ms
    return (sum damages)

handleMonsterMovement :: Game ()
handleMonsterMovement = do
    gs@(GameState pHP pPos ms brd turn) <- get
    modify (\s -> s { monsters = map (\x -> 
        if distance brd pPos (pos x) > 3 
            then do
                let possibleMoves = map (\path -> path !! 1) (minimalPaths brd (pos x) pPos)
                let newPos = findSuitableMove ms brd possibleMoves (pos x) pPos
                Monster (hp x) newPos
        else x 
    ) ms })

{-    if odd turn
        then return ()
        else if dist > 3
            then do
                let newMPos =
                        (minimalPaths brd (9, 9) pPos !! 0) !! 1
                liftIO $ putStrLn "Monster moves closer!"
--                modify (\s -> s { monsterPos = newMPos })
            else do
                monsterDmg <- liftIO $ randomRIO (0,2)
                liftIO $
                    putStrLn $
                        "Monster attacks you for " ++ show monsterDmg ++ " damage!"
                modify (\s -> s { playerHP = pHP - monsterDmg }) 
-}

handleMove :: Direction -> Game ()
handleMove dir = do
    gs@(GameState pHP pPos ms brd turn) <- get
    let (dx, dy) = directionDelta dir
        newPos   = (fst pPos + dx, snd pPos + dy)

    if not (isInsideBoard brd newPos) || not (checkMonstersPos ms newPos)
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
    gs@(GameState pHP pPos ms brd turn) <- get
    case show itemType of 
        "potion" -> do 
            handleMonsterAction
            modify (\s -> s { playerHP = min (pHP + 5) 10, turnNumber = turn + 1 })
        "jetpack" -> do
            handleMonsterAction
            let possibleCoords = filter (\x -> ((snd x > 0 && snd x < 5) && fst x /= (9, 9)) ) (viewpoint brd pPos)
            index <- randomRIO (0, ((length possibleCoords) - 1))
            modify (\s -> s { playerPos = fst (possibleCoords !! index), turnNumber = turn + 1 })
            liftIO $ putStrLn "You fly to a random location!"
        _ -> do
            liftIO $ putStrLn "Invalid item"
    gameLoop

checkMonstersPos :: [Monster] -> (Int, Int) -> Bool
checkMonstersPos (m:ms) tile = do
    if pos m == tile then False
    else checkMonstersPos ms tile

checkMonstersPos [] _ = True

findSuitableMove :: [Monster] -> RectOctGrid -> [(Int, Int)] -> (Int, Int) -> (Int, Int) -> (Int, Int)
findSuitableMove ms brd (move:moves) mPos pPos = do
    if move == pPos || not (checkMonstersPos ms move)
        then findSuitableMove ms brd moves mPos pPos
    else move

findSuitableMove _ _ [] mPos _ = mPos 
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
-}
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
drawBoard gs =
    let brd      = board gs
        pPos     = playerPos gs
        msPos    = map pos (monsters gs)
        (width, height) = size brd
    in unlines [ drawRow y width pPos msPos | y <- [0 .. height - 1] ]

drawRow :: Int -> Int -> (Int, Int) -> [(Int, Int)] -> String
drawRow y width pPos msPos =
    concat [ drawPoint (x, y) pPos msPos | x <- [0 .. width - 1] ]

drawPoint :: (Int, Int) -> (Int, Int) -> [(Int, Int)] -> String
drawPoint coord pPos msPos
    | coord == pPos         = " P "
    | coord `elem` msPos    = " M "
    | otherwise             = " . "
{-drawBoard :: GameState -> String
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
-}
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

createMonsters :: Int -> RectOctGrid -> (Int, Int) -> IO [Monster]
createMonsters amount brd pPos = do
--    gs@(GameState pHP pPos ms brd turn) <- get
    
    let possibleCoords =
            filter (\x -> snd x > 3)
            (viewpoint brd pPos)

        possibleMonsterPositions =
            map fst possibleCoords

    shuffled <- liftIO $ shuffleM possibleMonsterPositions
    return $ map (Monster 10) (take amount shuffled)
    --modify (\s -> s { monsters = createMonstersHelper (take amount shuffled)})

createMonstersHelper :: [(Int, Int)] -> [Monster]
createMonstersHelper [] = []
createMonstersHelper (x:posList) = Monster 10 x : createMonstersHelper posList

