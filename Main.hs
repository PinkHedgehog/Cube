import Data.Array.Unboxed (elems)
import Cube2x2.Solve
import Cube2x2.Cube
import Helpers ((|>))
import System.Environment (getArgs)
import Data.Char
import Data.List
import Data.IORef (newIORef, readIORef, writeIORef)
import Control.Monad (when)

readCubeGeneric :: String -> Cube
readCubeGeneric cubeStr
    | and ( map (\c -> toUpper c `elem` "ULBDFR ") cubeStr) && length (words cubeStr) == 8 = letterRepr2Cube cubeStr
    | and ( map (\c -> isDigit c || isSpace c) cubeStr) && length (words cubeStr) == 8 = readCube cubeStr
    | otherwise = error $ "Failed to parse cube: " ++ cubeStr

main = do
    putStrLn "Currently solving cube 2x2 only!"
    table <- loadTable
    cubeStr <- head <$> getArgs
    let cube = readCubeGeneric cubeStr
    solutionRef <- newIORef ""
    if cube == initCube then
        writeIORef solutionRef "already done!"
    else do
        putStrLn "Solving..."
        let [o, p] = map (\f -> fromIntegral . f $ cube) [encodeOrientation, encodePermutation]
            solution = solve tableOfTurnsO tableOfTurnsP table (o * 5040 + p)
        putStrLn $ "State: " ++ show [o, p]       
        writeIORef solutionRef $ decodeTurns solution
    solution <- readIORef solutionRef
    if solution /= "" then
        putStrLn $ "solution: " ++ solution
    else
        putStrLn $ "Failed to solve the cube! The state was: " ++ cubeStr
    
    
                



    
