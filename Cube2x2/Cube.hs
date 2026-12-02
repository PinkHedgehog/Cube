module Cube2x2.Cube where

import Data.Array.Unboxed
import Data.Word
import Data.List (sort, foldl', zipWith, intercalate)
import qualified Data.Bits as B
import Helpers
import Data.Char (toUpper)

newtype Cube = Cube { getCube :: UArray Word8 Word8 } deriving (Eq)

initCube :: Cube
initCube = Cube $ listArray (1, 8) [10 * i | i <- [1..8]]

instance Show Cube where
    show (Cube arr) = show (arr ! 1) ++ " " ++ show (arr ! 2) ++ "\n" ++ show (arr ! 4) ++ " " ++ show (arr ! 3) ++
        "\n=====\n" ++ show (arr ! 5) ++  " " ++ show (arr ! 6) ++ "\n" ++ show (arr ! 8) ++ " " ++ show (arr ! 7)

spinA :: Word8 -> Word8
spinA x = x - mod x 10 + mod (mod x 10 + 1) 3

spinB :: Word8 -> Word8
spinB x = x - mod x 10 + mod (mod x 10 + 2) 3

turnR' :: Cube -> Cube
turnR' (Cube arr) = Cube $! (//) arr [ (2 :: Word8, spinA (arr ! 7))
                                   , (3 :: Word8, spinB (arr ! 2))
                                   , (6 :: Word8, spinA (arr ! 3))
                                   , (7 :: Word8, spinB (arr ! 6))
                                   ]

turnR :: Cube -> Cube
turnR (Cube arr) = Cube $! (//) arr [ (2 :: Word8, spinA (arr ! 3))
                                   , (3 :: Word8, spinB (arr ! 6))
                                   , (6 :: Word8, spinA (arr ! 7))
                                   , (7 :: Word8, spinB (arr ! 2))
                                   ]
{-
#цитаты
8.02.19
Тарасов:
Я не видел ни одного человека, который видел ДКА хотя бы на улице
-}

turnR2 :: Cube -> Cube
turnR2 (Cube arr) = Cube $! (//) arr [ (2 :: Word8, arr ! 6)
                                    , (3 :: Word8, arr ! 7)
                                    , (6 :: Word8, arr ! 2)
                                    , (7 :: Word8, arr ! 3)
                                    ]

turnF :: Cube -> Cube
turnF (Cube arr) = Cube $! (//) arr [ (3 :: Word8, spinA (arr ! 4))
                                    , (4 :: Word8, spinB (arr ! 5))
                                    , (5 :: Word8, spinA (arr ! 6))
                                    , (6 :: Word8, spinB (arr ! 3))
                                    ]

turnF' :: Cube -> Cube
turnF' (Cube arr) = Cube $! (//) arr [ (3 :: Word8, spinA (arr ! 6))
                                    , (4 :: Word8, spinB (arr ! 3))
                                    , (5 :: Word8, spinA (arr ! 4))
                                    , (6 :: Word8, spinB (arr ! 5))
                                    ]

turnF2 :: Cube -> Cube
turnF2 (Cube arr) = Cube $! (//) arr [ (3 :: Word8, arr ! 5)
                                    , (4 :: Word8, arr ! 6)
                                    , (5 :: Word8, arr ! 3)
                                    , (6 :: Word8, arr ! 4)
                                    ]

turnU :: Cube -> Cube
turnU (Cube arr) = Cube $! (//) arr [ (1 :: Word8, arr ! 4)
                                    , (2 :: Word8, arr ! 1)
                                    , (3 :: Word8, arr ! 2)
                                    , (4 :: Word8, arr ! 3)
                                    ]

turnU' :: Cube -> Cube
turnU' (Cube arr) = Cube $! (//) arr [ (1 :: Word8, arr ! 2)
                                    , (2 :: Word8, arr ! 3)
                                    , (3 :: Word8, arr ! 4)
                                    , (4 :: Word8, arr ! 1)
                                    ]


turnU2 :: Cube -> Cube
turnU2 (Cube arr) = Cube $! (//) arr [ (1 :: Word8, arr ! 3)
                                    , (2 :: Word8, arr ! 4)
                                    , (3 :: Word8, arr ! 1)
                                    , (4 :: Word8, arr ! 2)
                                    ]

rotX :: Cube -> Cube
rotX (Cube arr) = Cube $ (//) arr [ (1 :: Word8, spinB (arr ! 4))
                                  , (2 :: Word8, spinA (arr ! 3))
                                  , (3 :: Word8, spinB (arr ! 6))
                                  , (4 :: Word8, spinA (arr ! 5))
                                  , (5 :: Word8, spinB (arr ! 8))
                                  , (6 :: Word8, spinA (arr ! 7))
                                  , (7 :: Word8, spinB (arr ! 2))
                                  , (8 :: Word8, spinA (arr ! 1))
                                  ]

rotX' :: Cube -> Cube
rotX' (Cube arr) = Cube $ (//) arr [ (1 :: Word8, spinB (arr ! 8))
                                   , (2 :: Word8, spinA (arr ! 7))
                                   , (3 :: Word8, spinB (arr ! 2))
                                   , (4 :: Word8, spinA (arr ! 1))
                                   , (5 :: Word8, spinB (arr ! 4))
                                   , (6 :: Word8, spinA (arr ! 3))
                                   , (7 :: Word8, spinB (arr ! 6))
                                   , (8 :: Word8, spinA (arr ! 5))
                                   ]

rotX2 :: Cube -> Cube
rotX2 (Cube arr) = Cube $ (//) arr [ (1 :: Word8, arr ! 5)
                                   , (2 :: Word8, arr ! 6)
                                   , (3 :: Word8, arr ! 7)
                                   , (4 :: Word8, arr ! 8)
                                   , (5 :: Word8, arr ! 1)
                                   , (6 :: Word8, arr ! 2)
                                   , (7 :: Word8, arr ! 3)
                                   , (8 :: Word8, arr ! 4)
                                   ]

rotZ :: Cube -> Cube
rotZ (Cube arr) = Cube $ (//) arr [ (1 :: Word8, spinA (arr ! 8))
                                  , (2 :: Word8, spinB (arr ! 1))
                                  , (3 :: Word8, spinA (arr ! 4))
                                  , (4 :: Word8, spinB (arr ! 5))
                                  , (5 :: Word8, spinA (arr ! 6))
                                  , (6 :: Word8, spinB (arr ! 3))
                                  , (7 :: Word8, spinA (arr ! 2))
                                  , (8 :: Word8, spinB (arr ! 7))
                                  ]

rotZ' :: Cube -> Cube
rotZ' (Cube arr) = Cube $ (//) arr [ (1 :: Word8, spinA (arr ! 2))
                                   , (2 :: Word8, spinB (arr ! 7))
                                   , (3 :: Word8, spinA (arr ! 6))
                                   , (4 :: Word8, spinB (arr ! 3))
                                   , (5 :: Word8, spinA (arr ! 4))
                                   , (6 :: Word8, spinB (arr ! 5))
                                   , (7 :: Word8, spinA (arr ! 8))
                                   , (8 :: Word8, spinB (arr ! 1))
                                   ]

rotZ2 :: Cube -> Cube
rotZ2 (Cube arr) = Cube $ (//) arr [ (1 :: Word8, arr ! 7)
                                   , (2 :: Word8, arr ! 8)
                                   , (3 :: Word8, arr ! 5)
                                   , (4 :: Word8, arr ! 6)
                                   , (5 :: Word8, arr ! 3)
                                   , (6 :: Word8, arr ! 4)
                                   , (7 :: Word8, arr ! 1)
                                   , (8 :: Word8, arr ! 2)
                                   ]
rotY :: Cube -> Cube
rotY  (Cube arr) = Cube $ (//) arr [ (1 :: Word8, arr ! 4)
                                   , (2 :: Word8, arr ! 1)
                                   , (3 :: Word8, arr ! 2)
                                   , (4 :: Word8, arr ! 3)
                                   , (5 :: Word8, arr ! 6)
                                   , (6 :: Word8, arr ! 7)
                                   , (7 :: Word8, arr ! 8)
                                   , (8 :: Word8, arr ! 5)
                                   ]


rotY' :: Cube -> Cube
rotY' (Cube arr) = Cube $ (//) arr [ (1 :: Word8, arr ! 2)
                                   , (2 :: Word8, arr ! 3)
                                   , (3 :: Word8, arr ! 4)
                                   , (4 :: Word8, arr ! 1)
                                   , (5 :: Word8, arr ! 8)
                                   , (6 :: Word8, arr ! 5)
                                   , (7 :: Word8, arr ! 6)
                                   , (8 :: Word8, arr ! 7)
                                   ]


rotY2 :: Cube -> Cube
rotY2 (Cube arr) = Cube $ (//) arr [ (1 :: Word8, arr ! 3)
                                   , (2 :: Word8, arr ! 4)
                                   , (3 :: Word8, arr ! 1)
                                   , (4 :: Word8, arr ! 2)
                                   , (5 :: Word8, arr ! 7)
                                   , (6 :: Word8, arr ! 8)
                                   , (7 :: Word8, arr ! 5)
                                   , (8 :: Word8, arr ! 6)
                                   ]

solved :: Cube -> Bool
solved cube = (not . null) $ filter (== initCube) $ map (\x -> x $ cube) $
    [ id, rotY, rotY', rotY2
    , rotX, rotY . rotX, rotY2 . rotX, rotY' . rotX
    , rotX', rotY . rotX', rotY2 . rotX', rotY' . rotX'
    , rotX2, rotY . rotX2, rotY2 . rotX2, rotY' . rotX2
    , rotZ, rotY . rotZ, rotY2 . rotZ, rotY' . rotZ
    , rotZ', rotY . rotZ', rotY2 . rotZ', rotY' . rotZ'
    ]


pieceOfU :: Word8 -> Bool
pieceOfU = flip elem [10, 20, 30, 40]

pieceOfD :: Word8 -> Bool
pieceOfD = flip elem [50, 60, 70, 80]

pieceOfL :: Word8 -> Bool
pieceOfL = flip elem [81, 12, 52, 41]

pieceOfR :: Word8 -> Bool
pieceOfR = flip elem [21, 61, 32, 72]

pieceOfF :: Word8 -> Bool
pieceOfF = flip elem [31, 62, 51, 42]

pieceOfB :: Word8 -> Bool
pieceOfB = flip elem [82, 22, 71, 11]

oriented :: Cube -> Bool
oriented (Cube arr) = and (map (\x -> pieceOfU x || pieceOfD x) (elems arr)) ||
                      and (map (\x -> pieceOfL x || pieceOfR x) (elems arr)) ||
                      and (map (\x -> pieceOfB x || pieceOfF x) (elems arr))

orientedPivot :: Cube -> Bool
orientedPivot (Cube arr) = mod (arr ! 8) 10 == 0

readCube :: String -> Cube
readCube = Cube . listArray (1, 8) . map (\x -> read x :: Word8).words 

checkCube :: Cube -> Bool
checkCube (Cube c) = poss && oris
    where
        poss = [1, 2..8] == (map (\x -> div x 10) . sort . elems $ c)
        oris = 0 == (flip mod 3 $ sum . map (\x -> mod x 10) . elems $ c)

--Valid only for DBL-aligned cubes 
encodeOrientation :: Cube -> Word16
encodeOrientation cube = getCube cube 
    |> elems 
    |> take 6 
    |> map (\x -> mod (fromIntegral x) 10 :: Word16)
    |> foldl' (\acc x -> 3 * acc + x) 0

decodeOrientation :: Word16 -> Cube
decodeOrientation number = Cube $ listArray (1, 8) orientations
    where
        padToSix list = replicate (6 - length list) 0 ++ list
        sixCorners = padToSix . map (\x -> fromIntegral x :: Word8) . base3digits $ number
        corner7 = foldl' (+) 0 sixCorners
            |> flip mod 3
            |> \x -> if x == 0 then 0 else 3 - mod x 3
        corner8 = 0
        orientations = zipWith (+) (sixCorners ++ [corner7] ++ [corner8]) [10,20..80]

--Valid only for DBL-aligned cubes
encodePermutation :: Cube -> Word16
encodePermutation cube = getCube cube
    |> elems
    |> take 7
    |> map (\x -> div (fromIntegral x) 10 -1 :: Word16)
    |> encodeLehmer
    |> \x -> zipWith (*) (reverse x) (factorialBaseN (length x))
    |> foldl' (+) 0

decodePermutation :: Word16 -> Cube
decodePermutation number = decodeLehmer number 7
    |> map (\x -> fromIntegral (x + 1) * 10 :: Word8)
    |> (++ [80])
    |> listArray (1, 8)
    |> Cube

tableOfTurnsO :: UArray Int Int
tableOfTurnsO = listArray (0, 6560) $
    concatMap (map (fromIntegral . encodeOrientation) . allTurns . decodeOrientation) [0..728]
    where
        allTurns x = map ($ x) [turnR, turnR', turnR2, turnU, turnU', turnU2, turnF, turnF', turnF2]

tableOfTurnsP :: UArray Int Int
tableOfTurnsP = listArray (0, 5040 * 9) $
    concatMap (map (fromIntegral.encodePermutation) . allTurns . decodePermutation) [0..5039]
    where
        allTurns x = map ($ x) [turnR, turnR', turnR2, turnU, turnU', turnU2, turnF, turnF', turnF2]


oTurnR  state = tableOfTurnsO ! (9 * state    )
oTurnR' state = tableOfTurnsO ! (9 * state + 1)
oTurnR2 state = tableOfTurnsO ! (9 * state + 2)
oTurnU  state = tableOfTurnsO ! (9 * state + 3)
oTurnU' state = tableOfTurnsO ! (9 * state + 4)
oTurnU2 state = tableOfTurnsO ! (9 * state + 5)
oTurnF  state = tableOfTurnsO ! (9 * state + 6)
oTurnF' state = tableOfTurnsO ! (9 * state + 7)
oTurnF2 state = tableOfTurnsO ! (9 * state + 8)

pTurnR  state = tableOfTurnsP ! (9 * state    )
pTurnR' state = tableOfTurnsP ! (9 * state + 1)
pTurnR2 state = tableOfTurnsP ! (9 * state + 2)
pTurnU  state = tableOfTurnsP ! (9 * state + 3)
pTurnU' state = tableOfTurnsP ! (9 * state + 4)
pTurnU2 state = tableOfTurnsP ! (9 * state + 5)
pTurnF  state = tableOfTurnsP ! (9 * state + 6)
pTurnF' state = tableOfTurnsP ! (9 * state + 7)
pTurnF2 state = tableOfTurnsP ! (9 * state + 8)

oTurns = [oTurnR, oTurnR', oTurnR2, oTurnU, oTurnU', oTurnU2, oTurnF, oTurnF', oTurnF2]
pTurns = [pTurnR, pTurnR', pTurnR2, pTurnU, pTurnU', pTurnU2, pTurnF, pTurnF', pTurnF2]

decodeTurns :: [Int] -> String
decodeTurns = intercalate " " . map (allTurns !!)
    where
        allTurns = ["R", "R'", "R2", "U", "U'", "U2", "F", "F'", "F2"]

--  BLD, FRD and so on (case-insensitive)
letterRepr2Cube :: String -> Cube
letterRepr2Cube = words |>> map  (letters2corner . map toUpper) |>> listArray (1,8) |>> Cube
    where
        letters2corner ls =
            case ls of
                "ULB" -> 10
                "BUL" -> 11
                "LBU" -> 12
                "UBR" -> 20
                "RUB" -> 21
                "BRU" -> 22
                "URF" -> 30
                "FUR" -> 31
                "RFU" -> 32
                "UFL" -> 40
                "LUF" -> 41
                "FLU" -> 42
                "DLF" -> 50
                "FDL" -> 51
                "LFD" -> 52
                "DFR" -> 60
                "RDF" -> 61
                "FRD" -> 62
                "DRB" -> 70
                "BDR" -> 71
                "RBD" -> 72
                "DBL" -> 80
                "LDB" -> 81
                "BLD" -> 82
                _     -> error $ "Incorrect code: " ++ show ls
