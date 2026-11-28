module Cube where

import Data.Array.Unboxed
import Data.Word
import Data.List (sort)
import Helpers
newtype Cube = Cube { unWrap :: UArray Word8 Word8 } deriving (Eq)

initCube :: Cube
initCube = Cube $ listArray (1, 8) [10 * i | i <- [1..8]]

instance Show Cube where
    show (Cube arr) = show (arr ! 1) ++ " " ++ show (arr ! 2) ++ "\n" ++ show (arr ! 4) ++ " " ++ show (arr ! 3) ++
        "\n=====\n" ++ show (arr ! 5) ++  " " ++ show (arr ! 6) ++ "\n" ++ show (arr ! 8) ++ " " ++ show (arr ! 7)

spinA :: Word8 -> Word8
{-# INLINE spinA #-}
spinA x = x - mod x 10 + mod (mod x 10 + 1) 3

spinB :: Word8 -> Word8
{-# INLINE spinB #-}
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
{-# INLINE pieceOfU #-}
pieceOfU = flip elem [10, 20, 30, 40]

pieceOfD :: Word8 -> Bool
{-# INLINE pieceOfD #-}
pieceOfD = flip elem [50, 60, 70, 80]

pieceOfL :: Word8 -> Bool
{-# INLINE pieceOfL #-}
pieceOfL = flip elem [81, 12, 52, 41]

pieceOfR :: Word8 -> Bool
{-# INLINE pieceOfR #-}
pieceOfR = flip elem [21, 61, 32, 72]

pieceOfF :: Word8 -> Bool
{-# INLINE pieceOfF #-}
pieceOfF = flip elem [31, 62, 51, 42]

pieceOfB :: Word8 -> Bool
{-# INLINE pieceOfB #-}
pieceOfB = flip elem [82, 22, 71, 11]

oriented :: Cube -> Bool
{-# INLINE oriented #-}
oriented (Cube arr) = and (map (\x -> upPiece x || downPiece x) (elems arr)) ||
                      and (map (\x -> leftPiece x || rightPiece x) (elems arr)) ||
                      and (map (\x -> backPiece x || frontPiece x) (elems arr))

orientedPivot :: Cube -> Bool
{-# INLINE orientedPivot #-}
orientedPivot (Cube arr) = mod (arr ! 8) 10 == 0

getCube :: String -> Cube
{-# INLINE getCube #-}
getCube = Cube . listArray (1, 8) . map (\x -> read x :: Word8).words 

checkCube :: Cube -> Bool
checkCube (Cube c) = poss && oris
    where
        poss = [1, 2..8] == (map (\x -> div x 10) . sort . elems $ c)
        oris = 0 == (flip mod 3 $ sum . map (\x -> mod x 10) . elems $ c)
