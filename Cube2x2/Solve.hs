module Cube2x2.Solve where

import Data.Word (Word8, Word16, Word32)
import Data.Bits
import Control.Monad
import Control.Monad.ST
import Data.Array.ST
import Data.Array.Unboxed
import Data.Array.Base (unsafeAt, unsafeRead, unsafeWrite)
import Data.STRef
import Cube2x2.Cube
import System.Directory (doesFileExist)
import qualified Data.ByteString as B
import Helpers ((|>))

type Cell = (Int, Int)

type Table = UArray Int Int

nO, nP, nCells :: Int
nO = 729
nP = 5040
nCells = nO * nP

-- turn n from cell c (with division; required outside the main loop)
step :: Table -> Table -> Int -> Int -> Int
step tw pm n c =
  let (o, p) = c `quotRem` nP
  in unsafeAt tw (9 * o + n) * nP + unsafeAt pm (9 * p + n)

unvisited :: Word8
unvisited = 0x3F            -- "visited" flag + depth 31, type 0

encode :: Int -> Int -> Word8
encode d t = fromIntegral (t `shiftL` 6 .|. d)

depthOf, typeOf :: Word8 -> Int
depthOf w = fromIntegral (w .&. 0x1F)
typeOf  w = fromIntegral (w `shiftR` 6)

moveType :: Int -> Int     -- moves 0..8 → types 1..3
moveType n = n `div` 3 + 1

inv :: Int -> Int
inv n = case n `mod` 3 of
  0 -> n + 1   -- direct ↔ inverted
  1 -> n - 1
  _ -> n       -- 2x is self-inverted

-- validate moves tables before usage
checkTables :: Table -> Table -> Bool
checkTables tw pm = ok tw nO && ok pm nP
  where
    ok tbl size = and
      [ tbl ! (9 * (tbl ! (9 * s + n)) + inv n) == s
      | s <- [0 .. size - 1], n <- [0 .. 8] ]

-- warning: higher computational load!
-- run only in -O2-compiled code or
-- use "loadTable" instead
bfsTable :: Table -> Table -> Int -> UArray Int Word8
bfsTable tw pm start = runSTUArray $ do
  t <- newArray (0, nCells - 1) unvisited
  unsafeWrite t start 0x00
  cnt <- newSTRef (0 :: Int)
  let level d = do
        writeSTRef cnt 0
        forM_ [0 .. nO - 1] $ \o ->
          forM_ [0 .. nP - 1] $ \p -> do
            w <- unsafeRead t (o * nP + p)
            when (w .&. 0x3F == fromIntegral d) $ do
              let ty = typeOf w
              forM_ [0 .. 8] $ \n ->
                when (moveType n /= ty) $ do
                  let u = unsafeAt tw (9 * o + n) * nP
                        + unsafeAt pm (9 * p + n)
                  wu <- unsafeRead t u
                  when (testBit wu 5) $ do
                    unsafeWrite t u (encode (d + 1) (moveType n))
                    modifySTRef' cnt (+ 1)
        readSTRef cnt
      go d = do
        k <- level d
        when (k > 0 && d < 30) $ go (d + 1)
  go 0
  pure t

solve :: Table -> Table -> UArray Int Word8 -> Int -> [Int]
solve tw pm t = go
  where
    go c
      | d == 0    = []
      | otherwise =
          case [ m | n <- [3 * (ty - 1) .. 3 * ty - 1]
                   , let m = inv n
                   , depthOf (unsafeAt t (step tw pm m c)) == d - 1 ] of
            (m : _) -> m : go (step tw pm m c)
            []      -> error "Corrupted table"
      where
        w  = unsafeAt t c
        d  = depthOf w
        ty = typeOf w

-- assuming the table of encoded cube states is precomputed
-- and available at the expected path
loadTable :: IO (UArray Int Word8)
loadTable = do
    let pathToTable = "table.bin"
    tableExists <- doesFileExist pathToTable
    if tableExists
        then
            listArray (0, nCells - 1) . B.unpack <$> B.readFile pathToTable
        else do
            let table = bfsTable tableOfTurnsO tableOfTurnsP 0
            B.writeFile "table.bin" . B.pack . elems $ table
            return table  

-- get stats on amount of states at each possible distance from "solved"
histogram :: UArray Int Word8 -> UArray Int Int
histogram t = accumArray (+) 0 (0, 31) [ (depthOf w, 1) | w <- elems t ]
