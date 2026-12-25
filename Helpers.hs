{-# LANGUAGE OverloadedStrings #-}
module Helpers where

import Data.Array.Unboxed
import Data.Word
import qualified Data.ByteString as BS
import qualified Data.List as L
import qualified Data.Bits as B

words' :: BS.ByteString -> [BS.ByteString]
words' str | str == "" = []
           | BS.head str == 32 = words' . BS.tail $ str
           | otherwise = BS.takeWhile (/= 32) str : (words' $ BS.dropWhile (/= 32) str)

(|>) = flip ($)
(|>>) = flip (.)

showBytes :: (Show a, Num a) => Word16 -> [a]
showBytes x = map (\i -> if B.testBit x i then 1 else 0) [0..31]

base3digits :: Word16 -> [Word8]
base3digits 0 = [0]
base3digits x = b3d [] x
    where
        b3d acc x
            | x == 0 = acc
            | otherwise = let x' = fromIntegral (mod x 3 ) :: Word8 in b3d (x' : acc) (div x 3)

encodeLehmer :: (Num a, Ord a) => [a] -> [a]
encodeLehmer [x] = []
encodeLehmer (x:xs) =
    let count = filter (< x) xs |> length |> fromIntegral
    in count : encodeLehmer xs
{-
encodeLehmer = encodeLehmer' []
    where
        encodeLehmer' acc [x] = acc
        encodeLehmer' acc (x:xs) =  let
            count = filter (\y -> y < x) xs |> length |> fromIntegral
            in encodeLehmer' (count:acc) xs
-}

factorialBaseN n = take n . drop 1 . snd $ L.mapAccumL (\a b -> (a * b, a)) 1 [1,2..]
factorialBase = drop 1 . snd $ L.mapAccumL (\s a -> (s*a, s)) 1 [1,2..]

decodeLehmer :: Word16 -> Int -> [Word16]
decodeLehmer code n = let
    fb = reverse $ 0 : factorialBaseN (n-1)
    indexLehmer = snd $ L.mapAccumL (\s a -> if a == 0 then (0, 0) else (mod s a, div s a)) code fb
    values = take n [0..]
    in snd $ L.mapAccumL (\s a -> let a' = fromIntegral a in (s L.\\ [s !! a'], s !! a')) values indexLehmer

dumpListToString :: Show a => [a] -> String
dumpListToString = L.intercalate " " . map show
