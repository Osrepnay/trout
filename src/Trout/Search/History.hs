module Trout.Search.History
  ( HistTable,
    newHistTable,
    maxHist,
    maxHistScore,
    mkHistKey,
    addHist,
    getHist,
    addContHist,
    getContHist,
    decayHist,
  )
where

import Data.Foldable (traverse_)
import Data.Int (Int32)
import Data.Vector.Primitive.Mutable qualified as MPV
import Trout.Game.Move (Move (..))
import Trout.Piece (Color)

type HistTable = MPV.IOVector Int32

contHistPly :: Int
contHistPly = 1

newHistTable :: IO HistTable
newHistTable = MPV.replicate (2 * 6 * 64 * (2 * 6 * 64 + 1)) 0

-- maximum value stored in history table
maxHist :: Int32
maxHist = 10000

maxHistScore :: Int32
maxHistScore = maxHist * (fromIntegral contHistPly + 1)

mkHistKey :: Color -> Move -> Int
mkHistKey color move =
  fromEnum color * 6 * 64
    + fromEnum (movePiece move) * 64
    + moveTo move

addHist :: HistTable -> Int32 -> Int -> IO ()
addHist history bonus key =
  MPV.modify
    history
    (\curr -> curr + bonus - abs bonus * curr `quot` maxHist)
    key

addContHist :: HistTable -> Int32 -> Int -> Int -> IO ()
addContHist history bonus keyPre key = addHist history bonus ((keyPre + 1) * 2 * 6 * 64 + key)

getHist :: HistTable -> Int -> IO Int32
getHist = MPV.unsafeRead

getContHist :: HistTable -> Int -> Int -> IO Int32
getContHist history keyPre key = getHist history ((keyPre + 1) * 2 * 6 * 64 + key)

decayHist :: HistTable -> IO ()
decayHist history =
  traverse_
    (MPV.modify history (\h -> h * 1 `quot` 2))
    [0 .. MPV.length history - 1]
