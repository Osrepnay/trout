module Trout.Search.Worthiness
  ( pawnWorth,
    knightWorth,
    bishopWorth,
    rookWorth,
    queenWorth,
    kingWorth,
    lossWorth,
    winWorth,
    drawWorth,
    pieceWorth,
    scoreIsMate,
    scoreIsLosing,
  )
where

import Data.Int (Int32)
import Trout.Piece (PieceType (..))

-- based on centipawns
pawnWorth :: Int32
knightWorth :: Int32
bishopWorth :: Int32
rookWorth :: Int32
queenWorth :: Int32
kingWorth :: Int32
-- mind the first and last row being 0
pawnWorth = 100

knightWorth = 435

bishopWorth = 487

rookWorth = 703

queenWorth = 1360

kingWorth = 100000000

pieceWorth :: PieceType -> Int32
pieceWorth Pawn = pawnWorth
pieceWorth Knight = knightWorth
pieceWorth Bishop = bishopWorth
pieceWorth Rook = rookWorth
pieceWorth Queen = queenWorth
pieceWorth King = kingWorth

lossWorth :: Int32
lossWorth = -kingWorth

winWorth :: Int32
winWorth = kingWorth

drawWorth :: Int32
drawWorth = 0

-- whether score is winworth/lossworth with allowances for the halfmove added
scoreIsMate :: Int32 -> Bool
scoreIsMate score = abs (abs score - winWorth) < 100000

scoreIsLosing :: Int32 -> Bool
scoreIsLosing score = score < -100000
