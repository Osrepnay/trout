module Trout.Search.Eval
  ( totalMaterialScore,
    materialScore,
    virtMobile,
    passerRows,
    countDoubledPawns,
    mobilityMults,
    safetyMultMg,
    safetyMultEg,
    passersMg,
    passersEg,
    doubledPenMg,
    doubledPenEg,
    bishopPairMg,
    bishopPairEg,
    tempoMg,
    tempoEg,
    eval,
  )
where

import Data.Bits
  ( complement,
    countLeadingZeros,
    countTrailingZeros,
    popCount,
    (!<<.),
    (!>>.),
    (.&.),
    (.|.),
  )
import Data.Int (Int32)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Vector.Primitive qualified as PV
import Trout.Bitboard
  ( Bitboard,
    fileA,
    fileB,
    fileC,
    fileD,
    fileE,
    fileF,
    fileG,
    fileH,
    foldSqs,
    rank1,
    rank2,
    rank3,
    rank4,
    rank5,
    rank6,
    rank7,
    rank8,
  )
import Trout.Game (Game (..))
import Trout.Game.Board (Board (..), Pieces, colorOccupancy, occupancy, pieceBitboard, pieceTypeBitboard)
import Trout.Game.MoveGen (kingTable, knightTable)
import Trout.Game.MoveGen.Sliding.Magic (bishopMovesMagic, rookMovesMagic)
import Trout.Piece (Color (..), Piece (..), PieceType (..), colorSign)
import Trout.Search.PieceSquareTables (pstEval)

-- 24: all pieces, 0: none
-- pawns don't count, bishops and knights count 1, rooks 2, queens 4
-- taken from pesto/ethereal/fruit
totalMaterialScore :: Board -> Int32
totalMaterialScore board =
  fromIntegral $
    popCount (pieceTypeBitboard Knight pieces .|. pieceTypeBitboard Bishop pieces)
      + 2 * popCount (pieceTypeBitboard Rook pieces)
      + 4 * popCount (pieceTypeBitboard Queen pieces)
  where
    pieces = boardPieces board
{-# INLINEABLE totalMaterialScore #-}

-- for current side
materialScore :: Game -> Int32
materialScore game =
  fromIntegral $
    popCount (getBB Knight .|. getBB Bishop)
      + 2 * popCount (getBB Rook)
      + 4 * popCount (getBB Queen)
  where
    getBB p = pieceBitboard (Piece turn p) pieces
    board = gameBoard game
    pieces = boardPieces board
    turn = boardTurn board
{-# INLINEABLE materialScore #-}

-- these all pretend players can capture their own pieces because that's good for protection
-- it's untested if this is actually better though
-- it's definitely easier
mobility :: Board -> Piece -> Int
mobility (Board {boardPieces = pieces}) (Piece color pieceType) = case pieceType of
  -- no en passant, a lot of complexity for not much benefit
  Pawn -> case color of
    White ->
      let normals = pieceBB !<<. 8 .&. complement block
          doubles = (normals .&. rank3) !<<. 8 .&. complement block
          leftCaptures = (pieceBB .&. complement fileA) !<<. 7 .&. block
          rightCaptures = (pieceBB .&. complement fileH) !<<. 9 .&. block
       in popCount (normals .|. doubles) + popCount leftCaptures + popCount rightCaptures
    Black ->
      let normals = pieceBB !>>. 8 .&. complement block
          doubles = (normals .&. rank6) !>>. 8 .&. complement block
          leftCaptures = (pieceBB .&. complement fileA) !>>. 9 .&. block
          rightCaptures = (pieceBB .&. complement fileH) !>>. 7 .&. block
       in popCount (normals .|. doubles) + popCount leftCaptures + popCount rightCaptures
  Knight -> foldSqs (\a sq -> a + popCount (knightTable `PV.unsafeIndex` sq)) 0 pieceBB
  Bishop -> foldSqs (\a sq -> a + popCount (bishopMovesMagic block sq)) 0 pieceBB
  Rook -> foldSqs (\a sq -> a + popCount (rookMovesMagic block sq)) 0 pieceBB
  Queen ->
    foldSqs
      (\a sq -> a + popCount (bishopMovesMagic block sq .|. rookMovesMagic block sq))
      0
      pieceBB
  King -> foldSqs (\a sq -> a + popCount (kingTable `PV.unsafeIndex` sq)) 0 pieceBB
  where
    block = occupancy pieces
    pieceBB = pieceBitboard (Piece color pieceType) pieces
{-# NOINLINE mobility #-}

virtMobile :: Color -> Pieces -> Int
virtMobile color pieces = popCount movez
  where
    block = colorOccupancy color pieces
    king = pieceBitboard (Piece color King) pieces
    kingSq = countTrailingZeros king
    movez = bishopMovesMagic block kingSq .|. rookMovesMagic block kingSq
{-# INLINE virtMobile #-}

-- returns the number of passed pawns in each row
-- crude and not fully correct but it doesn't really need to be (?)
passerRows :: Color -> Bitboard -> Bitboard -> [Int]
passerRows color pawns oppPawns =
  catMaybes $
    ( \(col, neighbors) ->
        -- pawn on column exists and
        -- all relevant columns (neighbors and current) are free of opponent pawns
        -- assumes there is only one pawn here
        let pawnSq = sqFinder (pawns .&. col)
            hasPawn = pawnSq >= 0 && pawnSq < 64
            pawnRow = pawnSq `quot` 8
            decoloredRow = if color == White then pawnRow else 7 - pawnRow
         in if hasPawn && (neighbors .&. activeMasks `PV.unsafeIndex` pawnRow .&. oppPawns) == 0
              then Just decoloredRow
              else Nothing
    )
      <$> relevantCols
  where
    mkCols _ [] = error "what?"
    mkCols prev [col] = [(col, col .|. fromMaybe 0 prev)]
    mkCols prev (col : nextCol : cs) =
      (col, col .|. nextCol .|. fromMaybe 0 prev)
        : mkCols (Just col) (nextCol : cs)
    relevantCols = mkCols Nothing [fileA, fileB, fileC, fileD, fileE, fileF, fileG, fileH]

    -- masks to only check squares ahead of pawn
    ranks = [rank1, rank2, rank3, rank4, rank5, rank6, rank7, rank8]
    genMasks rs =
      PV.fromList $
        snd $
          foldr
            (\r (currMask, ms) -> (currMask .|. r, currMask : ms))
            (0, [])
            rs
    whiteMasks = genMasks ranks
    blackMasks = PV.reverse $ genMasks $ reverse ranks
    activeMasks = case color of
      White -> whiteMasks
      Black -> blackMasks

    sqFinder bb = case color of
      White -> 63 - countLeadingZeros bb
      Black -> countTrailingZeros bb
{-# INLINE passerRows #-}

countDoubledPawns :: Bitboard -> Int
countDoubledPawns pawns =
  -- manual loop unrolling, my favorite!
  popCount pawns
    - hasPawn fileA
    - hasPawn fileB
    - hasPawn fileC
    - hasPawn fileD
    - hasPawn fileE
    - hasPawn fileF
    - hasPawn fileG
    - hasPawn fileH
  where
    -- bit twiddling hack, if masked has any bits set it returns 1 (0 otherwise)
    hasPawn col = fromIntegral ((masked .|. -masked) !>>. 63)
      where
        masked = pawns .&. col
{-# INLINE countDoubledPawns #-}

mobilityMults :: PV.Vector Int32
mobilityMults = PV.fromList [114, 88, 110, 37, 72, 45, 65, 69, 21, 110, 43, 115]

safetyMultMg, safetyMultEg :: Int32
(safetyMultMg, safetyMultEg) = (55, -7)

passersMg, passersEg :: PV.Vector Int32
passersMg = PV.fromList [0, -172, -222, -114, 179, 835, 462, 0]
passersEg = PV.fromList [0, 20, 109, 328, 584, 731, -193, 0]

doubledPenMg, doubledPenEg :: Int32
(doubledPenMg, doubledPenEg) = (78, 274)

bishopPairMg, bishopPairEg :: Int32
(bishopPairMg, bishopPairEg) = (238, 806)

tempoMg, tempoEg :: Int32
(tempoMg, tempoEg) = (51, -6)

eval :: Board -> Int32
eval board =
  (`quot` 240) $
    tempoBonus
      + fromIntegral (colorSign (boardTurn board))
        * ( pstEvalValue
              + mobilityValue
              + scaledKingSafety
              + scaledPasserScore
              + scaledDoubleDiff
              + scaledBishopPairDiff
          )
  where
    pieces = boardPieces board
    getBB color = ($ pieces) . pieceBitboard . Piece color
    mgPhase = totalMaterialScore board
    egPhase = 24 - mgPhase
    pst bb p = pstEval bb p mgPhase egPhase
    pstEvalValue =
      pst (getBB White Pawn) Pawn 0
        - pst (getBB Black Pawn) Pawn 56
        + pst (getBB White Knight) Knight 0
        - pst (getBB Black Knight) Knight 56
        + pst (getBB White Bishop) Bishop 0
        - pst (getBB Black Bishop) Bishop 56
        + pst (getBB White Rook) Rook 0
        - pst (getBB Black Rook) Rook 56
        + pst (getBB White Queen) Queen 0
        - pst (getBB Black Queen) Queen 56
        + pst (getBB White King) King 0
        - pst (getBB Black King) King 56

    mobilityValue =
      sum
        [ (mgMult * mgPhase + egMult * egPhase)
            * fromIntegral (colorSign c)
            * fromIntegral (mobility board (Piece c p))
        | c <- [White, Black],
          (p, mgMult, egMult) <-
            [ (Pawn, mobilityMults `PV.unsafeIndex` 0, mobilityMults `PV.unsafeIndex` 1),
              (Knight, mobilityMults `PV.unsafeIndex` 2, mobilityMults `PV.unsafeIndex` 3),
              (Bishop, mobilityMults `PV.unsafeIndex` 4, mobilityMults `PV.unsafeIndex` 5),
              (Rook, mobilityMults `PV.unsafeIndex` 6, mobilityMults `PV.unsafeIndex` 7),
              (Queen, mobilityMults `PV.unsafeIndex` 8, mobilityMults `PV.unsafeIndex` 9),
              (King, mobilityMults `PV.unsafeIndex` 10, mobilityMults `PV.unsafeIndex` 11)
            ]
        ]

    kingSafety = virtMobile Black pieces - virtMobile White pieces
    scaledKingSafety = fromIntegral kingSafety * (mgPhase * safetyMultMg + egPhase * safetyMultEg)

    whitePawns = pieceBitboard (Piece White Pawn) pieces
    blackPawns = pieceBitboard (Piece Black Pawn) pieces
    mkPasserScore rs =
      sum $
        ( \r ->
            mgPhase * passersMg `PV.unsafeIndex` r
              + egPhase * passersEg `PV.unsafeIndex` r
        )
          <$> rs
    scaledPasserScore =
      mkPasserScore (passerRows White whitePawns blackPawns)
        - mkPasserScore (passerRows Black blackPawns whitePawns)

    doubledDiff = fromIntegral $ countDoubledPawns (getBB Black Pawn) - countDoubledPawns (getBB White Pawn)
    scaledDoubleDiff = doubledDiff * (mgPhase * doubledPenMg + egPhase * doubledPenEg)

    hasPair c = fromIntegral (popCount (pieceBitboard (Piece c Bishop) pieces) !>>. 1)
    bishopPairDiff = hasPair White - hasPair Black
    scaledBishopPairDiff = bishopPairDiff * (mgPhase * bishopPairMg + egPhase * bishopPairEg)

    tempoBonus = mgPhase * tempoMg + egPhase * tempoEg
