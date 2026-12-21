module Main (main) where

import Data.Char (chr, ord)
import Data.Functor ((<&>))
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Text.IO qualified as TIO
import Numeric (showFFloat)
import PgnParse (parsePgns, playPgn)
import System.Environment (getArgs)
import System.Random (newStdGen)
import System.Random.Shuffle (shuffle')
import Text.Megaparsec (errorBundlePretty, parse)
import Trout.Game (Game (..))
import Trout.Game.Board (Board (..), canCastle, getPiece)
import Trout.Piece (Color (..), Piece (..), PieceType (..))

gameToFen :: Game -> String
gameToFen
  ( Game
      { gameHistory = _,
        gameHalfmove = halfmove,
        gameBoard = board,
        game50MovePlies = plies
      }
    ) =
    unwords
      [ piecesStr,
        turnStr,
        castlingStr,
        enPassantStr,
        halfmoveStr,
        fullmoveStr
      ]
    where
      pieceToLetter (Piece c p) = case c of
        White -> case p of
          Pawn -> 'P'
          Knight -> 'N'
          Bishop -> 'B'
          Rook -> 'R'
          Queen -> 'Q'
          King -> 'K'
        Black -> case p of
          Pawn -> 'p'
          Knight -> 'n'
          Bishop -> 'b'
          Rook -> 'r'
          Queen -> 'q'
          King -> 'k'
      showEmpties 0 = ""
      showEmpties e = show e
      -- iterate through each col
      piecesRow r =
        let (lastEmpties, lastFen) =
              foldl'
                ( \(empties, fen) c ->
                    case getPiece (sq c) (boardPieces board) of
                      Just p -> (0, fen ++ showEmpties empties ++ [pieceToLetter p])
                      Nothing -> (empties + 1, fen)
                )
                (0 :: Int, "")
                [0 .. 7]
         in lastFen ++ showEmpties lastEmpties
        where
          sq c = r * 8 + c
      piecesStr = intercalate "/" $ piecesRow <$> [7, 6 .. 0]

      turnStr = case boardTurn board of
        White -> "w"
        Black -> "b"

      hyphenate "" = "-"
      hyphenate str = str

      castlingStr =
        hyphenate $
          ( if canCastle White True (boardCastling board)
              then "K"
              else ""
          )
            ++ ( if canCastle White False (boardCastling board)
                   then "Q"
                   else ""
               )
            ++ ( if canCastle Black True (boardCastling board)
                   then "k"
                   else ""
               )
            ++ ( if canCastle Black False (boardCastling board)
                   then "q"
                   else ""
               )
      enPassantCaptureSq
        | boardTurn board == White = (+ 8) <$> boardEnPassant board
        | otherwise = (subtract 8) <$> boardEnPassant board
      enPassantStr =
        fromMaybe "-" $
          enPassantCaptureSq <&> \sq ->
            [ chr (sq `rem` 8 + ord 'a'),
              chr (sq `quot` 8 + ord '1')
            ]

      halfmoveStr = show halfmove
      fullmoveStr = show (plies `quot` 2 + 1)

main :: IO ()
main = do
  args <- getArgs
  let filename = case args of
        (x : _) -> x
        [] -> error "no file provided as argument"
  fileContents <- TIO.readFile filename
  let parsed = parse parsePgns filename fileContents
  case parsed of
    Left err -> putStrLn (errorBundlePretty err)
    Right pgns -> do
      -- let allGames = concat $ shuffle' (playPgn <$> pgns)
      allGames <-
        concat
          <$> traverse
            ( \pgn -> do
                gen <- newStdGen
                let pgnGames = playPgn pgn
                pure (take 25 (shuffle' pgnGames (length pgnGames) gen))
            )
            pgns
      mapM_ (\(game, score) -> putStrLn $ gameToFen game ++ " [" ++ showFFloat (Just 1) score "]") allGames
