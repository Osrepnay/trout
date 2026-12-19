module Trout.Search.Node (NodeType (..), NodeResult (..), mkNodeResult, nodeUsable) where

import Data.Bits (complement, (.&.))
import Data.Int (Int32)
import Foreign (Ptr, Storable (..), castPtr)

data NodeType
  = AllNode -- failed low, move is "too bad"
  | ExactNode -- not fail high or fail low
  | CutNode -- failed high/beta cutoff, move is "too good"
  deriving (Enum, Eq, Show)

data NodeResult = NodeResult
  { nodeResScore :: !Int32,
    nodeResType :: !NodeType
  }
  deriving (Eq, Show)

-- integrated bounds and values
toIbv :: NodeResult -> Int32
toIbv (NodeResult score nodeType) =
  4 * score + fromIntegral (fromEnum nodeType) - 1

fromIbv :: Int32 -> NodeResult
fromIbv ibv = NodeResult (rounded `quot` 4) (toEnum (fromIntegral (diff + 1)))
  where
    rounded = (ibv + 1) .&. complement 3
    diff = ibv - rounded

mkNodeResult :: Int32 -> Int32 -> Int32 -> NodeResult
mkNodeResult alpha beta score
  | score <= alpha = NodeResult score AllNode
  | score >= beta = NodeResult score CutNode
  | otherwise = NodeResult score ExactNode

-- checks whether the noderesult can give
-- any useful information given the bounds
-- e.g. exact score or exceeding bounds
nodeUsable :: Int32 -> Int32 -> NodeResult -> Bool
nodeUsable alpha beta (NodeResult s t) =
  t == ExactNode
    || t == AllNode && s <= alpha
    || t == CutNode && s >= beta

instance Storable NodeResult where
  sizeOf :: NodeResult -> Int
  sizeOf _ = sizeOf (undefined :: Int32)
  alignment :: NodeResult -> Int
  alignment _ = alignment (undefined :: Int32)
  peek :: Ptr NodeResult -> IO NodeResult
  peek ptr = do
    score <- peek (castPtr ptr)
    pure $ fromIbv score
  poke :: Ptr NodeResult -> NodeResult -> IO ()
  poke ptr res = do
    poke (castPtr ptr) (toIbv res)
