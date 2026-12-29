{-# LANGUAGE OverloadedStrings #-}
-- | Going back from a use to the map below it, when the two have the points in different places. How far each point is
-- off is a value on the points; an arrow whose two ends are off alike has kept its direction and its length. So the points
-- fall into pieces, each moved as a whole, and a person is asked once for each piece that is off. docs/back.md.
module Use.Back (Piece (..), Take (..), pieces, bent, asks, answered, settled) where

import Control.Monad (forM, unless)
import Data.Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.Graph (flattenSCC, stronglyConnComp)
import Data.List (sortOn)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Use.Rows

-- | Points joined by arrows that are as they were, the first listed first, and how far all of them are off (Nothing: the
-- map has no place for them yet).
data Piece = Piece { off :: Maybe Place, with :: [Id] } deriving (Eq, Show)

-- | The map's places are left, or those of the use, made with these parameters, are taken.
data Take = Keep | As Value deriving (Eq, Show)

type Places = M.Map Id Place

offs :: Table -> Places -> Either String (M.Map Id (Maybe Place))
offs t new = M.fromList <$> forM (points t) (\p@(i, _) -> do
  old <- placeOf p
  Right (i, do { (x, y) <- old; (x', y') <- M.lookup i new; Just (rounded (x' - x), rounded (y' - y)) }))

-- | All pieces, as listed, those that are not off too.
pieces :: Table -> Places -> Either String [Piece]
pieces t new = do
  d <- offs t new
  let same = [(a, b) | (_, a, b) <- relations t, d M.! a == d M.! b]
      near = M.fromListWith (<>) ([(a, [b]) | (a, b) <- same] <> [(b, [a]) | (a, b) <- same])
      number = M.fromList (zip (map fst (points t)) [0 :: Int ..])
      joined = [sortOn (number M.!) (flattenSCC c) | c <- stronglyConnComp [(i, i, M.findWithDefault [] i near) | (i, _) <- points t]]
  Right [Piece (d M.! i) is | is@(i : _) <- sortOn (map (number M.!) . take 1) joined]

-- | The arrows whose direction or length is another: those between two pieces.
bent :: Table -> Places -> Either String [Id]
bent t new = do
  d <- offs t new
  Right [i | (i, a, b) <- relations t, d M.! a /= d M.! b]

-- | The pieces that are off, each with what was answered: the column @back@ of its first point, if that was said of this very
-- piece, as far off as it is now.
asks :: Table -> Places -> Either String [(Piece, Maybe Take)]
asks t new = do
  ps <- pieces t new
  Right [(p, taken p) | p <- ps, off p /= Just (0, 0)]
  where
    taken p = do
      i : _ <- Just (with p)
      r <- lookup i (points t)
      Right (Just o) <- Just (column "back" (i, r))
      k <- case KM.lookup "take" o of
        Just (String "map") -> Just Keep
        Just v@(Object _) -> Just (As v)
        _ -> Nothing
      if answered p k == Object o then Just k else Nothing

-- | An answer as the column @back@ has it.
answered :: Piece -> Take -> Value
answered p k = object ["take" .= (case k of Keep -> String "map"; As v -> v), "off" .= off p, "with" .= with p]

-- | What to write in the map, by point: the use's places, as made with the parameters taken. Nothing said for all: as each
-- piece was answered, and none may be left.
settled :: (Value -> Either String Places) -> Maybe Take -> Table -> Places -> Either String [(Id, Place)]
settled made whole t new = case whole of
 Just Keep -> Right []
 Just (As v) -> do
  there <- made v
  d <- offs t there
  Right [(i, at) | (i, _) <- points t, d M.! i /= Just (0, 0), Just at <- [M.lookup i there]]
 Nothing -> do
  ps <- asks t new
  let left = [T.unpack i | (Piece _ (i : _), Nothing) <- ps]
  unless (null left) (Left ("not answered: " <> unwords left))
  concat <$> sequence [(\there -> [(i, at) | i <- with p, Just at <- [M.lookup i there]]) <$> made v | (p, Just (As v)) <- ps]
