{-# LANGUAGE OverloadedStrings #-}
-- | Going back from a use to the map below it, when the two have the points in different places. How far each point is
-- off is a value on the points; an arrow whose two ends are off alike has kept its direction and its length. So the points
-- fall into pieces, each moved as a whole, and a person is asked once for each piece that is off. docs/back.md.
module Use.Back (Piece (..), Take (..), pieces, bent, asks, answered, settled) where

import Control.Monad (forM, unless)
import Data.Aeson
import Data.Graph (flattenSCC, stronglyConnComp)
import Data.List (sortOn)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import Use.Rows

-- | Points joined by arrows that are as they were, the first listed first, and how far all of them are off (Nothing: the
-- map has no place for them yet).
data Piece = Piece { off :: Maybe Place, with :: [Id] } deriving (Eq, Show)

-- | The map's places are left, or the use's are taken.
data Take = Map | Use deriving (Eq, Show)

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
      Object o <- lookup (concat (take 1 (map T.unpack (with p)))) [(T.unpack i, v) | (i, r) <- points t, Right (Just v) <- [column "back" (i, r)]]
      case [k | k <- [Map, Use], answered p k == Object o] of
        k : _ -> Just k
        [] -> Nothing

-- | An answer as the column @back@ has it.
answered :: Piece -> Take -> Value
answered p k = object ["take" .= (case k of Map -> "map"; Use -> "use" :: Text), "off" .= off p, "with" .= with p]

-- | What to write in the map, by point: the use's places. Nothing said for all: as each piece was answered, and none may be
-- left.
settled :: Maybe Take -> Table -> Places -> Either String [(Id, Place)]
settled whole t new = do
  ps <- asks t new
  let left = [T.unpack i | whole == Nothing, (Piece _ (i : _), Nothing) <- ps]
  unless (null left) (Left ("not answered: " <> unwords left))
  Right [(i, at) | (p, k) <- ps, maybe k Just whole == Just Use, i <- with p, Just at <- [M.lookup i new]]
