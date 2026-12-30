{-# LANGUAGE OverloadedStrings #-}
-- | The use @flow@ of a map: each point as far along as the arrows lead to it. What it shows (@rank_@, @lane_@, @at_@) is
-- computed from the map and from @lane@, the one column a person gives. docs/back.md.
module Use.Flow (Way (..), Shown (..), shown, moved) where

import Data.Graph (flattenSCC, stronglyConnComp)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Use.Rows

-- | Which way the arrows lead, and how many cells from one rank to the next.
data Way = Way { right :: Bool, step :: Double } deriving (Eq, Show)

data Shown = Shown { rank :: Int, lane :: Double, at :: Place } deriving (Eq, Show)

-- | Every point's, as listed. An empty @lane@ is the point's number among all of its rank, from 0, those with a lane
-- counted too: so a point that is moved moves no other.
shown :: Way -> Table -> Either String [(Id, Shown)]
shown way t = go M.empty (points t)
  where
    ranks = ranked t
    go _ [] = Right []
    go n (p@(i, _) : ps) = do
      given <- column "lane" p
      let r = ranks M.! i
          k = M.findWithDefault 0 r n
          l = rounded (fromMaybe (fromIntegral k) given)
      ((i, Shown r l (place way r l)) :) <$> go (M.insert r (k + 1 :: Int) n) ps

-- | Past everything that leads to it; the points of a loop share one rank.
ranked :: Table -> M.Map Id Int
ranked t = foldl next M.empty (map flattenSCC (reverse (stronglyConnComp [(i, i, M.findWithDefault [] i out) | (i, _) <- points t])))
  where
    out = M.fromListWith (flip (<>)) [(a, [b]) | (a, b) <- ways]
    into = M.fromListWith (<>) [(b, [a]) | (a, b) <- ways]
    -- (the two ends of an isomorphism are one thing: a loop, of one rank)
    ways = [w | (i, a, b) <- relations t, w <- (a, b) : [(b, a) | i `S.member` alike t]]
    -- (what leads to these is there already; what is not is of the same loop)
    next m is = let r = maximum (0 : [n + 1 | i <- is, a <- M.findWithDefault [] i into, Just n <- [M.lookup a m]])
                in foldr (`M.insert` r) m is

place :: Way -> Int -> Double -> Place
place way r l = if right way then (along, l) else (l, along)
  where along = rounded (fromIntegral r * step way)

-- | The way back of a move: a point let go of there keeps what is across the flow, its @lane@. How far along it is,
-- the arrows say.
moved :: Way -> Table -> Id -> Place -> Either String Double
moved way t i (x, y) = case lookup i (points t) of
  Nothing -> Left ("no point " <> T.unpack i <> " in the table (or it is a box)")
  Just _ -> Right (rounded (if right way then y else x))
