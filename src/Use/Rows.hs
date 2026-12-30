{-# LANGUAGE OverloadedStrings #-}
-- | A map's table: JSON lines, each row an arrow, a point the arrow from itself to itself (flagman,
-- docs/ptopmap.md#d-identity). A line without an @id@, as a list's first one, is passed over.
module Use.Rows (Row, Table (..), Id, Place, table, kind, column, placeOf, rounded) where

import Data.Aeson hiding (Array)
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Char8 qualified as B
import Data.Char (isSpace)
import Data.Map.Strict qualified as M
import Data.Maybe (isNothing)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T

type Row = Object
type Id = Text

-- | Across and down, in cells.
type Place = (Double, Double)

data Table = Table
  { points :: [(Id, Row)]        -- ^ those that have a place, as listed: no box, for that is drawn round what it holds
  , relations :: [(Id, Id, Id)]  -- ^ id, from, to: between two such points, neither containment nor a loop
  , alike :: S.Set Id            -- ^ of these, the isomorphisms: they lead both ways
  }

table :: B.ByteString -> Either String Table
table text = do
  rows <- concat <$> sequence [row n l | (n, l) <- zip [1 :: Int ..] (B.split '\n' text), not (B.all isSpace l)]
  case [i | (i, n) <- M.toList (M.fromListWith (+) [(i, 1 :: Int) | (i, _) <- rows]), n > 1] of
    i : _ -> Left ("the id " <> T.unpack i <> " is in the table more than once")
    [] -> Right ()
  let node (i, r) = let e = (end "from" r, end "to" r) in e == (Nothing, Nothing) || e == (Just i, Just i)
      arrows = [(i, a, b, r) | (i, r) <- filter (not . node) rows, Just a <- [end "from" r], Just b <- [end "to" r]]
      boxes = S.fromList [a | (_, a, _, r) <- arrows, kind r == Just "contain"]
      ps = [p | p@(i, _) <- filter node rows, i `S.notMember` boxes]
      there = S.fromList (map fst ps)
  Right (Table ps [(i, a, b) | (i, a, b, r) <- arrows, kind r /= Just "contain", a /= b, a `S.member` there, b `S.member` there]
                  (S.fromList [i | (i, _, _, r) <- arrows, kind r == Just "iso"]))
  where
    row n l = case eitherDecodeStrict l of
      Left e -> Left ("line " <> show n <> ": " <> e)
      Right o -> case KM.lookup "id" o of
        Nothing -> Right []
        Just (String i) | not (T.null i) -> Right [(i, o)]
        Just _ -> Left ("line " <> show n <> ": id: a text")
    end k r = case KM.lookup k r of
      Just (String t) | not (T.null t) -> Just t
      _ -> Nothing

-- | What a row stands for (flagman, docs/ptopmap.md#d-kind): @contain@, @iso@ and @whole@ mean something here and there.
kind :: Row -> Maybe Text
kind r = case KM.lookup "kind" r of
  Just (String t) | not (T.null (T.strip t)) -> Just (T.strip t)
  _ -> Nothing

-- | A row's value there, none if it is empty.
column :: FromJSON a => Text -> (Id, Row) -> Either String (Maybe a)
column c (i, r) = case KM.lookup (K.fromText c) r of
  Just v | v /= Null, v /= String "" -> case fromJSON v of
    Success x -> Right (Just x)
    Error _ -> Left (T.unpack i <> ": " <> T.unpack c <> " is not understood")
  _ -> Right Nothing

-- | Where the map has it: @at@, a person's, else @at_@, where the map drew it.
placeOf :: (Id, Row) -> Either String (Maybe Place)
placeOf p = do
  at <- column "at" p
  if isNothing at then column "at_" p else Right at

-- | To a thousandth of a cell, as flagman writes them: two places are the same or they are not.
rounded :: Double -> Double
rounded x = fromIntegral (round (x * 1000) :: Integer) / 1000
