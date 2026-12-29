{-# LANGUAGE OverloadedStrings #-}
-- | @flow@ as a tool of the bus ("Tzp.Tool") and as fire's pair (docs/fire.md), and the table written whole.
module Use.Verbs (verbs, ready, showTable, backTable) where

import Control.Monad (foldM)
import Data.Aeson
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Char8 qualified as B
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Tzp.Fire (columnsOf, writeRow)
import Tzp.Tool
import Use.Back
import Use.Flow
import Use.Rows

-- | table=PATH: its text is read first.
ready :: Params -> IO (Either String Params)
ready p = case KM.lookup "table" p of
  Just (String path) -> do
    raw <- B.readFile (T.unpack path)
    pure (either (const (Left (T.unpack path <> ": not UTF-8"))) (\s -> Right (KM.insert "text" (String s) p)) (decodeUtf8' raw))
  _ -> pure (Left "table: a path")

wayOf :: Params -> Either String Way
wayOf p = do
  to <- case KM.lookup "towards" p of
    Nothing -> Right False
    Just (String "down") -> Right False
    Just (String "right") -> Right True
    Just _ -> Left "towards: down or right"
  s <- numberOr 1 "step" p
  if s > 0 then Right (Way to s) else Left "step: more than 0"

-- | The table, and what the flow shows of it.
given :: Params -> Either String (Way, Table, [(Id, Shown)])
given p = do
  way <- wayOf p
  t <- case KM.lookup "text" p of
    Just (String s) -> table (encodeUtf8 s)
    _ -> Left "table is needed"
  (,,) way t <$> shown way t

places :: [(Id, Shown)] -> M.Map Id Place
places = M.fromList . map (fmap at)

columns :: Shown -> [(Text, Value)]
columns s = [("rank_", toJSON (rank s)), ("lane_", toJSON (lane s)), ("at_", toJSON (at s))]

verbs :: [Verb]
verbs =
  [ Verb "flow.show" "table [, towards: down | right, step]: by point, the columns the flow shows" $ \p -> do
      (_, _, s) <- given p
      Right (object [K.fromText i .= object [K.fromText c .= v | (c, v) <- columns x] | (i, x) <- s])
  , Verb "flow.move" "table, id, at: the point is let go of there: the columns to write in its row" $ \p -> do
      (way, t, _) <- given p
      i <- text "id" p
      to <- case fromJSON <$> KM.lookup "at" p of
        Just (Success x) -> Right x
        _ -> Left "at: two numbers, [across, down]"
      l <- moved way t i to
      Right (object ["lane" .= l])
  , Verb "flow.off" "table: the pieces that are elsewhere than in the map, and the arrows whose direction or length is another" $ \p -> do
      (_, t, s) <- given p
      ps <- asks t (places s)
      arrows <- bent t (places s)
      Right (object ["pieces" .= [object ["off" .= off q, "with" .= with q, "answered" .= (k /= Nothing)] | (q, k) <- ps], "arrows" .= arrows])
  , Verb "flow.todo" "table: fire's list: the pieces not answered yet, each by its first point" $ \p -> do
      (_, t, s) <- given p
      ps <- asks t (places s)
      Right (toJSON [object ["id" .= i, "say" .= say q, "ask" .= ("k: leave the map's place, s: take the flow's" :: Text)] | (q@(Piece _ (i : _)), Nothing) <- ps])
  , Verb "flow.answer" "table, id, answer (k or s): fire's calculation: what to write in the column back" $ \p -> do
      (_, t, s) <- given p
      i <- text "id" p
      a <- text "answer" p
      ps <- asks t (places s)
      let no w = object ["ok" .= False, "say" .= (w :: Text)]
          yes q k w = object ["ok" .= True, "value" .= object ["back" .= answered q k], "say" .= (w :: Text)]
      Right $ case ([q | (q, _) <- ps, take 1 (with q) == [i]], T.strip a) of
        ([], _) -> no "it is not off, or is asked by another point"
        (q : _, "k") -> yes q Map "left as in the map"
        (q : _, "s") -> yes q Use "as in the flow"
        _ -> no "k or s"
  , Verb "flow.back" "table, take: map | flow | answers: by point, the places to write in the map" $ \p -> do
      (_, t, s) <- given p
      k <- text "take" p >>= takes
      new <- settled k t (places s)
      Right (object [K.fromText i .= object ["at" .= x] | (i, x) <- new])
  ]
  where
    say q = T.intercalate " " (with q) <> case off q of
      Nothing -> ": no place in the map yet"
      Just (x, y) -> ": off by " <> cells x <> " across, " <> cells y <> " down" <> (if length (with q) > 1 then ", together" else "")
    cells x = if x == fromIntegral (round x :: Int) then T.pack (show (round x :: Int)) else T.pack (show x)

text :: Text -> Params -> Either String Text
text k p = case KM.lookup (K.fromText k) p of
  Just (String s) -> Right s
  _ -> Left (T.unpack k <> ": a text")

takes :: Text -> Either String (Maybe Take)
takes k = case k of
  "map" -> Right (Just Map)
  "flow" -> Right (Just Use)
  "answers" -> Right Nothing
  _ -> Left "take: map, flow or answers"

readFrom :: Params -> B.ByteString -> Either String Params
readFrom p t = either (const (Left "not UTF-8")) (\s -> Right (KM.insert "text" (String s) p)) (decodeUtf8' t)

-- | The table with the shown columns in it.
showTable :: Params -> B.ByteString -> Either String B.ByteString
showTable p t = do
  (_, _, s) <- readFrom p t >>= given
  foldM (\b (i, x) -> write i (columns x) b) t s

-- | The map after going back: @at@ where the flow's is taken, the answers gone. Every other line stays to the byte.
backTable :: Text -> Params -> B.ByteString -> Either String B.ByteString
backTable k p t = do
  (_, m, s) <- readFrom p t >>= given
  new <- takes k >>= \k' -> settled k' m (places s)
  b <- foldM (\b (i, x) -> write i [("at", toJSON x)] b) t new
  foldM (\c (i, _) -> either (Left . T.unpack) Right (columnsOf i ["back"] c) >>= \was -> if was == [("back", Null)] then Right c else write i [("back", Null)] c) b (points m)

write :: Id -> [(Text, Value)] -> B.ByteString -> Either String B.ByteString
write i new = either (Left . T.unpack) Right . writeRow (map fst new) i new
