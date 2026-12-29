{-# LANGUAGE OverloadedStrings #-}
-- | What fire (app/Fire.hs) needs that is pure: the answers of the two programs it asks, and one row of a table written.
-- It knows nothing of what the table is about.
module Tzp.Fire (Item (..), Verdict (..), items, verdict, columnsOf, writeRow) where

import Control.Monad (forM, unless, when)
import Data.Aeson hiding (eitherDecodeStrict)
import Data.Aeson.Decoding (eitherDecodeStrict, toEitherValue)
import Data.Aeson.Decoding.ByteString (bsToTokens)
import Data.Aeson.Decoding.Tokens (TkRecord (..), Tokens (..))
import Data.Aeson.Encoding (encodingToLazyByteString, pair)
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Key qualified as K
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString.Char8 qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as T

-- | A row to settle, as the list program says it: which, why, and what to ask.
data Item = Item { itemId :: Text, why :: Text, ask :: Text } deriving (Eq, Show)

-- | The calculation's word on an answer: the columns to write, or not taken; and what to say either way.
data Verdict = Verdict { taken :: Maybe [(Text, Value)], said :: Text } deriving (Eq, Show)

items :: B.ByteString -> Either Text [Item]
items = parsed (\v -> parseJSON v >>= mapM (withObject "an item" (\o -> Item <$> o .: "id" <*> o .:? "say" .!= "" <*> o .:? "ask" .!= "")))

verdict :: B.ByteString -> Either Text Verdict
verdict = parsed (withObject "an answer" (\o -> do
  ok <- o .: "ok"
  Verdict <$> (if ok then Just . map (\(k, v) -> (K.toText k, v)) . KM.toList <$> o .: "value" else pure Nothing) <*> o .:? "say" .!= ""))

parsed :: (Value -> Parser a) -> B.ByteString -> Either Text a
parsed p text = either (Left . T.pack) Right (eitherDecodeStrict text >>= parseEither p)

-- | The columns of the row of that id, as they are now (Null: not there).
columnsOf :: Text -> [Text] -> B.ByteString -> Either Text [(Text, Value)]
columnsOf i cols table = do
  (_, _, row) <- theRow i table
  Right [(c, maybe Null id (lookup c row)) | c <- cols]

-- | The table with these columns of that row written (Null: taken away). Only columns of the first list may be. Every other
-- line stays as it is, to the byte, and the row's other columns keep their order.
writeRow :: [Text] -> Text -> [(Text, Value)] -> B.ByteString -> Either Text B.ByteString
writeRow allowed i new table = do
  case filter (`notElem` allowed) (map fst new) of
    [] -> Right ()
    c : _ -> Left ("the calculation gave the column " <> c <> ", which --write does not name")
  (before, after, row) <- theRow i table
  let changed = [(k, maybe v id (lookup k new)) | (k, v) <- row] <> [kv | kv@(k, _) <- new, k `notElem` map fst row]
      line = L.toStrict (encodingToLazyByteString (pairs (mconcat [pair (K.fromText k) (toEncoding v) | (k, v) <- changed, v /= Null || k `notElem` map fst new])))
  Right (B.concat [before, line, after])

-- | What is before the row's line, after it, and the row. An id twice is refused: which one is meant cannot be known.
theRow :: Text -> B.ByteString -> Either Text (B.ByteString, B.ByteString, [(Text, Value)])
theRow i table = do
  rows <- forM (zip3 [1 :: Int ..] (scanl (+) 0 (map ((+ 1) . B.length) ls)) ls) $ \(n, at, l) ->
    if B.all isSpace l then Right (at, l, []) else either (\e -> Left ("line " <> T.pack (show n) <> ": " <> e)) (Right . (,,) at l) (ordered l)
  case [r | r@(_, _, o) <- rows, lookup "id" o == Just (String i)] of
    [(at, l, o)] -> Right (B.take at table, B.drop (at + B.length l) table, o)
    [] -> Left ("no row " <> i <> " in the table")
    _ -> Left ("the id " <> i <> " is in the table more than once")
  where ls = B.split '\n' table

-- | An object's columns in the order they are written.
ordered :: B.ByteString -> Either Text [(Text, Value)]
ordered l = case bsToTokens l of
  TkRecordOpen r -> do
    kvs <- go r
    when (length kvs /= length (dedup (map fst kvs))) (Left "a column twice")
    Right kvs
  TkErr e -> Left (T.pack e)
  _ -> Left "a row is an object"
  where
    go (TkPair k t) = do
      (v, r) <- either (Left . T.pack) Right (toEitherValue t)
      ((K.toText k, v) :) <$> go r
    go (TkRecordEnd rest) = [] <$ unless (B.all isSpace rest) (Left "something after the object")
    go (TkRecordErr e) = Left (T.pack e)
    dedup = foldr (\x xs -> if x `elem` xs then xs else x : xs) []
