{-# LANGUAGE OverloadedStrings #-}
-- | @flow@ as a tool of the bus ("Tzp.Tool") and as fire's pair (docs/fire.md), and the table written whole.
module Use.Verbs (verbs, ready, withChoices, showTable, backTable) where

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

-- | table=PATH: its text is read first, or text= has it already; choices=PATH: what is defined there.
ready :: Params -> IO (Either String Params)
ready p = case KM.lookup "table" p of
  Just (String path) -> do
    raw <- B.readFile (T.unpack path)
    either (const (pure (Left (T.unpack path <> ": not UTF-8")))) (\s -> withChoices (KM.insert "text" (String s) p)) (decodeUtf8' raw)
  Nothing | Just (String _) <- KM.lookup "text" p -> withChoices p
  _ -> pure (Left "table: a path (or text: its lines)")

withChoices :: Params -> IO (Either String Params)
withChoices p = case KM.lookup "choices" p of
  Just (String path) -> do
    raw <- B.readFile (T.unpack path)
    pure $ case eitherDecodeStrict raw of
      Left e -> Left (T.unpack path <> ": " <> e)
      Right (Object o) -> Right (KM.insert "choices" (Object o) p)
      Right _ -> Left (T.unpack path <> ": an object, by number")
  _ -> pure (Right p)

-- | What may be answered: 0, the map's places left; 1, the flow's; 2 to 9 (and 1 anew) as a person defines them, each some of
-- the flow's parameters, the others as they are here, and what to say of it.
choices :: Params -> Either String [(Text, (Text, Take))]
choices p = do
  own <- case KM.lookup "choices" p of
    Nothing -> Right []
    Just (Object o) -> mapM (\(k, v) -> one (K.toText k) v) (KM.toList o)
    Just _ -> Left "choices: an object, by number"
  here <- wayOf p
  Right (("0", ("leave the map's place", Keep)) : M.toAscList (M.fromList (("1", ("take the flow's", As (wayAs here))) : own)))
  where
    one k v = case v of
      _ | k `notElem` map (T.pack . show) [1 .. 9 :: Int] -> no k "a number from 1 to 9 (0 leaves the map as it is)"
      Object o | c : _ <- [c | c <- KM.keys o, c `notElem` ["say", "towards", "step"]] -> no k ("no parameter " <> K.toString c)
      Object o -> do
        way <- either (no k) Right (wayOf (KM.union o p))
        say <- case KM.lookup "say" o of
          Nothing -> Right ("towards " <> (if right way then "right" else "down") <> ", step " <> cells (step way))
          Just (String s) -> Right s
          Just _ -> no k "say: a text"
        Right (k, (say, As (wayAs way)))
      _ -> no k "an object"
    no k w = Left ("choices: " <> T.unpack k <> ": " <> w)

wayAs :: Way -> Value
wayAs w = object ["towards" .= (if right w then "right" else "down" :: Text), "step" .= step w]

-- | The flow's places with the parameters that a choice has.
made :: Table -> Value -> Either String (M.Map Id Place)
made t v = case v of
  Object o -> wayOf o >>= \w -> places <$> shown w t
  _ -> Left "take: not understood"

cells :: Double -> Text
cells x = if x == fromIntegral (round x :: Int) then T.pack (show (round x :: Int)) else T.pack (show x)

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
  , Verb "flow.todo" "table: fire's list: the pieces not answered yet, each by its first point; with all its points, and the choices" $ \p -> do
      (_, t, s) <- given p
      ps <- asks t (places s)
      cs <- choices p
      Right (toJSON [object ["id" .= i, "say" .= say q, "ask" .= T.intercalate ", " [k <> ": " <> w | (k, (w, _)) <- cs], "with" .= with q, "choices" .= object [K.fromText k .= w | (k, (w, _)) <- cs]] | (q@(Piece _ (i : _)), Nothing) <- ps])
  , Verb "flow.answer" "table, id, answer (0 to 9, nothing: 0): fire's calculation: what to write in the column back" $ \p -> do
      (_, t, s) <- given p
      i <- text "id" p
      a <- text "answer" p
      ps <- asks t (places s)
      cs <- choices p
      let no w = object ["ok" .= False, "say" .= (w :: Text)]
          yes q k w = object ["ok" .= True, "value" .= object ["back" .= answered q k], "say" .= (w :: Text)]
          number' = if T.null (T.strip a) then "0" else T.strip a
      Right $ case ([q | (q, _) <- ps, take 1 (with q) == [i]], lookup number' cs) of
        ([], _) -> no "it is not off, or is asked by another point"
        (q : _, Just (w, k)) -> yes q k w
        _ -> no ("one of " <> T.intercalate " " (map fst cs))
  , Verb "flow.back" "table, take: 0 to 9 | answers: by point, the places to write in the map" $ \p -> do
      (_, t, s) <- given p
      k <- text "take" p >>= takes p
      new <- settled (made t) k t (places s)
      Right (object [K.fromText i .= object ["at" .= x] | (i, x) <- new])
  ]
  where
    say q = T.intercalate " " (with q) <> case off q of
      Nothing -> ": no place in the map yet"
      Just (x, y) -> ": off by " <> cells x <> " across, " <> cells y <> " down" <> (if length (with q) > 1 then ", together" else "")

text :: Text -> Params -> Either String Text
text k p = case KM.lookup (K.fromText k) p of
  Just (String s) -> Right s
  _ -> Left (T.unpack k <> ": a text")

takes :: Params -> Text -> Either String (Maybe Take)
takes p k = choices p >>= \cs -> case lookup k cs of
  _ | k == "answers" -> Right Nothing
  Just (_, how) -> Right (Just how)
  Nothing -> Left ("take: answers, or one of " <> unwords (map (T.unpack . fst) cs))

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
  new <- takes p k >>= \k' -> settled (made m) k' m (places s)
  b <- foldM (\b (i, x) -> write i [("at", toJSON x)] b) t new
  foldM (\c (i, _) -> either (Left . T.unpack) Right (columnsOf i ["back"] c) >>= \was -> if was == [("back", Null)] then Right c else write i [("back", Null)] c) b (points m)

write :: Id -> [(Text, Value)] -> B.ByteString -> Either String B.ByteString
write i new = either (Left . T.unpack) Right . writeRow (map fst new) i new
