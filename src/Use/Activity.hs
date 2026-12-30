{-# LANGUAGE OverloadedStrings #-}
-- | A draft to write tezcatl's @activity.json@ from: a line for each point and each arrow of a map, with its name, its id, and
-- room for when something happens to it and what. Made again, it has what is new in the map, and keeps what a person wrote.
-- docs/activity.md.
module Use.Activity (verbs, draft, Draft (..)) where

import Data.Aeson
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Char8 qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Char (isSpace)
import Data.List (intercalate, nub, sort)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Tzp.Tool
import Use.Rows (Id, Row)

data Draft = Draft
  { ls :: [B.ByteString]
  , new :: Int     -- ^ lines that were not there
  , written :: Int -- ^ lines a person wrote something in
  , gone :: [Id]   -- ^ of these, whose object the map has no more
  } deriving (Eq, Show)

verbs :: [Verb]
verbs =
  [ Verb "activity.draft" "text: the map's lines [, had: the draft's lines, names: {former id: id}]: the draft's lines, how many are new and written, and what is gone" $ \p -> do
      rows <- lined "text" =<< text "text" p
      had <- maybe (Right []) (const (lined "had" =<< text "had" p)) (KM.lookup "had" p)
      names <- case fromJSON <$> KM.lookup "names" p of
        Nothing -> Right mempty
        Just (Success m) -> Right m
        _ -> Left "names: an object, each id by the former"
      let d = draft names (map snd rows) had
      Right (object ["text" .= T.concat [decodeUtf8 l <> "\n" | l <- ls d], "lines" .= length (ls d), "new" .= new d, "written" .= written d, "gone" .= gone d])
  ]
  where
    text k p = case KM.lookup (K.fromText k) p of
      Just (String s) -> Right s
      _ -> Left (T.unpack k <> ": lines of text")

-- | A line may be there more than once for an object: one for each time something happens to it.
draft :: M.Map Id Id -> [Row] -> [(B.ByteString, Row)] -> Draft
draft names rows had =
  Draft (concatMap line old ++ map written' fresh) (length fresh) (length [() | (_, _, o) <- old, filled o])
    (nub [i | (i, _, o) <- old, filled o, i `M.notMember` now])
  where
    facts = [(i, KM.fromList (("id", String i) : named r ++ ends i r)) | r <- rows, let i = ident r]
    now = M.fromList facts
    old = [(i, raw, o') | (raw, o) <- had, let i = called (ident o); o' = if i == ident o then o else renamed i o]
    there = S.fromList [i | (i, _, _) <- old]
    fresh = [KM.union f (KM.fromList [("when", String ""), ("effects", Array mempty)]) | (i, f) <- facts, i `S.notMember` there]
    -- what the map says is as it is there now; a line that says the same stays to the byte
    line (i, raw, o) = case M.lookup i now of
      Just f -> same raw o (KM.union f (KM.filterWithKey (\k _ -> k `notElem` ["name", "from", "to"]) o))
      Nothing | filled o -> same raw o o
      Nothing -> []
    same raw o o' = [if Right o' == eitherDecodeStrict raw && o == o' then raw else written' o']
    called i = M.findWithDefault i i names
    renamed i o = KM.insert "id" (String i) (KM.mapWithKey (\k v -> if k == "effects" then targets v else v) o)
    -- (an effect names an object, or a part of one: f1.line)
    targets (Array es) = Array (fmap effect es)
    targets v = v
    effect (Object e) = Object (KM.mapWithKey (\k v -> case v of String s | k `elem` ["target", "path"] -> String (part s); _ -> v) e)
    effect v = v
    part s = case M.lookup s names of
      Just i -> i
      Nothing -> let (a, b) = T.breakOn "." s in called a <> b

named, endsOf :: Row -> [(Key, Value)]
named r = take 1 [("name", v) | k <- ["name", "label"], Just v@(String t) <- [KM.lookup k r], not (T.null (T.strip t))]
endsOf r = [(k, v) | k <- ["from", "to"], Just v@(String _) <- [KM.lookup k r]]

ends :: Id -> Row -> [(Key, Value)]
ends i r = [e | es <- [endsOf r], any ((/= String i) . snd) es, e <- es]

ident :: Row -> Id
ident r = case KM.lookup "id" r of Just (String i) -> i; _ -> ""

-- | Did a person write in it?
filled :: Row -> Bool
filled o = or [v `notElem` [Null, String "", Array mempty] | (k, v) <- KM.toList o, k `notElem` ["id", "name", "from", "to"]]

-- | In an order that reads: what it is, then what happens to it.
written' :: Row -> B.ByteString
written' o = encodeUtf8 (T.pack ("{" <> intercalate "," [T.unpack (json (K.toText k) <> ":" <> json v) | k <- first ++ rest, Just v <- [KM.lookup k o]] <> "}"))
  where
    first = ["id", "name", "from", "to", "when", "effects"]
    rest = sort [k | k <- KM.keys o, k `notElem` first]
    json :: ToJSON a => a -> Text
    json = decodeUtf8 . L.toStrict . encode

-- | The lines with a row in them. One that is not understood stops all of it: nothing of a person's is lost.
lined :: Text -> Text -> Either String [(B.ByteString, Row)]
lined what t = sequence [row n l | (n, l) <- zip [1 :: Int ..] (B.split '\n' (encodeUtf8 t)), not (B.all isSpace l)]
  where
    row n l = case eitherDecodeStrict l of
      Left e -> no n e
      Right o | ident o == "" -> no n "id: a text"
      Right o -> Right (l, o)
    no n e = Left (fromMaybe "" (lookup what [("had", "the draft, ")]) <> "line " <> show n <> ": " <> e)
