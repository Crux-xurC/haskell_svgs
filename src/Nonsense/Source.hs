-- | What a source file holds, by its name: pure, so that the program only reads
-- and writes.
module Nonsense.Source
  ( Made (..)
  , fromText
  , blocks
  , icons
  ) where

import           Data.Aeson           (pairs, (.=))
import           Data.Aeson.Encoding  (encodingToLazyByteString)
import qualified Data.ByteString.Lazy as BL
import           Data.Either          (partitionEithers)
import           Data.Text            (Text)
import qualified Data.Text            as T
import           Nonsense.List
import           Nonsense.Mermaid     (readMermaid)

-- | One JSON file to write: its name (no ending), its lines, and what may be a
-- mistake in the source.
data Made = Made { madeName :: Text, madeJson :: BL.ByteString, madeNotes :: [Problem] }

-- | The diagrams of a text file: a Markdown file's @mermaid@ blocks, each on its own;
-- else the whole file is one. If a line is not understood, nothing is made of the file.
fromText :: Bool -> Text -> Text -> Text -> Either [Problem] [Made]
fromText markdown path name src
  | not markdown = (: []) <$> one name src
  | otherwise = case blocks src of
      []  -> Left [Problem 1 "no ```mermaid block in this file"]
      [b] -> (: []) <$> one name b
      bs  -> case partitionEithers (zipWith (\k -> one (name <> "-" <> T.pack (show k))) [1 :: Int ..] bs) of
        ([], made) -> Right made
        (bad, _)   -> Left (concat bad)
  where
    one n s = (\(notes, d) -> Made n (encodeList "mermaid" path d) notes) <$> readMermaid n s

-- | The @mermaid@ blocks, each with empty lines before it, so that a line keeps the
-- number it has in the file.
blocks :: Text -> [Text]
blocks = go [] . zip [1 :: Int ..] . T.lines
  where
    go found [] = reverse found
    go found ((n, l) : rest)
      | Just fence <- opens l =
          let (body, end) = break (closes fence . snd) rest
              block = T.unlines (replicate n "" ++ map snd body)
          in go (block : found) (drop 1 end)
      | otherwise = go found rest
    opens l =
      let s = T.stripStart l
          fence = T.takeWhile (== '`') s
      in if T.length fence >= 3 && T.toLower (T.strip (T.drop (T.length fence) s)) == "mermaid" then Just fence else Nothing
    closes fence l = let s = T.strip l in T.all (== '`') s && T.length s >= T.length fence

-- | Pictures as they are, one a line: the name in @icon@, the file's text in @svg@.
icons :: Text -> Text -> [(Text, Text, Text)] -> BL.ByteString
icons path name found = BL.concat (map line (pairs ("icons" .= name <> "source" .= path)
  : [pairs ("icon" .= n <> "path" .= p <> "svg" .= s) | (n, p, s) <- found]))
  where line e = encodingToLazyByteString e <> "\n"
