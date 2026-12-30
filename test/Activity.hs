{-# LANGUAGE OverloadedStrings #-}

-- | activity: the draft of a map, and made again after a person wrote in it.
module Main (main) where

import Data.Aeson
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as T
import System.Exit (exitFailure)
import Tzp.Tool (answer)
import Use.Activity

rows, first, wrote :: [Text]
rows =
  [ "{\"id\":\"n1\",\"from\":\"n1\",\"to\":\"n1\",\"name\":\"注文\",\"at\":[1,1]}"
  , "{\"id\":\"n2\",\"from\":\"n2\",\"to\":\"n2\",\"label\":\"Pay\",\"name\":\"\"}"
  , "{\"id\":\"f1\",\"from\":\"n1\",\"to\":\"n2\"}"
  ]
first =
  [ "{\"id\":\"n1\",\"name\":\"注文\",\"when\":\"\",\"effects\":[]}"
  , "{\"id\":\"n2\",\"name\":\"Pay\",\"when\":\"\",\"effects\":[]}"
  , "{\"id\":\"f1\",\"from\":\"n1\",\"to\":\"n2\",\"when\":\"\",\"effects\":[]}"
  ]
-- twice for one object, in a person's own spacing
wrote =
  [ "{\"id\":\"f1\", \"from\":\"n1\",\"to\":\"n2\",  \"when\":\"running:a/send\",\"effects\":[{\"type\":\"travel\",\"target\":\"n1.head\",\"path\":\"f1.line\"}]}"
  , "{\"id\":\"f1\",\"from\":\"n1\",\"to\":\"n2\",\"when\":\"completed:a/send\",\"effects\":[{\"type\":\"reset\"}]}"
  ]

ask :: [Text] -> Maybe [Text] -> [(Text, Text)] -> IO (Either String ([Text], Int, Int, [Text]))
ask r h ns = (>>= out) <$> answer verbs "activity.draft" (one (object (["text" .= T.unlines r, "names" .= object [k' .= b | (a, b) <- ns, let k' = key a]] <> maybe [] (\x -> ["had" .= T.unlines x]) h)))
  where
    one v = case v of Object o -> o; _ -> mempty
    key a = case fromJSON (String a) of Success k -> k; Error e -> error e
    out v = case fromJSON v of
      Success (D t n w g) -> Right (T.lines t, n, w, g)
      Error e -> Left e

data D = D Text Int Int [Text]
instance FromJSON D where
  parseJSON = withObject "draft" $ \o -> D <$> o .: "text" <*> o .: "new" <*> o .: "written" <*> o .: "gone"

main :: IO ()
main = do
  a <- ask rows Nothing []
  b <- ask rows (Just first) []
  c <- ask rows (Just wrote) []
  d <- ask (take 1 rows) (Just (first <> wrote)) []
  e <- ask ["{\"id\":\"n1\",\"name\":\"受注\"}"] (Just ["{\"id\":\"n1\",\"name\":\"注文\",\"when\":\"x\",\"note\":\"mine\",\"effects\":[]}"]) []
  f <- ask ["{\"id\":\"n1\"}", "{\"id\":\"n2\"}", "{\"id\":\"f7\",\"from\":\"n2\",\"to\":\"n1\"}"] (Just (take 1 wrote)) [("f1", "f7"), ("n1", "n2"), ("n2", "n1")]
  g <- ask rows (Just ["{\"id\":\"n1\"", "x"]) []
  h <- ask rows (Just ["{\"name\":\"n1\"}"]) []
  let bad = [name | (name, False) <-
        [ ("points and arrows, the name if there is one", a == Right (first, 3, 0, []))
        , ("again: the same to the byte", b == Right (first, 0, 0, []))
        , ("what was written stays to the byte, the new is added", c == Right (wrote <> take 2 first, 2, 2, []))
        , ("gone: what was not written goes, what was is kept and said", d == Right (take 1 first <> wrote, 0, 2, ["f1"]))
        , ("a name of the map is renewed, a column of one's own stays", e == Right (["{\"id\":\"n1\",\"name\":\"受注\",\"when\":\"x\",\"effects\":[],\"note\":\"mine\"}"], 0, 1, []))
        , ("other numbers in the map: the lines go with them, and what the effects name", fmap (\(l, _, _, _) -> take 1 l) f == Right ["{\"id\":\"f7\",\"from\":\"n2\",\"to\":\"n1\",\"when\":\"running:a/send\",\"effects\":[{\"path\":\"f7.line\",\"target\":\"n2.head\",\"type\":\"travel\"}]}"])
        , ("not understood: said, nothing made", isLeft g && isLeft h && either (T.isPrefixOf "the draft, line 1" . T.pack) (const False) g)
        ]]
  if null bad then putStrLn "ok" else mapM_ (putStrLn . ("failed: " <>)) bad >> mapM_ print [a, b, c, d, e, f, g, h] >> exitFailure
