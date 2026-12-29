{-# LANGUAGE OverloadedStrings #-}
-- | What was done to a map, step by step, as a tree: itself a map, whose points are the states it was in and whose arrows
-- lead from one to what was made of it (Emacs' undo-tree, tezcatl's juncture). It has no state's contents, only its
-- number; who keeps the map keeps these. docs/steps.md.
module Use.Steps (verbs, Step (..), Added (..), add, go, write) where

import Control.Monad (unless)
import Data.Aeson
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (parseEither)
import Data.ByteString.Char8 qualified as B
import Data.ByteString.Lazy qualified as L
import Data.List (sortOn)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)
import Tzp.Tool
import Use.Flow (Shown (..), Way (..), shown)
import Use.Rows (Id, Row, table)

-- | One change: what was done, to which rows, in which view, and when (ms).
data Step = Step { verb :: Text, ids :: [Id], view :: Text, time :: Integer } deriving (Eq, Show)

data Added = Added
  { rows :: [Row]
  , here :: Id     -- ^ the point that has the map as it now is
  , gone :: [Id]   -- ^ the oldest, pushed out
  } deriving (Eq, Show)

data Tree = Tree { points :: [(Id, Row)], parent :: M.Map Id Id, arrows :: M.Map Id Text }

-- | After the point that is here, or, with none yet, as the start. The same rows moved again are the same step, unless something
-- was made of it or it has a name. Past the most, the oldest goes: never the start, the one here, or one with a name; what
-- was made of it hangs on what it was made of.
add :: Int -> Step -> [Row] -> Either String Added
add most s old = do
  t <- tree old
  at <- current t
  case at of
    Nothing | null (points t) -> pure (Added (laid (Tree [new "j0"] mempty mempty)) "j0" [])
    Nothing -> Left "no point is here"
    Just (i, r)
      | verb s == "move", str "verb" r == "move", Just (ids s) == list r, str "view" r == view s, T.null (str "name" r), i `notElem` M.elems (parent t) ->
          pure (Added (laid t { points = [if k == i then (k, again q) else p | p@(k, q) <- points t] }) i [])
      | otherwise ->
          let n = 1 + maximum (0 : [k | (p, _) <- points t, Just k <- [nth p]])
              j = "j" <> T.pack (show n)
              (t', out) = prune most (Tree (map (fmap (KM.delete "here")) (points t) <> [new j]) (M.insert j i (parent t)) (M.insert j (verb s) (arrows t)))
          in pure (Added (laid t') j out)
  where
    new i = (i, KM.fromList ["verb" .= verb s, "ids" .= ids s, "view" .= view s, "time" .= time s, "times" .= (1 :: Int), "here" .= True])
    again r = KM.insert "time" (toJSON (time s)) (KM.insert "times" (toJSON (times r + 1)) r)

prune :: Int -> Tree -> (Tree, [Id])
prune most t = case [i | (i, r) <- points t, i /= "j0", T.null (str "name" r), not (isHere r)] of
  i : _ | length (points t) > max 2 most ->
    let up = M.lookup i (parent t)
        to = M.mapMaybe (\p -> if p == i then up else Just p) (M.delete i (parent t))
        (t', more) = prune most (Tree (filter ((/= i) . fst) (points t)) to (M.delete i (arrows t)))
    in (t', i : more)
  _ -> (t, [])

-- | The map is in that state now.
go :: Id -> [Row] -> Either String [Row]
go i old = do
  t <- tree old
  _ <- the i t
  pure (laid t { points = [(k, if k == i then KM.insert "here" (Bool True) r else KM.delete "here" r) | (k, r) <- points t] })

-- | A person's columns of a point: its @name@, and @go@, what the row puts in the command line in place of @go_@.
write :: Id -> M.Map Text Text -> [Row] -> Either String [Row]
write i new old = do
  t <- tree old
  _ <- the i t
  case filter (`notElem` ["name", "go"]) (M.keys new) of
    c : _ -> Left (T.unpack c <> ": only name and go are a person's")
    [] -> pure (laid t { points = [(k, if k == i then M.foldrWithKey (\c v -> if T.null (T.strip v) then KM.delete (K.fromText c) else KM.insert (K.fromText c) (String (T.strip v))) r new else r) | (k, r) <- points t] })

the :: Id -> Tree -> Either String Row
the i t = maybe (Left ("no point " <> T.unpack i)) Right (lookup i (points t))

current :: Tree -> Either String (Maybe (Id, Row))
current t = case filter (isHere . snd) (points t) of
  [] -> Right Nothing
  [p] -> Right (Just p)
  _ -> Left "more than one point is here"

tree :: [Row] -> Either String Tree
tree old = do
  let ps = [(i, r) | r <- old, let i = str "id" r, not (T.null i), str "from" r == i, str "to" r == i]
      as = [(str "to" r, (str "from" r, str "verb" r)) | r <- old, str "from" r /= str "to" r]
      up = M.fromList (map (fmap fst) as)
      known = M.fromList ps
      root = [i | (i, _) <- ps, i `M.notMember` up]
      -- (a loop would never reach the start)
      reach i = length (takeWhile (/= Nothing) (take (length ps + 1) (iterate (>>= (`M.lookup` up)) (Just i)))) <= length ps
  unless (M.size known == length ps && M.size up == length as && length root <= 1 && all (\(c, (p, _)) -> c `M.member` known && p `M.member` known) as && all (reach . fst) ps)
    (Left "not a tree of steps")
  pure (Tree (sortOn (nth . fst) ps) up (M.fromList (map (fmap snd) as)))

-- | The rows, with what is computed: what to call each, what it puts in the command line, and where it is drawn: as deep as
-- it is steps from the start (the use @flow@), what was made first straight below, every other branch across from it.
laid :: Tree -> [Row]
laid t = [KM.union (KM.fromList (["id" .= i, "from" .= i, "to" .= i, "what_" .= called r, "go_" .= ("go " <> i)] <> ["at_" .= at s | Just s <- [M.lookup i places]])) r | (i, r) <- points t]
      <> [KM.fromList ["id" .= ("e" <> T.drop 1 c), "from" .= p, "to" .= c, "verb" .= M.findWithDefault "" c (arrows t)] | (c, _) <- points t, Just p <- [M.lookup c (parent t)]]
  where
    lanes = fst (foldl lane' (M.empty, (0 :: Int, M.empty)) (map fst (points t)))
    lane' (m, (last', firsts)) i = case M.lookup i (parent t) of
      Just p | p `M.notMember` firsts -> (M.insert i (M.findWithDefault 0 p m) m, (last', M.insert p i firsts))
      Just _ -> (M.insert i (last' + 1) m, (last' + 1, firsts))
      Nothing -> (M.insert i 0 m, (last', firsts))
    places = either (const M.empty) M.fromList (table (B.concat (map line plain)) >>= shown (Way False 1))
    line = (<> "\n") . L.toStrict . encode
    plain = [object ["id" .= i, "from" .= i, "to" .= i, "lane" .= M.findWithDefault 0 i lanes] | (i, _) <- points t]
         <> [object ["id" .= ("e" <> T.drop 1 c), "from" .= p, "to" .= c] | (c, p) <- M.toList (parent t)]

called :: Row -> Text
called r
  | not (T.null (str "name" r)) = str "name" r
  | otherwise = T.unwords ([str "verb" r] <> take 3 is <> ["+" <> T.pack (show (length is - 3)) | length is > 3] <> ["×" <> T.pack (show (times r)) | times r > 1])
  where is = fromMaybe [] (list r)

nth :: Id -> Maybe Int
nth i = readMaybe (T.unpack (T.drop 1 i))

str :: Key -> Row -> Text
str k r = case KM.lookup k r of Just (String s) -> s; _ -> ""

list :: Row -> Maybe [Id]
list r = KM.lookup "ids" r >>= either (const Nothing) Just . parseEither parseJSON

times :: Row -> Int
times r = fromMaybe 1 (KM.lookup "times" r >>= either (const Nothing) Just . parseEither parseJSON)

isHere :: Row -> Bool
isHere r = KM.lookup "here" r == Just (Bool True)

verbs :: [Verb]
verbs =
  [ Verb "steps.add" "tree (its rows, [] at first), step {verb, ids, view, time} [, most, 200]: the tree with it, the point that is here, those pushed out" $ \p -> do
      old <- param "tree" p
      o <- param "step" p
      s <- parseEither (\q -> Step <$> q .: "verb" <*> q .: "ids" <*> q .: "view" <*> q .: "time") (o :: Object)
      most <- if KM.member "most" p then int "most" p else Right 200
      a <- add most s old
      Right (object ["tree" .= rows a, "here" .= here a, "gone" .= gone a])
  , Verb "steps.go" "tree, id: the tree, that point being here" $ \p -> do
      old <- param "tree" p
      i <- param "id" p
      new <- go i old
      Right (object ["tree" .= new, "here" .= i])
  , Verb "steps.write" "tree, id, columns {name, go}: the tree with these written, an empty one taken away" $ \p -> do
      old <- param "tree" p
      i <- param "id" p
      new <- param "columns" p >>= \c -> write i c old
      Right (object ["tree" .= new])
  ]

param :: FromJSON a => Text -> Params -> Either String a
param k p = case KM.lookup (K.fromText k) p of
  Nothing -> Left (T.unpack k <> " is needed")
  Just v -> either (Left . ((T.unpack k <> ": ") <>)) Right (parseEither parseJSON v)
