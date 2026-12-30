{-# LANGUAGE OverloadedStrings #-}
-- | What was made of a plain map, as a recipe: for each use only what it adds, and for each branch only how it differs from
-- what it was made of. Laid over one another they give the map again. The tree of them, with how far each is, is computed
-- and never read back. It reads no file; who keeps the map keeps the recipe. docs/recipe.md.
module Use.Recipe (verbs, Use (..), State (..), over, keep, tree, Asked (..)) where

import Control.Monad (unless, when)
import Data.Aeson
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (parseEither)
import Data.ByteString.Char8 qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Char (isDigit)
import Data.List (find, nub, sort, sortOn)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)
import Tzp.Tool
import Use.Flow (Shown (..), Way (..), shown)
import Use.Rows (Id, Row, table)

-- | A use as flagman's @uses.json@ has it: what it stands on, its columns, and the one that says of a point that it is done.
data Use = Use { name :: Text, on :: Text, columns :: [Text], counts :: Maybe Text } deriving (Eq, Show)

instance FromJSON Use where
  parseJSON = withObject "use" $ \o -> Use <$> o .: "name" <*> o .: "on" <*> (own <$> o .:? "columns" .!= mempty) <*> o .:? "counts"
    where own cs = [K.toText c | (c, Object d) <- KM.toList (cs :: Object), KM.lookup "for" d /= Just (String "map")]

-- | A map as it is worked on. @seen@: by use, once it was opened, the points that were looked at and left empty.
data State = State { rows :: [Row], seen :: M.Map Text [Id], with :: Row, sorted :: Value } deriving (Eq, Show)

instance FromJSON State where
  parseJSON = withObject "state" $ \o -> State <$> o .: "rows" <*> o .:? "seen" .!= mempty <*> o .:? "with" .!= mempty <*> o .:? "sorted" .!= Array mempty

instance ToJSON State where
  toJSON s = object ["rows" .= rows s, "seen" .= seen s, "with" .= with s, "sorted" .= sorted s]

-- | The map as the recipe has it: the trunk (@""@), or a branch over what it was made of. None if it was never saved.
over :: [Use] -> [Row] -> Id -> Either String (Maybe State)
over us recipe = go (length recipe)
  where
    go _ "" = pure $ do
      p <- the "plain" recipe
      let mine = [(name u, r) | u <- us, Just r <- [the (name u) recipe], KM.member "adds" r]
          given = M.unionsWith (flip KM.union) [M.fromList (adds r) | (_, r) <- mine]
      Just State
        { rows = [KM.union r (M.findWithDefault mempty (str "id" r) given) | r <- get "rows" p]
        , seen = M.fromList [(u, get "seen" r) | (u, r) <- mine]
        , with = maybe mempty (get "with") (lookup "map" mine)
        , sorted = fromMaybe (Array mempty) (KM.lookup "sorted" p)
        }
    go 0 _ = Left "a branch is made of itself"
    go n i = case the i recipe of
      Just b | isBranch b -> fmap (laidOver b) <$> go (n - 1 :: Int) (str "branch" b)
      _ -> Left ("no branch " <> T.unpack i)

laidOver :: Row -> State -> State
laidOver b p = State
  { rows = [clean (KM.union (M.findWithDefault mempty i new) r) | r <- rows p, let i = str "id" r, i `S.notMember` gone]
        <> [clean (KM.insert "id" (String i) r) | (i, r) <- sortOn (natural . fst) (M.toList new), i `S.notMember` old, KM.member "from" r, KM.member "to" r]
  , seen = fromMaybe (seen p) (parsed "seen" b)
  , with = fromMaybe (with p) (parsed "with" b)
  , sorted = fromMaybe (sorted p) (KM.lookup "sorted" b)
  }
  where
    new = M.fromList (adds b)
    old = S.fromList (map (str "id") (rows p))
    gone = S.fromList (get "gone" b)

-- | The map, saved over the trunk or a branch; a new branch says what it is made of and the view it is seen in. Rows renamed
-- since (@names@, the former to the new) are renamed in what is made of it.
keep :: [Use] -> Id -> Maybe (Id, Text) -> M.Map Id Id -> State -> [Row] -> Either String [Row]
keep us i new names s recipe = do
  recipe' <- case (i, the i recipe, new) of
    ("", _, _) -> pure (trunk <> filter ((`notElem` map (str "id") trunk) . str "id") recipe)
    (_, Just b, Nothing) | isBranch b -> put b <$> branch (str "branch" b) (str "use" b)
    (_, Nothing, Just (p, v)) -> do
      when (i `elem` ("plain" : map name us) || T.any (`elem` ("+ \t\n" :: String)) i) (Left (T.unpack i <> ": no name for a branch"))
      (recipe <>) . pure <$> branch p v
    (_, Just _, Just _) -> Left (T.unpack i <> " is there already")
    _ -> Left ("no branch " <> T.unpack i)
  pure [if below r then renamed r else r | r <- recipe']
  where
    put b b' = [if str "id" r == i then KM.union b' (KM.filterWithKey (\k _ -> k `elem` ["path", "open", "stamp"]) b) else r | r <- recipe]
    rs = map clean (rows s)
    trunk = row "plain" ["rows" .= [KM.filterWithKey (\k _ -> k `elem` ["id", "from", "to"]) r | r <- rs], "sorted" .= sorted s]
      : [ row (name u) (["adds" .= given, "seen" .= here] <> ["with" .= with s | name u == "map"])
        | u <- us
        , let given = KM.fromList [(K.fromText (str "id" r), Object a) | r <- rs, let a = KM.filterWithKey (\k _ -> owner (K.toText k) == Just (name u)) r, not (KM.null a)]
              here = M.findWithDefault [] (name u) (seen (tidy s))
        , name u `M.member` seen s || not (KM.null given) || begun recipe u ]
    -- (a column of no use is a person's own, and in `map`)
    owner c | c `elem` ["id", "from", "to"] = Nothing
            | otherwise = Just (maybe "map" name (find ((c `elem`) . columns) us))
    -- what was reflected of it is said of it still
    row k ps = KM.union (KM.fromList ("id" .= k : ps)) (KM.filterWithKey (\c _ -> c `elem` ["path", "open", "stamp"]) (fromMaybe mempty (the k recipe)))
    branch p v = do
      base <- over us recipe p >>= maybe (Left "what it is made of was never saved") Right
      let old = byId (rows base)
          differs r = let was = M.findWithDefault mempty (str "id" r) old
                      in KM.delete "id" (KM.union (KM.filterWithKey (\k x -> KM.lookup k was /= Just x) r) (Null <$ KM.difference was r))
          changed = [(K.fromText (str "id" r), Object d) | r <- rs, let d = differs r, not (KM.null d)]
      pure (KM.fromList (["id" .= i, "branch" .= p, "use" .= v, "adds" .= KM.fromList changed, "gone" .= [g | g <- map (str "id") (rows base), g `M.notMember` byId rs]]
        <> ["seen" .= seen s | seen (tidy s) /= seen (tidy base) || M.keys (seen s) /= M.keys (seen base)]
        <> ["with" .= with s | with s /= with base]
        <> ["sorted" .= sorted s | sorted s /= sorted base]))
    below r = isBranch r && str "id" r /= i && not (M.null names) && i `elem` take (length recipe + 1) (up (str "branch" r))
    up p = p : if T.null p then [] else maybe [] (up . str "branch") (the p recipe)
    called k = M.findWithDefault k k names
    renamed r = KM.union (KM.fromList (
      [ "adds" .= KM.fromList [(K.fromText (called k), Object (KM.mapWithKey (\c v -> if c `elem` ["from", "to"] then text v else v) a)) | (k, a) <- adds r]
      , "gone" .= map called (get "gone" r :: [Id]) ] <> ["seen" .= M.map (map called) (o :: M.Map Text [Id]) | Just o <- [parsed "seen" r]])) r
    text (String t) = String (called t)
    text v = v

-- | What the tree is asked with: the map as it is worked on, in which branch and view; why a use cannot be opened; what
-- became of a file reflected; and how the tree looks.
data Asked = Asked { state :: State, here :: Id, view :: Text, lacks :: M.Map Text Text, files :: M.Map Id Text, look :: [Look] }

data Look = Look Row Row

instance FromJSON Look where
  parseJSON = withObject "look" $ \o -> Look <$> o .:? "match" .!= mempty <*> o .: "set"

data Line = Line { key :: Id, parent :: Maybe Id, says :: Row }

-- | The tree, and is there something that is not saved?
tree :: [Use] -> [Row] -> Asked -> Either String ([Row], Bool)
tree us recipe a = do
  saved <- over us recipe (here a)
  root <- if T.null (here a) then pure saved else over us recipe ""
  branches <- sequence [(,) b <$> (if str "id" b == here a then pure (Just (state a)) else over us recipe (str "id" b)) | b <- recipe, isBranch b]
  let base = if T.null (here a) then Just (state a) else root
      known v = let vs = T.splitOn "+" v in not (null vs) && all (`elem` map name us) vs
      joined = nub [v | v <- view a : map (str "use") recipe <> map (str "id") recipe, "+" `T.isInfixOf` v, known v]
      at = if T.null (here a) then view a else here a
      plain = Line "plain" Nothing (say "plain" "plain" (if isJust root then "done" else "none") (T.pack (show (maybe 0 (length . rows) base))) (changed "plain"))
      use u = Line (name u) (Just (on u)) (about (name u) (name u) base (changed (name u)))
      join' v = Line v (Just (last (T.splitOn "+" v))) (KM.insert "also" (String (T.intercalate "+" (init (T.splitOn "+" v)))) (about v v base False))
      branch (b, s) = Line (str "id" b) (Just (if T.null (str "branch" b) then (if str "use" b `elem` map name us || str "use" b `elem` joined then str "use" b else "map") else str "branch" b))
        (KM.insert "branch" (Bool True) (about (str "id" b) (str "use" b) s (str "id" b == here a && isChanged saved)))
      changed k = T.null (here a) && maybe False (\s -> part k (tidy s) /= part k (tidy (state a))) saved
      ls = plain : map use us <> map join' joined <> map branch branches
      ids = S.fromList (map key ls)
  unless (S.size ids == length ls && all (maybe True (`S.member` ids) . parent) ls) (Left "not a tree of uses")
  let places = laid [(key l, parent l) | l <- ls]
      points = [looks (look a) (KM.union (KM.fromList (["id" .= key l, "from" .= key l, "to" .= key l, "go_" .= ("go " <> key l), "at_" .= p] <> ["here" .= True | key l == at])) (says l)) | l <- ls, Just p <- [M.lookup (key l) places]]
      arrows = [KM.fromList ["id" .= ("e" <> T.pack (show n)), "from" .= p, "to" .= key l] | (n, (l, p)) <- zip [1 :: Int ..] [(l, p) | l <- ls, Just p <- [parent l]]]
  pure (points <> arrows, isChanged saved)
  where
    isChanged saved = fmap tidy' saved /= Just (tidy' (state a))
    tidy' s = let t = tidy s in (byId (rows t), M.filter (not . null) (seen t), with t)
    -- what a use has of the map
    part k s | k == "plain" = (M.map (KM.filterWithKey (\c _ -> c `elem` ["from", "to"])) (byId (rows s)), [], mempty)
             | otherwise = (M.filter (not . KM.null) (M.map (KM.filterWithKey (\c _ -> mine k (K.toText c))) (byId (rows s))), M.findWithDefault [] k (seen s), if k == "map" then with s else mempty)
    mine k c = c `notElem` ["id", "from", "to"] && maybe "map" name (find ((c `elem`) . columns) us) == k
    about i v s star = case mapMaybe (`M.lookup` lacks a) (T.splitOn "+" v) of
      why : _ -> KM.insert "why_" (String why) (KM.insert "can_" (Bool False) (say' i v "none" (": " <> why) star))
      [] -> let parts = [progress u =<< s | n <- T.splitOn "+" v, Just u <- [find ((== n) . name) us]]
                opened = [p | Just p <- parts]
                far | null opened = "none"
                    | length opened == length parts && all (\(d, n) -> d == n && n > 0) opened = "done"
                    | otherwise = "some"
            in case parts of
                 [_] | Just (d, n) <- fmap counted s >>= ($ v) -> KM.insert "left_" (toJSON (n - d)) (say i v far (T.pack (show d) <> "/" <> T.pack (show n)) star)
                 _ -> say' i v far "" star
    counted s v = (`count` s) <$> find ((== v) . name) us
    -- (what was saved of a use was done in it, if it was opened since or not)
    progress u s = if name u `M.member` seen s || begun recipe u then Just (count u s) else Nothing
    say i v far n = say' i v far (" " <> n)
    say' :: Id -> Text -> Text -> Text -> Bool -> Row
    say' i v far more star = KM.union (KM.fromList (["use" .= v, "state_" .= far, "can_" .= True, "what_" .= (i <> more <> (if star then " *" else ""))] <> ["file_" .= f | Just f <- [M.lookup i (files a)]])) reflected
      where reflected = maybe mempty (\r -> KM.fromList (["path" .= p | Just p <- [KM.lookup "path" r]] <> ["open_" .= o | M.lookup i (files a) /= Just "gone", Just o <- [KM.lookup "open" r]])) (the i recipe)

-- | How many of the points are settled in a use, of how many. A box, which is drawn round what it holds, is none.
count :: Use -> State -> (Int, Int)
count u s = (length (filter settled ps), length ps)
  where
    boxes = S.fromList [str "from" r | r <- rows s, KM.lookup "in" r `elem` map Just [Bool True, String "true", String "True"]]
    ps = [r | r <- rows s, str "from" r == str "id" r, str "to" r == str "id" r, str "id" r `S.notMember` boxes]
    looked = S.fromList (M.findWithDefault [] (name u) (seen s))
    settled r = str "id" r `S.member` looked || maybe False (\c -> KM.member (K.fromText c) (clean r)) (counts u)

-- | Of the colour, the icon and whatever else is set, each by the first rule that fits and sets it.
looks :: [Look] -> Row -> Row
looks ls r = foldl (flip KM.union) r [KM.difference s before | (s, before) <- zip sets (scanl KM.union mempty sets)]
  where sets = [KM.filterWithKey (\k _ -> k `elem` ["color", "icon"]) s | Look m s <- ls, and [KM.lookup k r == Just v | (k, v) <- KM.toList m]]

-- | As deep as it is steps from the root (the use @flow@); the first of a point's children below it, each other across.
laid :: [(Id, Maybe Id)] -> M.Map Id (Double, Double)
laid ls = either (const M.empty) (M.fromList . map (fmap at)) (table (B.unlines (map (L.toStrict . encode) plain)) >>= shown (Way False 1))
  where
    kids = M.fromListWith (flip (<>)) [(p, [i]) | (i, Just p) <- ls]
    lanes = M.fromList (snd (go 0 (T.concat (take 1 [i | (i, Nothing) <- ls]))))
    -- each subtree beside the one before it
    go :: Int -> Id -> (Int, [(Id, Int)])
    go n i = case M.findWithDefault [] i kids of
      [] -> (n + 1, [(i, n)])
      ks -> let (n', out) = foldl (\(m, done) k -> let (m', more) = go m k in (m', done <> more)) (n, []) ks in (n', (i, n) : out)
    plain = [object ["id" .= i, "from" .= i, "to" .= i, "lane" .= M.findWithDefault 0 i lanes] | (i, _) <- ls]
         <> [object ["id" .= (">" <> i), "from" .= p, "to" .= i] | (i, Just p) <- ls]

-- the same whatever was written for nothing
tidy :: State -> State
tidy s = s { rows = map clean (rows s), seen = M.map (nub . sort . filter (`S.member` there)) (seen s) }
  where there = S.fromList (map (str "id") (rows s))

clean :: Row -> Row
clean = KM.filter (`notElem` [Null, String ""])

byId :: [Row] -> M.Map Id Row
byId rs = M.fromList [(str "id" r, r) | r <- rs]

the :: Id -> [Row] -> Maybe Row
the i = listToMaybe . filter ((== i) . str "id")

-- (one that was only reflected has a row, but adds nothing)
begun :: [Row] -> Use -> Bool
begun recipe u = maybe False (KM.member "adds") (the (name u) recipe)

isBranch :: Row -> Bool
isBranch = KM.member "branch"

adds :: Row -> [(Id, Row)]
adds r = [(K.toText k, o) | (k, Object o) <- KM.toList (get "adds" r)]

str :: Key -> Row -> Text
str k r = case KM.lookup k r of Just (String s) -> s; _ -> ""

parsed :: FromJSON a => Key -> Row -> Maybe a
parsed k r = KM.lookup k r >>= either (const Nothing) Just . parseEither parseJSON

get :: (Monoid a, FromJSON a) => Key -> Row -> a
get k = fromMaybe mempty . parsed k

-- n2 before n10
natural :: Id -> (Text, Int, Text)
natural i = let d = T.takeWhileEnd isDigit i in (T.dropWhileEnd isDigit i, fromMaybe 0 (readMaybe (T.unpack (T.take 9 d))), i)

verbs :: [Verb]
verbs =
  [ Verb "recipe.over" "uses, recipe (its rows), id (\"\": the trunk): the map's state there, null if it was never saved" $ \p -> do
      us <- param "uses" p
      r <- param "recipe" p
      i <- param "id" p
      s <- over us r i
      Right (object ["state" .= s])
  , Verb "recipe.keep" "uses, recipe, id, state [, of, use: a new branch] [, names {former: new}]: the recipe with it" $ \p -> do
      us <- param "uses" p
      r <- param "recipe" p
      i <- param "id" p
      s <- param "state" p
      new <- if KM.member "of" p then fmap Just ((,) <$> param "of" p <*> param "use" p) else Right Nothing
      names <- if KM.member "names" p then param "names" p else Right mempty
      r' <- keep us i new names s r
      Right (object ["recipe" .= r'])
  , Verb "recipe.tree" "uses, recipe, state, here, view, lacks {use: why}, files {id: gone | changed}, look [{match, set}]: the tree, and what is not saved" $ \p -> do
      us <- param "uses" p
      r <- param "recipe" p
      a <- Asked <$> param "state" p <*> param "here" p <*> param "view" p <*> param "lacks" p <*> param "files" p <*> param "look" p
      (t, unsaved) <- tree us r a
      Right (object ["tree" .= t, "unsaved" .= unsaved])
  ]

param :: FromJSON a => Text -> Params -> Either String a
param k p = case KM.lookup (K.fromText k) p of
  Nothing -> Left (T.unpack k <> " is needed")
  Just v -> either (Left . ((T.unpack k <> ": ") <>)) Right (parseEither parseJSON v)
