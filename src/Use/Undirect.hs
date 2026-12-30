{-# LANGUAGE OverloadedStrings #-}
-- | The way back from a map that flagman's @direct@ was written over, as its stores were before the views. There an arrow
-- @f1 : A → B@ was the node @f1@ with the arcs @A → f1@ and @f1 → B@, arrows that met before @B@ had a node @B_merge@, both
-- marked @derived@, and containment was a bare arc. docs/undirect.md.
module Use.Undirect (Node (..), Arc (..), L0 (..), undirect, verbs, ready) where

import Control.Applicative ((<|>))
import Data.Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString qualified as B
import Data.List (mapAccumL)
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Tzp.Tool

verbs :: [Verb]
verbs = [Verb "undirect.map" "nodes, arcs [, map], or path (a JSON file with them): the map without what `direct` made" (fmap (toJSON . undirect) . parseEither parseJSON . Object)]

-- | path=PATH: the map is read from there.
ready :: Params -> IO (Either String Params)
ready p = case KM.lookup "path" p of
  Nothing -> pure (Right p)
  Just (String path) -> either (Left . ((T.unpack path <> ": ") <>)) Right . eitherDecodeStrict <$> B.readFile (T.unpack path)
  Just _ -> pure (Left "path: a text")

-- | The source diagram of a directed map: drop the derived nodes, join each path
-- through them back into one arc, which has the relation node's id, and drop the bare
-- containment arcs (@within@ says the same). A map that was never directed is
-- returned as is.
--
-- In a directed map a bare arc @P → child@ is containment, as a relation between
-- the two would have been reified. An arc that names an unknown node is kept.
undirect :: L0 -> L0
undirect l0
  | directed  = l0 { l0Nodes = srcNodes, l0Arcs = concatMap contract (l0Arcs l0) }
  | otherwise = l0
  where
    srcNodes    = filter (not . nodeDerived) (l0Nodes l0)
    derivedIds  = S.fromList [nodeId n | n <- l0Nodes l0, nodeDerived n]
    containment = S.fromList [(p, nodeId n) | n <- srcNodes, Just p <- [nodeWithin n]]
    -- With no derived node, only a map of nothing but containment is directed.
    directed    = not (S.null derivedIds) || all contains (l0Arcs l0)
    outs        = M.fromListWith (flip (++)) [(a, [b]) | Arc _ a b <- l0Arcs l0]
    contains r  = (arcFrom r, arcTo r) `S.member` containment

    contract r@(Arc _ a b)
      | a `S.member` derivedIds = []
      | contains r              = []
      | b `S.member` derivedIds = [Arc b a t | t <- follow S.empty b]
      | otherwise               = [r]
    follow seen x
      | x `S.notMember` derivedIds = [x]
      | x `S.member` seen          = []
      | otherwise = concatMap (follow (S.insert x seen)) (M.findWithDefault [] x outs)

-- | One node; @label@ and @within@ (its container) are optional, @derived@ marks one that was made.
data Node = Node
  { nodeId      :: Text
  , nodeLabel   :: Maybe Text
  , nodeColor   :: Text
  , nodeWithin  :: Maybe Text
  , nodeDerived :: Bool
  }
  deriving (Eq, Show)

-- | An arrow @from → to@, with an id of its own.
data Arc = Arc
  { arcId   :: Text
  , arcFrom :: Text
  , arcTo   :: Text
  }
  deriving (Eq, Ord, Show)

-- | A whole map: its name, its nodes, and its arcs.
data L0 = L0
  { l0Map   :: Text
  , l0Nodes :: [Node]
  , l0Arcs  :: [Arc]
  }
  deriving (Eq, Show)

instance ToJSON Node where
  toJSON n =
    object $
      catMaybes
        [ Just ("id" .= nodeId n)
        , (\l -> "label" .= l) <$> nodeLabel n
        , Just ("color" .= nodeColor n)
        , (\w -> "within" .= w) <$> nodeWithin n
        , if nodeDerived n then Just ("derived" .= True) else Nothing
        ]

instance FromJSON Node where
  parseJSON = withObject "Node" $ \o ->
    Node
      <$> o .: "id"
      <*> o .:? "label"
      <*> o .:? "color" .!= "grey"
      <*> o .:? "within"
      <*> o .:? "derived" .!= False

instance ToJSON L0 where
  toJSON l =
    object
      [ "map" .= l0Map l
      , "nodes" .= l0Nodes l
      , "arcs" .= [object ["id" .= i, "from" .= a, "to" .= b] | Arc i a b <- l0Arcs l]
      ]

instance FromJSON L0 where
  parseJSON = withObject "L0" $ \o -> do
    m <- o .:? "map" .!= ""
    ns <- o .: "nodes"
    raw <- mapM arc =<< o .: "arcs"
    -- a map written by hand may leave the names out
    let ids = S.fromList (map nodeId ns ++ [i | (Just i, _, _) <- raw])
        name used (Just i, a, b)  = (used, Arc i a b)
        name used (Nothing, a, b) = let i = freshId (a <> "_" <> b) used in (S.insert i used, Arc i a b)
    pure (L0 m ns (snd (mapAccumL name ids raw)))
    where
      arc v = named v <|> pair v
      named = withObject "arc" (\a -> (,,) <$> a .:? "id" <*> a .: "from" <*> a .: "to")
      pair v = parseJSON v >>= \xs -> case xs of
        [a, b] -> pure (Nothing, a, b) :: Parser (Maybe Text, Text, Text)
        _      -> fail ("arc must be [from, to], got " <> show xs)

-- | @base@ if free, else @base_2@, @base_3@, … — a deterministic fresh id.
freshId :: Text -> S.Set Text -> Text
freshId base used = go (2 :: Int) base
  where
    go k i | i `S.member` used = go (k + 1) (base <> "_" <> T.pack (show k))
           | otherwise         = i
