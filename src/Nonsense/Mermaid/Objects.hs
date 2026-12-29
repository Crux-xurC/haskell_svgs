-- | Stage 1: take every object, with its label, out of the source. What is left
-- (the 'Skeleton') is ids, links and the boxes' nesting, so a label that looks
-- like an arrow can no longer be taken for one.
module Nonsense.Mermaid.Objects
  ( Skeleton
  , Row (..)
  , Token (..)
  , objects
  ) where

import           Data.Either            (lefts, rights)
import           Data.List              (mapAccumL)
import           Data.Maybe             (isJust)
import qualified Data.Map.Strict        as M
import           Data.Text              (Text)
import qualified Data.Text              as T
import           Nonsense.List
import           Nonsense.Mermaid.Syntax

type Skeleton = [(Int, Row)]

data Row = Open Text | Close | Tokens [Token]
  deriving (Eq, Show)

data Token
  = Ref Pos Text
  | And
  | Arrows Pos Link
  deriving (Eq, Show)

-- | The objects, each where it is first named, the skeleton, and what could
-- not be read.
objects :: [(Int, Text)] -> ([Problem], [Object], Skeleton)
objects source = (lefts rows, M.elems found, [(n, r) | (n, r, _) <- good])
  where
    rows  = snd (mapAccumL row 0 source)
    good  = rights rows
    found = foldl' add M.empty (concat [os | (_, _, os) <- good])
    add m o = M.insertWith (flip merge) (objId o) o m

-- | An object named again: a label or a box says more than a bare id.
merge :: Object -> Object -> Object
merge old new = old
  { objKind  = if Box `elem` [objKind old, objKind new] then Box else Point
  , objLabel = if said then objLabel new else objLabel old
  , objNote  = if said then objNote new else objNote old
  , objShape = if objKind old == Box || objKind new == Box then Nothing else if said then objShape new else objShape old
  }
  where
    said = isJust (objLabel new)

row :: Int -> (Int, Text) -> (Int, Either Problem (Int, Row, [Object]))
row unnamed (n, l)
  | l == "end"                             = (unnamed, Right (n, Close, []))
  | Just title <- T.stripPrefix "subgraph" l, T.null title || T.take 1 title `elem` [" ", "\t"]
                                           = box unnamed n (T.strip title)
  | otherwise = (unnamed, (\(ts, os) -> (n, Tokens ts, os)) <$> tokens n l)

-- | @subgraph id[title]@, @subgraph id@, or only a title: then mermaid, and so
-- we, name it by its number.
box :: Int -> Int -> Text -> (Int, Either Problem (Int, Row, [Object]))
box k n s = case takeId s of
  Just (i, rest)
    | T.null (T.strip rest) -> named i i
    | Just ((_, title), end) <- takeLabel (T.stripStart rest), T.null (T.strip end) -> named i title
  _ | T.null s                       -> (k, Left (Problem n "a subgraph with no name"))
    | T.any (`elem` ("[]{}" :: String)) s -> (k, Left (Problem n ("not understood: subgraph " <> s)))
    | otherwise                      -> (k + 1, open ("subGraph" <> T.pack (show n)) (T.dropAround (== '"') s))
  where
    named i title = (k, open i title)
    open i title =
      let (label, note) = split title
      in Right (n, Open i, [Object i Box label note Nothing (n, 1)])

-- | One line of ids and links, the labels taken out as objects.
tokens :: Int -> Text -> Either Problem ([Token], [Object])
tokens n l = go (T.stripStart l)
  where
    at t = (n, T.length l - T.length t + 1)
    go t
      | T.null t = Right ([], [])
      | Just rest <- T.stripPrefix "&" t = first (And :) <$> next rest
      | Just (link, rest) <- takeLink t  = first (Arrows (at t) link :) <$> next rest
      | Just (i, rest) <- takeId t =
          let (label, after) = maybe (Nothing, rest) (\(x, r) -> (Just x, r)) (takeLabel rest)
              (name, note)   = maybe (Nothing, Nothing) (split . snd) label
              object         = Object i Point name note (fst <$> label) (at t)
          in (\(ts, os) -> (Ref (at t) i : ts, object : os)) <$> (next =<< styled after)
      | otherwise = Left (Problem n ("not understood: " <> T.take 40 t))
    next = go . T.stripStart
    first f (a, b) = (f a, b)
    -- a node's class is a look, not an object
    styled t = case T.stripPrefix ":::" t of
      Just r  -> maybe (Left (Problem n ("not understood: " <> t))) (Right . snd) (takeId r)
      Nothing -> Right t
