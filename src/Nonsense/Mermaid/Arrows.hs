-- | Stage 2: the arrows, from the skeleton that stage 1 left. An arrow may be
-- drawn or only implied, as a box contains what stands in it. So there are
-- several methods, each a plain function to a list of arrows, and the result is
-- their composition: a new way to write an arrow is one more method.
module Nonsense.Mermaid.Arrows
  ( Method
  , methods
  , arrows
  ) where

import qualified Data.Map.Strict         as M
import           Data.Text               (Text)
import qualified Data.Text               as T
import           Nonsense.List
import           Nonsense.Mermaid.Objects
import           Nonsense.Mermaid.Syntax

type Method = Skeleton -> [Arrow]

-- | Where two methods give one object different containers, the earlier wins.
methods :: [Method]
methods = [drawn, nested, membership]

-- | What is wrong with the skeleton, what is worth a note, and the arrows.
arrows :: Skeleton -> ([Problem], [Problem], [Arrow])
arrows sk = (nesting sk ++ concatMap (either pure (const []) . chain) (tokenRows sk), notes, kept)
  where
    (notes, kept) = compose (concatMap ($ sk) methods)

-- | Put the methods' arrows together. Relations all stay. An object has one
-- container: a second is dropped with a note, which says if it only follows from the first (a composite); the same one
-- said twice is one.
compose :: [Arrow] -> ([Problem], [Arrow])
compose as = (reverse notes, reverse kept)
  where
    (notes, kept, held) = foldl' step ([], [], M.empty) as
    step (ns, ks, up) a
      | arrMeaning a == Relates = (ns, a : ks, up)
      | Just p <- M.lookup child up =
          if p == parent then (ns, ks, up) else (note (second child p parent) : ns, ks, up)
      | child `elem` chainOf up parent = (note (child <> " would contain itself") : ns, ks, up)
      | otherwise = (ns, a : ks, M.insert child parent up)
      where
        (parent, child) = (arrFrom a, arrTo a)
        note why = Problem (fst (arrPos a)) ("not taken into " <> parent <> ": " <> why)
    -- (all the containers are known here)
    second child p parent
      | parent `elem` chainOf held p = child <> " is in it already, by " <> p
      | otherwise = child <> " is already in " <> p <> "; if it is in both, let it be two nodes, one in each, and join them"
    chainOf up x = x : maybe [] (chainOf up) (M.lookup x up)

-- --- the methods -----------------------------------------------------------

-- | The links as they are drawn, but for those that state a membership.
drawn :: Method
drawn sk = [a | a <- links sk, sign a == Nothing]

-- | A box contains what is named in it. As in mermaid, the box that closes first
-- has the first claim, so an inner box keeps what the outer one names too.
nested :: Method
nested = go []
  where
    go open ((n, r) : rest) = case (r, open) of
      (Open i, _)                 -> go ((i, []) : [(o, ((n, 1), i) : xs) | (o, xs) <- take 1 open] ++ drop 1 open) rest
      (Close, (i, xs) : outer)    -> [contains i x p | (p, x) <- reverse xs, x /= i] ++ go outer rest
      (Close, [])                 -> go [] rest
      (Tokens ts, (i, xs) : outer) -> go ((i, reverse [(p, x) | Ref p x <- ts] ++ xs) : outer) rest
      (Tokens _, [])              -> go [] rest
    go _ [] = []

-- | Set notation on a link: @a --\>|∈| S@, @S --\>|∋| a@ (also ⊂ ⊆ ⊃ ⊇).
membership :: Method
membership sk = concat
  [ case sign a of
      Just True  -> [contains (arrTo a) (arrFrom a) (arrPos a)]
      Just False -> [contains (arrFrom a) (arrTo a) (arrPos a)]
      Nothing    -> []
  | a <- links sk ]

-- | Whether a link says that its start is in its end ('True'), or the reverse.
sign :: Arrow -> Maybe Bool
sign a = arrLabel a >>= (`lookup` signs)
  where
    signs = [(s, True) | s <- ["∈", "⊂", "⊆"]] ++ [(s, False) | s <- ["∋", "⊃", "⊇"]]

contains :: Text -> Text -> Pos -> Arrow
contains p x = Arrow p x Contains Nothing False False True False

-- --- reading the skeleton --------------------------------------------------

tokenRows :: Skeleton -> [(Int, [Token])]
tokenRows sk = [(n, ts) | (n, Tokens ts) <- sk]

links :: Skeleton -> [Arrow]
links = concatMap (either (const []) id . chain) . tokenRows

-- | @a & b --\> c --\> d@: each of a group to each of the next.
chain :: (Int, [Token]) -> Either Problem [Arrow]
chain (n, ts0) = group ts0 >>= uncurry go
  where
    go _ [] = Right []
    go from (Arrows p l : rest) = do
      (to, more) <- group rest
      let label = plain (linkText l)
          arrow a b = Arrow a b Relates (if T.null label then Nothing else Just label)
                        (linkDash l) (linkThick l) (linkHead l) (linkBoth l) p
      ([arrow a b | a <- from, b <- to] ++) <$> go to more
    go _ _ = wrong "an arrow expected between two ids"

    group (Ref _ i : And : rest) = (\(is, r) -> (i : is, r)) <$> group rest
    group (Ref _ i : rest)       = Right ([i], rest)
    group []                     = wrong "an arrow leads nowhere"
    group _                      = wrong "an id expected"
    wrong = Left . Problem n

-- | Every box closes, and every @end@ closes one.
nesting :: Skeleton -> [Problem]
nesting = go []
  where
    go open ((n, Open _) : rest)     = go (n : open) rest
    go (_ : open) ((_, Close) : rest) = go open rest
    go [] ((n, Close) : rest)        = Problem n "an end with no subgraph" : go [] rest
    go open (_ : rest)               = go open rest
    go open []                       = [Problem n "a subgraph with no end" | n <- reverse open]
