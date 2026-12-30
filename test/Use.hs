{-# LANGUAGE OverloadedStrings #-}
-- | The laws of docs/back.md, on small maps and on 300 made at random (always the same ones).
module Main (main) where

import Control.Monad (unless)
import Data.Aeson
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Char8 qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Either (isLeft)
import Data.List (nub)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import System.Exit (exitFailure)
import Use.Back
import Use.Flow
import Use.Rows
import Use.Verbs

main :: IO ()
main = do
  let small = file [node "a" [], node "b" [], node "c" [], node "d" [], node "box" [], arrow "f1" "a" "b" [], arrow "f2" "b" "c" [], arrow "f3" "a" "c" [], arrow "f4" "c" "d" [], arrow "f5" "d" "c" [], arrow "f6" "box" "a" ["kind" .= ("contain" :: Text)], arrow "f7" "box" "d" [], arrow "f8" "a" "a" []]
      s = places down small
      maps = [(way, randomMap n) | n <- [1 .. 300], let way = Way (even n) (if n `mod` 3 == 0 then 2 else 1)]
      every name law = (name, [n | (n, (w, m)) <- zip [1 :: Int ..] maps, not (law w m)])
      checks =
        [ ("ranks: past all that leads there, a loop shares one, a box has none", s == M.fromList [("a", (0, 0)), ("b", (0, 1)), ("c", (0, 2)), ("d", (1, 2))])
        , ("the ends of an isomorphism share a rank, and what comes after is after both", M.map snd (places down (file [node "p" [], node "x" [], node "y" [], node "z" [], arrow "f1" "p" "x" [], arrow "f2" "x" "y" ["kind" .= ("iso" :: Text)], arrow "f3" "y" "z" []])) == M.fromList [("p", 0), ("x", 1), ("y", 1), ("z", 2)])
        , ("towards the right, two cells a rank", places (Way True 2) small == M.fromList [("a", (0, 0)), ("b", (2, 0)), ("c", (4, 0)), ("d", (4, 1))])
        , ("an id twice, a line not JSON, a lane that is no number: refused", all isLeft [() <$ table (small <> small), () <$ table (small <> "{oops"), () <$ (table (file [node "a" ["lane" .= ("x" :: Text)]]) >>= shown down)])
        , ("a list's first line is passed over", places down ("{\"map\":\"x\"}\n" <> small) == s)
        , ("the map moved as a whole: one question for each joined part, no arrow bent", let m = file [node "a" ["at" .= at2 5 5], node "b" ["at" .= at2 5 6], node "z" ["at" .= at2 9 9], arrow "f" "a" "b" []] in fmap (map with . map fst) (ok (asks (tab m) (places down m))) == Just [["a", "b"], ["z"]] && ok (bent (tab m) (places down m)) == Just [])
        , ("an answer is of the piece as it was: another place, and it is asked again", let p = Piece (Just (1, 0)) ["a"]; m x = file [node "a" ["at" .= at2 x 0, "back" .= answered p flow1]] in map (fmap (map snd) . ok . (\b -> asks (tab b) (places down b))) [m (-1), m (-2)] == [Just [Just flow1], Just [Nothing]])
        , ("a choice that is 0, has no such parameter or a wrong one: refused", all (\c -> isLeft (backTable "1" (KM.fromList [("choices", c)]) (file [node "a" []]))) [object ["0" .= object []], object ["2" .= object ["way" .= (1 :: Int)]], object ["2" .= object ["step" .= (0 :: Int)]], object ["10" .= object []]])
        , ("a number not defined: refused", isLeft (backTable "2" mempty (file [node "a" []])))
        , ("not all answered: nothing is written", isLeft (backTable "answers" mempty (file [node "a" ["at" .= at2 3 3]])))
        ]
      laws =
        [ every "1 going back changes only at, and that only where it was off" (\w m -> let b = back "1" w m in strip ["at"] b == strip ["at"] m && back "0" w m == m)
        , every "2 settled, the flow is the same picture and nothing is off" (\w m -> let b = back "1" w m in places w b == places w m && ok (asks (tab b) (places w b)) == Just [])
        , every "3 settled twice is settled once" (\w m -> let b = back "1" w m in back "1" w b == b)
        , every "4 renamed and then shown is shown and then renamed" (\w m -> places w (renamed m) == M.mapKeys new (places w m))
        , every "4 a row added at the end that nothing joins moves no other" (\w m -> let q = places w (m <> file [node "zz" []]) in M.delete "zz" q == places w m)
        , every "5 a point moved keeps its rank, takes the lane, and moves no other" (\w m -> and [M.delete i (places w m') == M.delete i (places w m) && M.lookup i (places w m') == Just (if right w then (fst o, 7.25) else (7.25, snd o)) | (i, o) <- take 3 (M.toList (places w m)), Right l <- [moved w (tab m) i (7.25, 7.25)], let m' = put i ["lane" .= l] m])
        , every "6 the pieces are all the points, once; the bent arrows are those between two" (\w m -> let ps = maybe [] id (ok (pieces (tab m) (places w m))); of' i = [k | (k, p) <- zip [0 :: Int ..] ps, i `elem` with p] in M.keys (places w m) == M.keys (M.fromList [(i, ()) | p <- ps, i <- with p]) && length (concatMap with ps) == M.size (places w m) && ok (bent (tab m) (places w m)) == Just [f | (f, a, b) <- relations (tab m), of' a /= of' b])
        , every "7 every piece answered 0 is the map, 1 the flow" (\w m -> answeredAll w Keep m == strip [] m && answeredAll w (As (wayValue w)) m == strip [] (back "1" w m))
        , every "7 some of each: a piece goes as a whole" (\w m -> let b = answersIn w (cycle [Keep, As (wayValue w), As (wayValue turned)]) m; ps = [(p, k) | (p, Just k) <- maybe [] id (ok (asks (tab b) (places w b)))]; done = backWith "answers" w b in and [ok (placeOf (i, row i done)) == Just (case k of { Keep -> maybe Nothing id (ok (placeOf (i, row i m))); As v -> M.lookup i (places (if v == wayValue w then w else turned) m) }) | (p, k) <- ps, i <- with p])
        , every "8 another way taken for all, and shown that way: nothing is off" (\w m -> let b = either error id (backTable "2" (KM.insert "choices" (object ["2" .= wayValue turned]) (params w)) m) in ok (asks (tab b) (places turned b)) == Just [])
        ]
      asked = sum [length (maybe [] id (ok (asks (tab m) (places w m)))) | (w, m) <- maps]
  mapM_ (\(n, r) -> unless r (putStrLn ("FAIL " <> n))) checks
  mapM_ (\(n, r) -> unless (null r) (putStrLn ("FAIL " <> n <> ": " <> show (take 5 r)))) laws
  unless (all snd checks && all (null . snd) laws && asked > 300) exitFailure
  putStrLn ("ok, " <> show asked <> " pieces asked about")
  where
    down = Way False 1
    turned = Way True 3
    flow1 = As (wayValue down)
    wayValue w = Object (params w)
    ok = either (const Nothing) Just
    tab = either error id . table
    places w m = either error (M.fromList . map (fmap at)) (shown w (tab m))
    params :: Way -> Object
    params w = KM.fromList ["towards" .= (if right w then "right" else "down" :: Text), "step" .= step w]
    backWith k w = either error id . backTable k (params w)
    back = backWith
    answersIn w ks m = foldl (\b ((p, _), k) -> put (head' (with p)) ["back" .= answered p k] b) m (zip (either error id (asks (tab m) (places w m))) ks)
    answeredAll w k m = strip [] (backWith "answers" w (answersIn w (repeat k) m))
    head' = T.concat . take 1

at2 :: Double -> Double -> [Double]
at2 x y = [x, y]

node :: Text -> [(Key, Value)] -> Value
node i more = arrow i i i more

arrow :: Text -> Text -> Text -> [(Key, Value)] -> Value
arrow i a b more = object (["id" .= i, "from" .= a, "to" .= b] <> more)

file :: [Value] -> B.ByteString
file = B.concat . map ((<> "\n") . L.toStrict . encode)

rowsOf :: B.ByteString -> [Object]
rowsOf = map (either error id . eitherDecodeStrict) . B.lines

row :: Text -> B.ByteString -> Object
row i = mconcat . filter ((== Just (String i)) . KM.lookup "id") . rowsOf

strip :: [Text] -> B.ByteString -> [Object]
strip cs = map (\r -> foldr (KM.delete . K.fromText) r cs) . rowsOf

put :: Text -> [(Key, Value)] -> B.ByteString -> B.ByteString
put i new' = file . map (\r -> Object (if KM.lookup "id" r == Just (String i) then KM.union (KM.fromList new') r else r)) . rowsOf

new :: Text -> Text
new = ("r_" <>) . T.reverse

renamed :: B.ByteString -> B.ByteString
renamed = file . map (Object . KM.mapWithKey (\k v -> case v of String t | k `elem` ["id", "from", "to"] -> String (new t); _ -> v)) . rowsOf

-- | Up to 12 points and 18 arrows, some boxes, some points placed or with a lane.
randomMap :: Int -> B.ByteString
randomMap seed = file (map point [0 .. n - 1] <> [arrow ("f" <> num k) (p (r (100 + 3 * k) n)) (p (r (101 + 3 * k) n)) ["kind" .= (if r (102 + 3 * k) 9 == 0 then "contain" else "iso" :: Text) | r (102 + 3 * k) 9 < 2] | k <- [0 .. r 1 19 - 1], ends k])
  where
    n = 1 + r 0 12
    ends k = r (100 + 3 * k) n /= r (101 + 3 * k) n || r (102 + 3 * k) 9 /= 0
    p k = "p" <> num k
    num = T.pack . show
    point k = node (p k) (nub (["at" .= at2 (fromIntegral (r (20 + k) 3)) (fromIntegral (r (40 + k) 4)) | r (60 + k) 4 /= 0] <> ["lane" .= (fromIntegral (r (80 + k) 9) / 2 :: Double) | r (80 + k) 3 == 0]))
    r k m = (iterate (\x -> (x * 1103515245 + 12345) `mod` 2147483648) (seed * 7919 + k * 104729) !! 4) `div` 65536 `mod` m
