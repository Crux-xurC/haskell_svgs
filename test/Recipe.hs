{-# LANGUAGE OverloadedStrings #-}
-- | Recipes: small ones by hand, and 300 maps made at random (always the same) that are saved, branched and laid over again.
module Main (main) where

import Control.Monad (unless)
import Data.Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.Either (isLeft)
import Data.List (sort, sortOn)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import System.Exit (exitFailure)
import Use.Recipe
import Use.Rows (Row)

uses :: [Use]
uses = [Use "map" "plain" ["at", "label", "in"] (Just "at"), Use "name" "map" ["name"] (Just "name"), Use "icon" "name" ["icon"] (Just "icon"), Use "text" "name" [] Nothing, Use "color" "map" ["color"] (Just "color"), Use "flow" "map" [] Nothing]

point :: Text -> [(Key, Value)] -> Row
point i ps = KM.fromList (["id" .= i, "from" .= i, "to" .= i] <> ps)

main :: IO ()
main = do
  let s0 = State [point "a" ["at" .= [1, 2 :: Int], "icon" .= t "x", "note" .= t "mine"], point "b" ["at" .= [2, 2 :: Int], "icon" .= Null], KM.fromList ["id" .= t "f", "from" .= t "a", "to" .= t "b", "color" .= t "blue"]]
                 (M.fromList [("map", []), ("icon", [])]) (KM.fromList ["cell" .= [10, 10 :: Int]]) (toJSON [1 :: Int])
      seenB s = s { seen = M.insert "icon" ["b"] (seen s) }
      r0 = ok (keep uses "" Nothing mempty s0 [])
      moved = s0 { rows = [KM.insert "at" (toJSON [9, 9 :: Int]) (head' (rows s0)), point "n10" [], point "n2" []] }
      r1 = ok (keep uses "alt" (Just ("", "icon")) mempty moved r0)
      -- the trunk is changed after: the branch has it too, but for its own
      later = s0 { rows = map (\r -> if text "id" r == "a" then KM.insert "icon" "y" r else r) (rows s0) }
      r2 = ok (keep uses "" Nothing mempty later r1)
      ask' s h v = Asked s h v (M.fromList [("flow", "not made yet")]) mempty (ok (eitherDecode "[{\"match\":{\"state_\":\"done\"},\"set\":{\"color\":\"green\"}},{\"match\":{\"use\":\"icon\"},\"set\":{\"icon\":\"image\"}},{\"set\":{\"color\":\"grey\",\"icon\":\"any\"}}]"))
      treeOf r s h v = ok (tree uses r (ask' s h v))
      field k i (rs, _) = [v | r <- rs, text "id" r == i, Just v <- [KM.lookup k r]]
      s1 = seenB s0
      checks =
        [ ("each column goes to its use, one of none to map", [text "id" r | r <- r0] == ["plain", "map", "icon", "color"] && fmap (KM.lookup "a") (obj "adds" (r0 !! 1)) == Just (Just (object ["at" .= [1, 2 :: Int], "note" .= t "mine"])))
        , ("saved and laid over it is the same", same (over uses r0 "") s0)
        , ("a branch has only what differs", obj "adds" (last r1) == Just (KM.fromList ["a" .= object ["at" .= [9, 9 :: Int]], "n10" .= ends "n10", "n2" .= ends "n2"]) && KM.lookup "gone" (last r1) == Just (toJSON [t "b", "f"]))
        , ("and gives the map again, n2 before n10", fmap (map (text "id") . rows) (ok (over uses r1 "alt")) == Just ["a", "n2", "n10"] && same (over uses r1 "alt") moved)
        , ("what the trunk gets the branch has", [text "icon" r | Just s <- [ok (over uses r2 "alt")], r <- take 1 (rows s)] == ["y"])
        , ("the trunk is as it was after a branch", same (over uses r1 "") s0)
        , ("rows renamed are renamed in a branch", [text "id" r | Just s <- [ok (over uses (ok (keep uses "" Nothing (M.fromList [("a", "n1")]) s0 { rows = map (rename "a" "n1") (rows s0) } r1)) "alt")], r <- rows s] == ["n1", "n2", "n10"])
        , ("with no recipe nothing is done", let u = treeOf [] s0 { seen = mempty } "" "map" in concat [field "state_" i u | i <- ["plain", "map", "icon", "text"]] == replicate 4 "none" && snd u)
        , ("how far each is", field "what_" "icon" (treeOf r0 s0 "" "icon") == ["icon 1/2"] && field "state_" "icon" (treeOf r0 s0 "" "icon") == ["some"] && field "state_" "map" (treeOf r0 s0 "" "icon") == ["done"])
        , ("left empty on purpose is done, and is not saved yet", let u = treeOf r0 s1 "" "icon" in field "what_" "icon" u == ["icon 2/2 *"] && field "state_" "icon" u == ["done"] && field "color" "icon" u == ["green"] && field "icon" "icon" u == ["image"] && snd u)
        , ("what was saved is begun, if opened since or not; what was only reflected is not", let r = KM.fromList ["id" .= t "text", "path" .= t "p", "open" .= t "take text"] : r0; u = treeOf r s0 { seen = mempty } "" "map" in concat [field "state_" i u | i <- ["map", "icon", "text"]] == ["done", "some", "none"] && field "open_" "text" u == ["take text"])
        , ("saved it is not marked", let u = treeOf (ok (keep uses "" Nothing mempty s1 r0)) s1 "" "icon" in field "what_" "icon" u == ["icon 2/2"] && not (snd u))
        , ("opening a use is nothing to save", not (snd (treeOf r0 s0 { seen = M.insert "text" [] (seen s0) } "" "text")))
        , ("what cannot be opened says why", field "what_" "flow" (treeOf r0 s0 "" "map") == ["flow: not made yet"] && field "can_" "flow" (treeOf r0 s0 "" "map") == [Bool False])
        , ("a branch hangs on its use, and is here", let u = treeOf r1 moved "alt" "icon" in ("icon", "alt") `elem` edges (fst u) && field "here" "alt" u == [Bool True] && null (field "here" "icon" u) && not (snd u))
        , ("joined views hang on the last, and say the other", let u = treeOf r0 s0 "" "icon+color" in ("color", "icon+color") `elem` edges (fst u) && field "also" "icon+color" u == ["icon"])
        , ("no two in one place", let u = fst (treeOf r1 s0 "" "icon+color") in let ps = [show v | r <- u, Just v <- [KM.lookup "at_" r]] in M.size (M.fromList [(p, ()) | p <- ps]) == length ps && length ps == 9)
        , ("a wrong name, one twice, and one of nothing are refused", all isLeft [keep uses "icon" (Just ("", "icon")) mempty s0 r0, keep uses "a b" (Just ("", "icon")) mempty s0 r0, keep uses "alt" (Just ("", "icon")) mempty s0 r1, keep uses "alt" (Just ("", "icon")) mempty s0 [], keep uses "no" Nothing mempty s0 r1])
        , ("a loop of branches is refused", isLeft (over uses [KM.insert "branch" "alt" r | r <- r1] "alt"))
        ]
      made = [(n, a, b, c) | n <- [1 .. 300], let { a = random n; b = random (n + 1000); c = random (n + 2000) }]
      bad = [n | (n, a, b, c) <- made
                , let { r = ok (keep uses "" Nothing mempty a []); r' = ok (keep uses "p" (Just ("", "map")) mempty b r); r'' = ok (keep uses "q" (Just ("p", "icon")) mempty c r') }
                , not (same (over uses r'' "") a && same (over uses r'' "p") b && same (over uses r'' "q") c && same (over uses (ok (keep uses "p" Nothing mempty a r')) "p") a && not (snd (treeOf r'' c "q" "map")))]
  mapM_ (\(n, good) -> unless good (putStrLn ("FAIL " <> n))) checks
  unless (null bad) (putStrLn ("FAIL at random: " <> show (take 5 bad)))
  unless (all snd checks && null bad) exitFailure
  putStrLn ("ok, " <> show (length made) <> " maps at random")
  where
    t = id :: Text -> Text
    ok :: Either String a -> a
    ok = either error id
    head' = foldr const mempty
    ends i = object ["from" .= t i, "to" .= t i]
    obj k r = case KM.lookup k r of Just (Object o) -> Just o; _ -> Nothing
    text k r = case KM.lookup k r of Just (String s) -> s; _ -> ""
    rename a b = fmap (\v -> if v == String a then String b else v)
    edges rs = [(text "from" r, text "to" r) | r <- rs, text "from" r /= text "to" r]
    same got s = case got of
      Right (Just g) -> norm g == norm s
      _ -> False
    norm s = (sortOn (text "id") (map (KM.filter (/= Null)) (rows s)), M.filter (not . null) (M.map sort (seen s)), with s, sorted s)

random :: Int -> State
random n = State (pts <> arrows) (M.fromList [("icon", [i | (k, i) <- zip [0 ..] ids, r (k + 70) 4 == 0])]) (KM.fromList ["cell" .= r 90 3]) (toJSON (r 91 2))
  where
    ids = ["n" <> T.pack (show k) | k <- [1 .. 12 :: Int], r k 3 > 0]
    pts = [point i ([("at", toJSON [r (k + 20) 3, 1]) | r (k + 30) 2 == 0] <> [("icon", toJSON (T.pack (show (r (k + 40) 3)))) | r (k + 50) 2 == 0]) | (k, i) <- zip [0 ..] ids]
    arrows = [KM.fromList ["id" .= ("f" <> i), "from" .= i, "to" .= j] | (k, i, j) <- zip3 [0 ..] ids (drop 1 ids), r (k + 60) 2 == 0]
    r :: Int -> Int -> Int
    r k m = (iterate (\x -> (x * 1103515245 + 12345) `mod` 2147483648) (n * 7919 + k * 104729) !! 4) `div` 65536 `mod` m
