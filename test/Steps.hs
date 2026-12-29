{-# LANGUAGE OverloadedStrings #-}
-- | The tree of steps: small ones by hand, and 200 long ones made at random (always the same).
module Main (main) where

import Control.Monad (foldM, unless)
import Data.Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.Either (isLeft)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import System.Exit (exitFailure)
import Use.Rows (Row)
import Use.Steps

data Do = A Text [Text] | G Int | N Text

main :: IO ()
main = do
  let t = run' 200 [A "start" [], A "add" ["n1"], A "move" ["n1"], A "move" ["n1"], A "move" ["n2"], G 1, A "color" ["n1"], A "color" ["n1"]]
      checks =
        [ ("moved again: one step", what t == ["start", "add n1", "move n1 ×2", "move n2", "color n1", "color n1"])
        , ("after going back a branch", edges t == [("j0", "j1"), ("j1", "j2"), ("j2", "j3"), ("j1", "j4"), ("j4", "j5")])
        , ("the branch is across, as deep as its steps", ats t == [(0, 0), (0, 1), (0, 2), (0, 3), (1, 2), (1, 3)])
        , ("one is here, the last", hereOf t == ["j5"])
        , ("a point's command", [v | r <- t, Just (String v) <- [KM.lookup "go_" r]] == ["go j" <> T.pack (show n) | n <- [0 .. 5 :: Int]])
        , ("a move after going back to a move is a branch; a named one is not added to", what (run' 200 [A "start" [], A "move" ["a"], A "x" [], G 1, A "move" ["a"], N "good", A "move" ["a"]]) == ["start", "move a", "x", "good", "move a"])
        , ("many rows are counted", what (run' 200 [A "start" [], A "place" ["a", "b", "c", "d", "e"]]) == ["start", "place a b c +2"])
        , ("the oldest goes, not the start, a named one or the one here", let u = run' 4 ([A "start" [], A "a" [], N "keep"] <> replicate 6 (A "b" [])) in (names u, edges u) == (["j0", "j1", "j6", "j7"], [("j0", "j1"), ("j1", "j6"), ("j6", "j7")]))
        , ("what is no tree is refused", all isLeft [go "j9" t, go "j0" (t <> t), go "j0" [KM.insert "from" "j2" r | r <- t], write "j0" (M.fromList [("verb", "x")]) t])
        , ("an empty name is none", fmap what (write "j0" (M.fromList [("name", "a")]) t >>= write "j0" (M.fromList [("name", " ")])) == Right (what t))
        ]
      long = [(n, k, run' k (made n)) | n <- [1 .. 200], let k = 5 + n `mod` 30]
      bad = [n | (n, k, u) <- long, not ((length (names u) <= k || length (filter (not . kept) (drop 1 (points u))) <= 1) && length (hereOf u) == 1 && length (edges u) == length (names u) - 1 && take 1 (names u) == ["j0"] && length (M.fromList [(a, ()) | a <- ats u]) == length (names u) && all (\(a, b) -> depth u b == depth u a + 1) (edges u) && go (hereId u) u == Right u)]
  mapM_ (\(n, ok) -> unless ok (putStrLn ("FAIL " <> n))) checks
  unless (null bad) (putStrLn ("FAIL at random: " <> show (take 5 bad)))
  unless (all snd checks && null bad) exitFailure
  putStrLn ("ok, " <> show (sum [length (names u) | (_, _, u) <- long]) <> " points")
  where
    run' most = either error id . foldM (one most) []
    one :: Int -> [Row] -> Do -> Either String [Row]
    one most u d = case d of
      A v is -> rows <$> add most (Step v is "map" 5) u
      G n -> go ("j" <> T.pack (show n)) u
      N name -> write (hereId u) (M.fromList [("name", name)]) u
    hereId = T.concat . take 1 . hereOf
    points u = [r | r <- u, KM.lookup "from" r == KM.lookup "to" r]
    -- (the named ones may be more than the most; one that was here until now goes at the next step)
    kept r = text "name" r /= "" || KM.member "here" r
    text k r = case KM.lookup k r of Just (String s) -> s; _ -> ""
    names = map (text "id") . points
    what = map (text "what_") . points
    hereOf u = [text "id" r | r <- points u, KM.lookup "here" r == Just (Bool True)]
    edges u = [(text "from" r, text "to" r) | r <- u, text "from" r /= text "to" r]
    ats :: [Row] -> [(Double, Double)]
    ats u = [a | r <- points u, Just (Success a) <- [fromJSON <$> KM.lookup "at_" r]]
    depth u i = head' [y | (n, (_, y)) <- zip (names u) (ats u), n == i]
    head' = sum . take 1
    -- (to the start, for it is always there)
    made n = A "start" [] : [case r (3 * k) 8 of { 0 -> G 0; 1 -> N ("p" <> T.pack (show k)); x | x < 5 -> A "move" [T.pack (show (r (3 * k + 1) 2))]; _ -> A "color" ["n"] } | k <- [1 .. 60 :: Int], r (3 * k + 2) 12 /= 0 || k > 3]
      where r k m = (iterate (\x -> (x * 1103515245 + 12345) `mod` 2147483648) (n * 7919 + k * 104729) !! 4) `div` 65536 `mod` m
