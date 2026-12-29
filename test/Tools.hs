{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import Data.Aeson
import Data.Aeson.KeyMap qualified as KM
import System.Exit (exitFailure)
import Data.Either (isLeft)
import Tzp.Cell
import Tzp.Fire
import Tzp.Tool

check :: String -> Bool -> IO Bool
check what ok = do
  unless ok (putStrLn ("FAIL " <> what))
  pure ok

main :: IO ()
main = do
  let p = KM.fromList
  a <- answer verbs "cell.of" (p [("x", Number 17), ("y", Number 33), ("w", Number 8), ("h", Number 16)])
  b <- answer verbs "cell.of" (p [("x", String "8"), ("y", String "0"), ("w", String "8"), ("h", String "16")])
  c <- answer verbs "cell.at" (p [("col", Number 3), ("row", Number 2), ("w", Number 8), ("h", Number 16), ("ox", Number 4)])
  d <- answer verbs "cell.of" (p [("x", Number 1), ("y", Number 1), ("w", Number 0), ("h", Number 16)])
  e <- answer verbs "cell.at" (p [("col", Number 1.5), ("row", Number 1), ("w", Number 8), ("h", Number 16)])
  f <- answer verbs "no.such" mempty
  let table = "{\"scene\": 1}\n{\"id\":\"a\",  \"z\":1.50}\n\n{\"z\":2,\"id\":\"b\",\"a\":[]}\n{\"id\":\"c\"}"
  let grid = "/tmp/haskell-svgs-spec-grid.svg"
  writeFile grid "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"9\" height=\"18\" data-tzp-grid=\"9 18\"></svg>\n"
  writeFile (grid <> ".txt") "not a grid"
  g <- answerWith ready verbs "cell.of" (p [("x", Number 20), ("y", Number 40), ("grid", String "/tmp/haskell-svgs-spec-grid.svg")])
  h <- answerWith ready verbs "cell.of" (p [("x", Number 1), ("y", Number 1), ("grid", String "/tmp/haskell-svgs-spec-grid.svg.txt")])
  i <- answerWith ready verbs "cell.of" (p [("x", Number 1), ("y", Number 1), ("grid", String "/no/such.svg")])
  oks <- sequence
    [ check "cell.of" (a == Right (object ["col" .= (3 :: Int), "row" .= (3 :: Int)]))
    , check "cell.of, from text, on a border" (b == Right (object ["col" .= (2 :: Int), "row" .= (1 :: Int)]))
    , check "cell.at" (c == Right (object ["x" .= (20 :: Double), "y" .= (16 :: Double), "cx" .= (24 :: Double), "cy" .= (24 :: Double)]))
    , check "w 0 refused" (d == Left "w and h: more than 0")
    , check "a column is whole" (e == Left "col: a whole number")
    , check "no verb" (either (const True) (const False) f)
    , check "grid=PATH: its two numbers" (g == Right (object ["col" .= (3 :: Int), "row" .= (3 :: Int)]))
    , check "not a grid" (h == Left "/tmp/haskell-svgs-spec-grid.svg.txt is not a grid (tzp grid make makes one)")
    , check "no file: said, not the end" (either (const True) (const False) i)
    , check "gridSize, half pixels" (gridSize "<svg data-tzp-grid=\"8.5 17\">" == Just (8.5, 17))
    , check "a row written: the other lines to the byte, the columns' order" (writeRow ["via"] "b" [("via", toJSON [[5 :: Int, 8]])] table == Right "{\"scene\": 1}\n{\"id\":\"a\",  \"z\":1.50}\n\n{\"z\":2,\"id\":\"b\",\"a\":[],\"via\":[[5,8]]}\n{\"id\":\"c\"}")
    , check "Null takes a column away, and it was Null before" (((writeRow ["a"] "b" [("a", Null)] table) >>= columnsOf "b" ["a", "z"]) == Right [("a", Null), ("z", Number 2)])
    , check "a column not named, no such row, an id twice, a line not JSON: refused" (all isLeft [writeRow ["via"] "b" [("z", Null)] table, writeRow ["via"] "x" [] table, writeRow ["via"] "a" [] (table <> "\n{\"id\":\"a\"}"), writeRow ["via"] "a" [] (table <> "\n{oops")])
    , check "the list and the verdicts" (items "[{\"id\":\"l\",\"ask\":\"where\"}]" == Right [Item "l" "" "where"] && verdict "{\"ok\":false,\"say\":\"no\"}" == Right (Verdict Nothing "no") && isLeft (verdict "{\"ok\":true}"))
    , check "round trip" (and [cellOf (8, 16) (0, 0) (fst (cellAt (8, 16) (0, 0) (c', r))) == (c', r) | c' <- [1 .. 40], r <- [1 .. 20]])
    ]
  unless (and oks) exitFailure
  putStrLn "ok"
