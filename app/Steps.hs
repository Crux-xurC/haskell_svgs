-- | steps: what was done to a map, as a tree (Use.Steps), served as JSON lines.
module Main (main) where

import Tzp.Tool (run)
import Use.Steps (verbs)

main :: IO ()
main = run verbs
