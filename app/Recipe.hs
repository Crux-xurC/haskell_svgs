-- | recipe: what was made of a map, and how far it is (Use.Recipe), served as JSON lines.
module Main (main) where

import Tzp.Tool (run)
import Use.Recipe (verbs)

main :: IO ()
main = run verbs
