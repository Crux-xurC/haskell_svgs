-- | activity: a draft to write tezcatl's activity.json from (Use.Activity), served as JSON lines. It writes to no file.
module Main (main) where

import Tzp.Tool (run)
import Use.Activity (verbs)

main :: IO ()
main = run verbs
