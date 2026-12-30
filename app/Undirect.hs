-- | undirect: a map that flagman's @direct@ was written over, back to its source (Use.Undirect), served as JSON lines.
module Main (main) where

import Tzp.Tool (runWith)
import Use.Undirect (ready, verbs)

main :: IO ()
main = runWith ready verbs
