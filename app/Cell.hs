-- | cell: the cells of a grid (Tzp.Cell), served to tezcatlipoca's bus.
module Main (main) where

import Tzp.Cell (ready, verbs)
import Tzp.Tool (runWith)

main :: IO ()
main = runWith ready verbs
