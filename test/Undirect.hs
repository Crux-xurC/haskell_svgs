{-# LANGUAGE OverloadedStrings #-}

-- | undirect: a directed map, by hand, and the JSON it is given in.
module Main (main) where

import Data.Aeson
import Data.Either (isLeft)
import Data.Text (Text)
import System.Exit (exitFailure)
import Tzp.Tool (answerWith)
import Use.Undirect

-- --- undirect -------------------------------------------------------------

node, made :: Text -> Node
node i = Node i Nothing "grey" Nothing False
made i = Node i Nothing "grey" Nothing True

-- Two relations that met before @c@, a loop, a node in a container, and an arrow
-- drawn after the map was directed.
undirectChecks :: [(String, Bool)]
undirectChecks =
  [ ("undirect takes the made nodes out", undirect directed == source)
  , ("a map never directed stays", undirect source == source)
  , ("containment only", undirect (L0 "c" held [Arc "p_k" "p" "k"]) == L0 "c" held [])
  ]
  where
    held     = [node "p", (node "k") { nodeWithin = Just "p" }]
    source   = L0 "m" ([node "a", node "b", node "c"] ++ held)
                 [Arc "f1" "a" "c", Arc "f2" "b" "c", Arc "f3" "b" "b", Arc "f4" "a" "b"]
    directed = L0 "m" (l0Nodes source ++ map made ["f1", "f2", "f3", "c_merge"])
                 [ Arc "a_f1" "a" "f1", Arc "f1_c_merge" "f1" "c_merge", Arc "b_f2" "b" "f2"
                 , Arc "f2_c_merge" "f2" "c_merge", Arc "b_f3" "b" "f3", Arc "f3_b" "f3" "b"
                 , Arc "c_merge_c" "c_merge" "c", Arc "p_k" "p" "k", Arc "f4" "a" "b" ]

l0Checks :: [(String, Bool)]
l0Checks =
  [ ("an arc without a name gets one", fmap l0Arcs (eitherDecode "{\"map\":\"m\",\"nodes\":[{\"id\":\"a\"},{\"id\":\"b\"}],\"arcs\":[[\"a\",\"b\"],{\"from\":\"a\",\"to\":\"b\"},{\"id\":\"x\",\"from\":\"b\",\"to\":\"a\"}]}")
        == Right [Arc "a_b" "a" "b", Arc "a_b_2" "a" "b", Arc "x" "b" "a"])
  ]

main :: IO ()
main = do
  -- as a tool: the map in the parameters, or a file that is not there
  given <- answerWith ready verbs "undirect.map" (one (object ["nodes" .= [node "a", made "f"], "arcs" .= [["a", "f"], ["f", "a" :: Text]]]))
  lost <- answerWith ready verbs "undirect.map" (one (object ["path" .= ("/nowhere/at/all" :: Text)]))
  none <- answerWith ready verbs "undirect.map" mempty
  let tool = [("the map in the parameters", given == Right (toJSON (L0 "" [node "a"] [Arc "f" "a" "a"]))), ("no file, and no map, are said", isLeft lost && isLeft none)]
  case [name | (name, False) <- l0Checks ++ undirectChecks ++ tool] of
    []  -> putStrLn "ok"
    bad -> putStrLn ("failed: " <> show bad) >> exitFailure
  where one v = case v of Object o -> o; _ -> mempty
