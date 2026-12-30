-- | Checks for the readers (mermaid, Markdown, icons) and the JSON lines.
module Main (main) where

import qualified Data.ByteString.Lazy.Char8 as BL
import           Data.Text       (Text)
import qualified Data.Text       as T
import           Nonsense.List
import           Nonsense.Mermaid (readMermaid)
import           Nonsense.Source
import           System.Exit     (exitFailure)

-- --- the stages ----------------------------------------------------------

chart :: [Text] -> Either [Problem] ([Problem], Diagram)
chart = readMermaid "m" . T.unlines . ("flowchart LR" :)

-- (from, to, contains) of every arrow
ends :: Either [Problem] ([Problem], Diagram) -> [(Text, Text, Bool)]
ends = either (const []) (map (\a -> (arrFrom a, arrTo a, arrMeaning a == Contains)) . diaArrows . snd)

stageChecks :: [(String, Bool)]
stageChecks =
  [ ("a label that looks like an arrow", ends (chart ["a[\"x --> y\"] --> b"]) == [("a", "b", False)])
  , ("each of a group to each of the next", ends (chart ["a & b --> c -.-> d"])
        == [("a", "c", False), ("b", "c", False), ("c", "d", False)])
  , ("text either way", map arrLabel (either (const []) (diaArrows . snd) (chart ["a -- yes --> b -->|no| c"]))
        == [Just "yes", Just "no"])
  , ("a box contains what stands in it, and boxes nest",
        ends (chart ["subgraph p", "subgraph q", "a", "end", "end"]) == [("p", "q", True), ("q", "a", True)])
  , ("the inner box keeps what the outer names too",
        [x | x@(_, "a", _) <- ends (chart ["subgraph p", "a", "subgraph q", "a", "end", "end"])] == [("q", "a", True)])
  , ("set notation contains, in both directions",
        ends (chart ["a -->|∈| s", "s -->|∋| b"]) == [("s", "a", True), ("s", "b", True)])
  , ("said by two methods, it is one", ends (chart ["subgraph s", "a", "end", "a -->|∈| s"]) == [("s", "a", True)])
  , ("one container each, with a note", let r = chart ["subgraph s", "a", "end", "a -->|∈| t"]
        in ends r == [("s", "a", True)] && either (const False) (any ((== 5) . problemLine) . fst) r)
  , ("a container's container is one by it: said so, and no other",
        map (T.isInfixOf "by q" . problemText) (either (const []) fst (chart ["subgraph p", "subgraph q", "a", "end", "end", "a -->|∈| p"])) == [True])
  , ("no container in itself", ends (chart ["a -->|∈| b", "b -->|∈| a"]) == [("b", "a", True)])
  , ("small print is a note", either (const []) (map (\o -> (objLabel o, objNote o)) . diaObjects . snd)
        (chart ["a[\"f/2<br><small>gives #lt;id#gt;</small>\"]"]) == [(Just "f/2", Just "gives <id>")])
  , ("the source's order", either (const []) (map objId . diaObjects . snd) (chart ["z --> m", "subgraph b", "a", "end"])
        == ["z", "m", "b", "a"])
  , ("every line not understood is named",
        either (map problemLine) (const []) (chart ["a --> b", "a ->> b", "c[open", "a -->", "end"]) == [3, 4, 5, 6])
  , ("a box must close", either (map problemLine) (const []) (chart ["subgraph s", "a"]) == [2])
  , ("another kind of diagram is refused", either (map problemLine) (const []) (readMermaid "m" "sequenceDiagram") == [1])
  , ("an id only in an arrow is noted", either (const []) (map problemLine . fst) (chart ["a[A]", "b", "a --> b", "a --> bb"]) == [5])
  ]

-- Every line but the first is an arrow; a point goes from itself to itself.
listChecks :: [(String, Bool)]
listChecks =
  [ ("the list", either (const "") (encodeList "mermaid" "/a.mmd" . snd) (chart ["f1[F] -->|go| b", "subgraph s", "b", "end", "b --> b"])
        == BL.unlines
             [ "{\"map\":\"m\",\"source\":\"/a.mmd\",\"format\":\"mermaid\"}"
             , "{\"id\":\"f1\",\"from\":\"f1\",\"to\":\"f1\",\"label\":\"F\",\"shape\":\"square\",\"line\":2}"
             , "{\"id\":\"b\",\"from\":\"b\",\"to\":\"b\",\"line\":2}"
             , "{\"id\":\"s\",\"from\":\"s\",\"to\":\"s\",\"label\":\"s\",\"box\":true,\"line\":3}"
             , "{\"id\":\"f2\",\"from\":\"f1\",\"to\":\"b\",\"label\":\"go\",\"line\":2}"
             , "{\"id\":\"f3\",\"from\":\"b\",\"to\":\"b\",\"line\":6}"
             , "{\"id\":\"f4\",\"from\":\"s\",\"to\":\"b\",\"kind\":\"contain\",\"line\":4}"
             ])
  ]

sourceChecks :: [(String, Bool)]
sourceChecks =
  [ ("a line break in a label, either way", either (const []) (map objLabel . diaObjects . snd) (chart ["a[one\\ntwo<br>three]"])
        == [Just "one two three"])
  , ("each block of a Markdown file, by its own name", either (const []) (map madeName) (md two) == ["d-1", "d-2"])
  , ("a line keeps its number in the file", either (map problemLine) (const []) (md (two <> "```mermaid\nflowchart LR\na ->> b\n```\n")) == [12])
  , ("one block has the file's name", either (const []) (map madeName) (md "x\n```mermaid\ngraph TD\na\n```\n") == ["d"])
  , ("a file without one is refused", either length (const 0) (md "# no\n") == 1)
  , ("icons", icons "/i" "i" [("x", "/i/x.svg", "<svg/>")]
        == "{\"icons\":\"i\",\"source\":\"/i\"}\n{\"icon\":\"x\",\"path\":\"/i/x.svg\",\"svg\":\"<svg/>\"}\n")
  ]
  where
    md  = fromText True "/d.md" "d"
    two = "```mermaid\nflowchart LR\na --> b\n```\ntext\n```mermaid\nflowchart LR\nc\n```\n"

main :: IO ()
main = case [name | (name, False) <- stageChecks ++ listChecks ++ sourceChecks] of
  []  -> putStrLn "ok"
  bad -> putStrLn ("failed: " <> show bad) >> exitFailure
