# `steps`: what was done, as a tree

A map is edited step by step, and somebody goes back and tries another way. `steps` keeps the tree of it (as Emacs' undo-tree, or tezcatl's juncture):
given the tree so far and what was done now, it answers with the tree that has it. The tree is itself a map, JSON lines with `id`, `from`, `to`, so it is drawn
and put in a table like any other.

It keeps nothing and reads no file: the contents of each state are its caller's to keep, under the point's id. flagman's hub is one
([bus.md](https://github.com/Crux-xurC/flagman/blob/main/docs/bus.md)).

```json
{"id":"j3","from":"j3","to":"j3","verb":"color","ids":["n5"],"view":"color","time":1798587792847,"times":1,"here":true,"what_":"color n5","go_":"go j3","at_":[1,2]}
{"id":"e3","from":"j1","to":"j3","verb":"color"}
```

| Column of a point | |
|---|---|
| `verb`, `ids`, `view`, `time` | what was done, to which rows, in which view, when (ms); as they were said |
| `times` | how often it was done on end: the same rows moved again are one step, not many |
| `here` | on one point: the state the map is in |
| `name`, `go` | a person's: what to call it, and what its row puts in the command line instead of `go_` |
| `what_`, `go_`, `at_` | computed: its name or what was done; `go` and its id; its place, as deep as it is steps from the start ([`flow`](back.md)), the first thing made of a point below it, each other branch across |

`steps --once VERB PARAMS`, or resident, a request a line, as `cell`:

| Verb | Takes | Gives |
|---|---|---|
| `steps.add` | `tree` (its rows; `[]` at first), `step` {`verb` `ids` `view` `time`}, `most` (200) | `tree`, `here`, `gone`: the points pushed out |
| `steps.go` | `tree`, `id` | `tree`, that point being `here` |
| `steps.write` | `tree`, `id`, `columns` {`name`, `go`}; an empty one is taken away | `tree` |

Past `most` points the oldest goes, and what was made of it hangs on what it was made of. The start, the point that is here and those with a name never go, so
there may be more. What is no tree is refused.
