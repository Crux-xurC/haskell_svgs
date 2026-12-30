# `recipe`: what was made of a map

A plain map is only rows with `id`, `from`, `to`. What is drawn is made of it by uses (places, names, icons), each adding columns. `recipe` keeps **only what each adds**, and of a branch
only how it differs from what it was made of. Laid over one another they give the map again. It says, too, how far each use is.

It reads and writes no file: the rows are its caller's to keep. flagman's hub is one
([bus.md](https://github.com/Crux-xurC/flagman/blob/main/docs/bus.md)).

```json
{"id":"plain","rows":[{"id":"n1","from":"n1","to":"n1"}],"sorted":[]}
{"id":"map","adds":{"n1":{"at":[3,2]}},"seen":[],"with":{"cell":[56,64]}}
{"id":"icon","adds":{"n1":{"icon":"database"}},"seen":["n2"]}
{"id":"other","branch":"","use":"icon","adds":{"n1":{"at":[5,2]},"n4":{"icon":null}},"gone":["n7"]}
```

| Key | |
|---|---|
| `adds` | by the row's id, the columns that a use or a branch gives; in a branch `null` takes one away, and a row with `from` and `to` is a new one |
| `seen` | the points that were looked at in this use and left empty: they are settled |
| `gone` | the rows that a branch has not |
| `branch`, `use` | of a branch: what it was made of (`""`: the trunk) and the view it is seen in |
| `with`, `sorted` | the map's own settings, and what it was renamed; a branch has them where they differ |
| `path`, `open`, `stamp` | the caller's: a file written of it, the command that uses it, and what the file was |

`recipe --once VERB PARAMS`, or resident, a request a line, as `cell`. `uses` is a list as flagman's `uses.json`: `name`, `on`, `columns`, and `counts`, the column that settles a point.
A `state` is the map as it is worked on: `rows`, `seen` by use, `with`, `sorted`.

| Verb | Takes | Gives |
|---|---|---|
| `recipe.over` | `uses`, `recipe`, `id` | `state` there; `null` if the trunk was never saved |
| `recipe.keep` | the same, `state`; for a new branch `of` and `use`; `names` {former: new} of rows renamed since | `recipe` with it |
| `recipe.tree` | `uses`, `recipe`, `state`, `here`, `view`, `lacks` {use: why}, `files` {id: `gone`, `changed`}, `look` | `tree`, and `unsaved`: does the state differ from what was saved? |

Saving the trunk puts each column in the row of its use, one of no use in `map`; a branch has the change too, but for its own.

The tree is a map like another, computed and never read back: `what_` (`icon 8/11`, with ` *` if it is not saved), `state_` (`none`, `some`, `done`), `left_`, `can_` and `why_`, `go_`, `open_`, `here`,
and `at_`, as deep as it is steps from the plain map ([`flow`](back.md)). `look` is a list of `{"match": {column: value}, "set": {"color", "icon"}}`; the first that fits gives each.
