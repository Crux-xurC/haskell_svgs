# haskell_svgs

Small command-line tools for drawing, in Haskell. Each takes something in, computes, and gives JSON (or a path to it) back; what is
drawn from it is another program's. Not a collection of pictures.

| Command | What it does | For |
|---|---|---|
| `abstract-nonsense` | mermaid flowcharts (also in Markdown) and SVG icons → JSON lines; prints the paths of the files it made | [flagman](https://github.com/Crux-xurC/flagman) |
| `activity` | a map → a draft to write tezcatl's `activity.json` from: a line for each point and arrow, kept when it is made again ([docs/activity.md](docs/activity.md)) | flagman |
| `cell` | a point of an SVG → its column and row in a grid, and back | [tezcatlipoca](https://github.com/Crux-xurC/tezcatlipoca)'s bus |
| `fire` | asks a person about the rows of a table that are not settled, one by one, and writes each answer ([docs/fire.md](docs/fire.md)) | a terminal |
| `flow` | a map's points along its arrows; and going back to the map, asking only where the two differ ([docs/back.md](docs/back.md)) | flagman, a terminal |
| `recipe` | what was made of a map, use by use and branch by branch, and how far each is ([docs/recipe.md](docs/recipe.md)) | flagman |
| `undirect` | a map of an early flagman, with points made for its arrows → the map without them ([docs/undirect.md](docs/undirect.md)) | flagman |

What they do not do: [docs/scope.md](docs/scope.md). From JSON back to an SVG is planned, not there yet.

## Install

Needs [Nix](https://nixos.org) with flakes, on Linux x86_64.

```sh
nix profile add github:Crux-xurC/haskell_svgs        # all seven
nix shell github:Crux-xurC/haskell_svgs              # to try them first
```

## `abstract-nonsense`

```sh
abstract-nonsense diagram.mmd                   # ~/.local/share/abstract_nonsense/diagram.jsonl
abstract-nonsense --out DIR notes.md icons/     # a JSON for each mermaid block, and one for the folder's icons
```

```json
{"map":"orders","source":"/…/orders.mmd","format":"mermaid"}
{"id":"acc","from":"acc","to":"acc","label":"Account","shape":"square","line":3}
{"id":"f1","from":"acc","to":"place","line":3}
{"id":"f3","from":"svc","to":"ord","kind":"contain","line":6}
```
```json
{"icons":"lucide","source":"/…/lucide"}
{"icon":"database","path":"/…/lucide/database.svg","svg":"<svg …"}
```

The first line says what the file is and what it was made from. An object is a row from itself to itself; `kind` is `contain` on an arrow to what a box holds, and
`line` is the source's.

## `cell`

A grid of cells w × h from an origin (`ox`, `oy`); the first cell is column 1, row 1. `grid=PATH` in place of `w` and `h` reads them from an SVG
that has `data-tzp-grid="W H"`.

```sh
cell --once cell.of '{"x":17,"y":33,"w":8,"h":16}'      # {"col":3,"row":3}
cell --once cell.at '{"col":3,"row":3,"w":8,"h":16}'    # its top left (x, y) and middle (cx, cy)
cell                                                     # resident: a request a line on stdin, an answer a line on stdout
```

Resident, a request is `{"id": 1, "verb": "cell.of", "params": {…}}` and its answer `{"id": 1, "ok": true, "value": …}`, or `"ok": false` with an `error`.
For tezcatlipoca, copy `tools/cell.json` to `~/.config/tezcatlipoca/tools/`. A new tool of this kind is a module with `verbs :: [Verb]` (`Tzp.Tool`)
and an executable whose `main = run verbs`.

## Working on it

```sh
nix develop -c cabal test              # they also run in `nix build`
nix build && test/fire.sh result/bin/fire      # fire itself, answered from a pipe (needs python3)
test/flow.sh result/bin/flow result/bin/fire   # flow and fire together
```

MIT.
