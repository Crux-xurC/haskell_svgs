# Scope

What these tools do, and what they do not do and will not. They compute and give JSON; they are parts for other programs and for a terminal.

## For all of them

| Outside | What happens |
|---|---|
| Drawing and windows | None of it is here. JSON → SVG is planned, not promised |
| Anything but Linux x86_64 with Nix | Not tried |
| A stable form of the JSON | Early (0.1): a column may still be added or renamed |
| Pictures | None come with this repository |

# `abstract-nonsense`

It turns a file into JSON lines and says where they are; nothing more.

## Inside the scope

| Promise | Why |
|---|---|
| A mermaid **flowchart** (`flowchart` / `graph`) becomes a list: one row for each object and arrow, with `id`, `from`, `to`; an object goes from itself to itself. Labels, notes, shapes, boxes (`subgraph`), line kinds and containment (`kind`: `contain`) are kept as further columns | `id`, `from`, `to` alone are a plain graph; what else the diagram said is not lost |
| A Markdown file gives one JSON for each of its `mermaid` blocks | That is where most diagrams are |
| An `.svg`, or a folder's own `.svg` files, become a list of icons: name, path and the file's text, unchanged | The reader decides what a picture is good for |
| **stdout has only the paths** of the files made, one a line; notes and errors go to stderr; the exit code is 1 if a source, or a file in a folder, could not be taken | It is called by other programs |
| A line that is not understood is named with its number, and **nothing is made of that file** | Nothing is lost in silence |
| The source is only read. The same source is written to the same file again; another source of that name gets a number | A file made from something else is not overwritten |

## Outside the scope

| What | What happens |
|---|---|
| Other mermaid diagrams (`sequenceDiagram`, `classDiagram`, `stateDiagram`, `gantt` …) and other languages (PlantUML, Graphviz) | Refused: "not a flowchart" |
| Looks: `classDef`, `class`, `style`, `linkStyle`, `click`, `direction`, and the chart's own direction | Passed over without a word |
| Places, sizes, drawing | None is in the JSON; that is for whoever reads it |
| Writing mermaid or SVG back | Not done |
| Whether an `.svg` can be drawn, or is safe to draw | Not checked, only that it is text with an `<svg` in it. The reader must treat it as a stranger's file |
| Folders within a folder of icons | Not entered |
| Rights in what is converted | They stay with their owners. The JSON holds the whole text of the pictures and the **path of the source**: look before giving it to anyone |
| Clashes of names between two sets of icons | Each set has a JSON of its own; the reader settles them |

# `activity`

| | |
|---|---|
| Promised | What a person wrote in a draft is there when it is made again: a line that says what the map says stays to the byte. A line that is not understood, and nothing is made |
| Not done | `activity.json` itself, and whether tezcatl understands what is written. An id tezcatl has no name for (it takes a letter or `_` first, then letters, digits, `_ . : -`) is drafted all the same |

# `cell`

| | |
|---|---|
| Promised | A point is in exactly one cell, borders to the right and below; `cell.at` of that cell and `cell.of` of its top left agree. A failure is an answer, not the tool's end |
| Not done | Grids other than of equal rectangles (honeycomb, rings); turning or scaling; reading anything of an SVG but `data-tzp-grid` |

# `fire`

| | |
|---|---|
| Promised | Only the named columns of the one row are written; every other line stays as it is, to the byte. `id` is never written. An id that is there twice, or a line that is not JSON, and nothing is written |
| Not done | Judging an answer: that is the calculation's, a program of yours. Locks: the table is read again just before a write, but two at once are not kept apart. More than one step back over somebody else's change |
| Runs programs | `--list` and `--calc` are run as you, as they are given |

# `flow`

| | |
|---|---|
| Promised | What [back.md](back.md) lists under "What holds". It writes to no file: the table comes out on stdout, and lines that are not changed stay to the byte |
| Not done | A good layout: arrows may cross, long ones may pass over points, and points given one lane by hand lie on each other. A large loop is one rank, so it is one long row. Boxes are not kept apart |
| Many questions | Where the flow has other distances than the map, nearly every arrow is bent and each point is a piece. Then `flow back` with one number for the whole is the answer |

# `recipe`

| | |
|---|---|
| Promised | What is saved and laid over it again is the same, on the trunk and on branches of branches; what has no id or no place in the tree is refused |
| Not done | Joining two branches; what was there before the last save; two edits of one cell, on the trunk and on a branch, are not said: the branch's holds |

# `undirect`

| | |
|---|---|
| Promised | The points marked `derived` are taken out, and each path through them is one arrow again, by the id of its point; a map without such points stays as it is |
| Not done | Any other column of an arrow, and places: the caller has them and puts them back by `id`. It is for stores from before 2026-12 only, and gets nothing new |
