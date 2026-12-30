# `flow`, and the way back to the map

A map is points and arrows (JSON lines, `id` `from` `to`; [flagman](https://github.com/Crux-xurC/flagman/blob/main/docs/ptopmap.md)). A **use** of it adds
columns. Forgetting a use drops its columns, and that says nothing of what its picture should mean for the map below. So each use
says that itself, by named functions: the way out and the way back.

## `flow`

| Column | From | |
|---|---|---|
| `lane` | a person | how far across the flow a point is; may be empty |
| `rank_` | the arrows | past everything that leads to it; the points of a loop share one (decided: it is an order to begin editing from, and nothing is added to say where a loop is cut) |
| `lane_` | `lane`, or else the point's number among its rank, as listed | |
| `at_` | `rank_`, `lane_` | `[across, down]` in cells; `--towards right` turns it, `--step N` puts the ranks further apart |

A box (what holds others, by an arrow of kind `contain`) has no place, and arrows to or from one count for nothing.
An arrow of kind `iso` joins two nodes that are one thing: they have one rank, and what follows either comes after both.

| The way back | When | What it writes |
|---|---|---|
| `flow.move` | a point is let go of somewhere in the flow | its `lane`: what is across. How far along it is, the arrows say |
| `flow back` | the map is to have the flow's places | `at`, and nothing else |

## Asking

How far a point is off (`at_` of the flow less its place in the map) is a value on each point. An arrow whose two ends are off alike has kept its
direction and its length. So points joined by such arrows make a **piece** that was moved as a whole, and there is one question for each piece
that is off, not one for each point. A map that was only shifted has one for each of its joined parts.

```sh
flow --once flow.off '{"table":"map.jsonl"}'      # the pieces, and the arrows that are bent
flow show map.jsonl                               # the table with the flow's columns, to stdout

flow back 0       map.jsonl > new.jsonl           # forget: the map as it was
flow back 1       map.jsonl > new.jsonl           # all of the flow's places
fire --list "flow flow.todo" --calc "flow flow.answer" --write back map.jsonl     # or piece by piece, each a number
flow back answers map.jsonl > new.jsonl           # as answered; refused while one is not
```

`fire` writes the answer in the column `back` of the piece's first point, with the piece as it was then. Is it another by now, it is asked again.
`flow back` takes the answers out. `--towards` and `--step` stand right after `flow`, and must be the same in all of these.

### 0 to 9

| | |
|---|---|
| `0`, or nothing typed | the default: the map's place is left. It is not to be defined anew |
| `1` | the flow's, as `--towards` and `--step` have it |
| `2` to `9` | what a person defines, and `1` too: other parameters of the flow. What is not named is as for `1` |

```json
{"2": {"say": "to the right", "towards": "right"},
 "3": {"step": 2}}
```

`--choices FILE` names it, right after `flow` as the others. An answer keeps the parameters, not the number: defining a number anew changes nothing that
was answered, and `flow back answers` does not need the file. Pieces taken with different parameters may come to lie on each other.

For a program that has the table at hand, each verb takes `text`, its lines, in place of `table`, a path.

## What holds

`test/Use.hs` tries it on 300 maps made at random.

1. Going back changes `at` (and takes `back` out), only where a point was off. `flow back 0` changes no place.
2. Gone back with the flow's places, the flow is the same picture as before, and nothing is off.
3. Twice is once.
4. Renaming the points and then showing is showing and then renaming. A point added at the end that nothing joins moves no other; one that is joined may.
5. A point moved in the flow takes the lane, keeps its rank, and moves no other.
6. Every point is in one piece, and the arrows bent are those between two.
7. All answered `0` is the map, all `1` the flow; else each piece goes as a whole.
8. All taken with other parameters is the flow with those.

As mathematics: adding empty columns is left adjoint to forgetting them, and two uses together are a pullback over the map. The way back is
neither: it is chosen, and 2 and 3 are the laws of a lens. The pieces are the parts on which the difference is constant (H⁰); an obstruction
round a loop (H¹) comes only with a use that gives lengths or angles to arrows, and there is none here.
