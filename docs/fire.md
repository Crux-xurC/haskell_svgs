# `fire`: a table settled row by row

A drawing that a person arranges ("this goes about here") is best settled in steps, not at once. `fire` is the part that asks. It knows
nothing of what the table is about.

## The table

JSON lines, a row for each object and each line of the drawing. Each step writes its own columns and leaves those of the others.

| Step | Column | Example |
|---|---|---|
| place | `at` (column, row, from 1) | `{"id":"db","at":[8,5]}` |
| connection | `from`, `to` | `{"id":"l1","from":"app","to":"db"}` |
| size | `size` | `"size":[4,2]` |

What can be computed is not written: a line's coordinates come from the places each time, so it follows an object that is moved.

## Three parts

| | Its part | Writes |
|---|---|---|
| the list | table → the rows still to settle, why, and what to ask | nothing |
| the calculation | table, row, answer → whether it will do, and the values | nothing |
| `fire` | asks a person about the first, hands the answer over, writes the values into that row; until the list is empty | the named columns only |

A new step is a new pair of list and calculation; `fire` stays as it is.

```sh
fire --list "PROGRAM VERB" --calc "PROGRAM VERB" --write COLUMN[,COLUMN] TABLE.jsonl
```

Besides an answer: `:s` later (for this run), `:b` take back the last one written, `:q` leave. A line that does not begin with `:`, an empty one too,
goes to the calculation as it is.

## What the two programs take and give

Both are called as `PROGRAM --once VERB PARAMS-JSON` and answer in JSON on stdout. A failure ends with another code than 0, its reason on stderr.

| | PARAMS | Answer |
|---|---|---|
| list | `{"table": path}` | `[{"id": …, "say": why, "ask": what}]` (`say` and `ask` may be left out) |
| calculation | `{"table": path, "id": …, "answer": the line typed}` | `{"ok": true, "value": {column: value}, "say": …}`, or `{"ok": false, "say": why}`. A column whose value is `null` is taken away |

What `fire` does:

- it asks for the list anew after each row written, as one row may unsettle another;
- it reads the table again just before it writes, and changes that row only;
- it writes to no column that `--write` does not name, not to `id`, not to an id that is missing or there twice, and not in a table with a line that is not JSON;
- `:b` takes nothing back if somebody changed the column since.

What the maker of a pair keeps to: **the list and the calculation judge alike**. If the list names a row again that the calculation took, it never ends.

`test/fire_pair.py` is the smallest pair.
