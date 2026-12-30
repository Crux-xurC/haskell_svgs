# activity: a draft for a picture that moves

tezcatl's `activity_map` moves an SVG by the rules of an `activity.json`: when an address comes, effects on objects by their id. The SVG
is flagman's, whose objects have the map's ids. To write the rules one needs these ids, and what each is. So this makes a list of them, the
**arrows too**, with room for what happens. It is a draft to read and write by hand, not `activity.json`; nothing is drawn of it.

```json
{"id":"n1","name":"Order","when":"","effects":[]}
{"id":"f1","name":"sent","from":"n1","to":"n2","when":"","effects":[]}
```

- `name` is there if the map has one (`name`, else `label`); `from` and `to` are an arrow's.
- `when` and `effects` are for you, in the words of `activity.json`: `"when":"running:shop/send"`, `"effects":[{"type":"stroke","value":"#0cf"}]`.
  Where an effect has no `target`, the line's object is meant. For something else to happen to it at another time, copy the line.
- Other columns are yours.

**Made again**, after the map has changed: lines you wrote in are kept, `name`, `from` and `to` are as the map has them now, new objects come at the
end. A line nobody wrote in goes with its object; one you did stays, and is named in `gone`. With `names` (what flagman's `sort` gave other
numbers) the lines get the new ids, and so do `target` and `path` in the effects (`f1.line`).

```sh
activity --once activity.draft '{"text":"{\"id\":\"n1\",\"name\":\"Order\"}\n"}'
#  {"gone":[],"lines":1,"new":1,"text":"{\"id\":\"n1\",\"name\":\"Order\",\"when\":\"\",\"effects\":[]}\n","written":0}
activity        # resident, as the other tools (`Tzp.Tool`)
```

`text` has the map's lines, `had` those of the draft there is. It writes to no file: that is its caller's (in flagman, the command `activity`).
