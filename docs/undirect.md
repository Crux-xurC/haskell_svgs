# undirect: a map without the points `direct` made

An early flagman wrote its use `direct` into the map: an arrow `f1 : A → B` became a node `f1` with `A → f1` and `f1 → B`, and arrows
that meet got a node `B_merge` before `B`. Those nodes are marked `derived`. Now `direct` is a view and makes no rows; this takes a former
store back. flagman's hub calls it when it finds one, and keeps the former files.

```sh
undirect --once undirect.map '{"path":"map.json"}'
undirect --once undirect.map '{"nodes":[{"id":"a"},{"id":"b"},{"id":"f1","derived":true}],"arcs":[["a","f1"],["f1","b"]]}'
#  {"arcs":[{"from":"a","id":"f1","to":"b"}],"map":"","nodes":[{"color":"grey","id":"a"},{"color":"grey","id":"b"}]}
undirect        # resident, as the other tools (`Tzp.Tool`)
```

- A node has `id`, and may have `label`, `color`, `within` (its container) and `derived`; an arrow is `{"id", "from", "to"}` or `["from", "to"]`.
- A bare arc from a container to what it holds is dropped: `within` says the same.
- With `path`, the map is read from that file: a large one is too long for a command line.
