#!/usr/bin/env bash
# fire itself, answered from a pipe: test/fire.sh PATH-OF-FIRE
F=$1; H=$(cd "$(dirname "$0")" && pwd); D=$(mktemp -d); trap 'rm -rf "$D"' EXIT; bad=0
ask() { local answers=$1; shift; printf "$answers" | "$F" --list "python3 $H/fire_pair.py pair.todo" --calc "python3 $H/fire_pair.py pair.try" --write n "$@" >"$D/out" 2>&1; }
new() { printf '{"scene": 1}\n{"id":"a"}\n{"id":"漢",  "z":1}\n{"id":"c","n":7}\n' >"$D/t.jsonl"; }
ok() { if eval "$2"; then echo "ok   $1"; else echo "FAIL $1"; cat "$D/out" "$D/t.jsonl"; bad=1; fi; }
row() { grep -qxF -- "$1" "$D/t.jsonl"; }
new; ask '1\n2\n' "$D/t.jsonl"; ok "every row asked, then the end" '[ $? = 0 ] && row "{\"id\":\"a\",\"n\":1}" && row "{\"id\":\"漢\",\"z\":1,\"n\":2}" && row "{\"scene\": 1}" && grep -q "0 left" "$D/out"'
new; ask 'x\nbad\ndie\n3\n:q\n' "$D/t.jsonl"; ok "not taken, a column not its own, a failure: asked again, nothing written" 'grep -q "整数ではない: x" "$D/out" && grep -q "does not name" "$D/out" && grep -q "it broke" "$D/out" && row "{\"id\":\"a\",\"n\":3}" && row "{\"id\":\"漢\",  \"z\":1}"'
new; ask ':s\n5\n' "$D/t.jsonl"; ok "later: the next one, and said at the end" 'row "{\"id\":\"a\"}" && row "{\"id\":\"漢\",\"z\":1,\"n\":5}" && grep -q "put off: a" "$D/out"'
new; ask '1\n:b\n9\n:q\n' "$D/t.jsonl"; ok "taken back, and asked first" 'row "{\"id\":\"a\",\"n\":9}"'
new; ln -s t.jsonl "$D/l.jsonl"; ask '1\n' "$D/l.jsonl"; ok "a link stays a link" '[ -L "$D/l.jsonl" ] && row "{\"id\":\"a\",\"n\":1}"'
"$F" --list "/no/such x" --calc "/no/such x" --write n "$D/t.jsonl" >"$D/out" 2>&1; ok "no such program: said, exit 1" '[ $? = 1 ] && grep -q "the list: .*no/such" "$D/out"'
"$F" --list "a b" --calc "a b" --write id "$D/t.jsonl" >"$D/out" 2>&1; ok "id is never written" 'grep -q "not id" "$D/out"'
ok "nothing left beside the table" '[ ! -e "$D/t.jsonl.fire" ]'
exit $bad
