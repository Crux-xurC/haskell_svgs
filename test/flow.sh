#!/usr/bin/env bash
# flow and fire together, answered from a pipe: test/flow.sh PATH-OF-FLOW PATH-OF-FIRE
L=$1; F=$2; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT; bad=0; T=$D/t.jsonl
ok() { if eval "$2"; then echo "ok   $1"; else echo "FAIL $1"; cat "$D"/*; bad=1; fi; }
row() { grep -qxF -- "$1" "$2"; }
cat >"$T" <<'J'
{"id":"a","from":"a","to":"a",  "at":[4,4]}
{"id":"b","from":"b","to":"b","at":[4,5]}
{"id":"漢","from":"漢","to":"漢","at":[9,9]}
{"id":"f1","from":"a","to":"b"}
{"id":"f2","from":"b","to":"漢"}
J
cp "$T" "$D/was"
"$L" flow.off >"$D/out" 2>&1; ok "not understood: said, exit 2" '[ $? = 2 ]'
"$L" --once flow.off "{\"table\":\"$T\"}" >"$D/out"; ok "a and b are off together, one arrow is bent" 'grep -q "\"arrows\":\[\"f2\"\]" "$D/out" && grep -q "\"with\":\[\"a\",\"b\"\]" "$D/out"'
"$L" back answers "$T" >"$D/out" 2>&1; ok "not answered: said, exit 1" '[ $? = 1 ] && grep -q "not answered: a 漢" "$D/out"'
"$L" back map "$T" >"$D/out"; ok "back to the map: to the byte" 'cmp -s "$T" "$D/out"'
printf 'x\nk\ns\n' | "$F" --list "$L flow.todo" --calc "$L flow.answer" --write back "$T" >"$D/said" 2>&1
ok "fire asks twice, once for each piece" '[ $? = 0 ] && grep -q "2 left" "$D/said" && grep -q "not taken: k or s" "$D/said" && grep -q "0 left" "$D/said"'
"$L" back answers "$T" >"$D/out"; ok "a and b stay, 漢 is taken from the flow, the answers are gone" 'row "{\"id\":\"漢\",\"from\":\"漢\",\"to\":\"漢\",\"at\":[0,2]}" "$D/out" && row "{\"id\":\"b\",\"from\":\"b\",\"to\":\"b\",\"at\":[4,5]}" "$D/out" && ! grep -q back "$D/out"'
"$L" --towards right --step 2 show "$D/was" >"$D/out"; ok "towards the right" 'grep -q "\"id\":\"漢\".*\"at_\":\[4,0\]" "$D/out"'
printf '{"id":1,"verb":"flow.move","params":{"table":"%s","id":"b","at":[2.5,8]}}\n' "$T" | "$L" >"$D/out"; ok "served to the bus: a move is a lane" 'grep -q "\"lane\":2.5" "$D/out"'
LC_ALL=C "$L" --once flow.move "{\"table\":\"$T\",\"id\":\"漢\",\"at\":[3,0]}" >"$D/out" 2>&1; ok "an id of any language, in any locale" 'grep -qx "{\"lane\":3}" "$D/out"'
"$L" --once flow.move "{\"table\":\"$T\",\"id\":\"無\",\"at\":[3,0]}" >"$D/out" 2>&1; ok "no such point: said" '[ $? = 1 ] && grep -q "no point 無" "$D/out"'
exit $bad
