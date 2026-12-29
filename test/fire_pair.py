#!/usr/bin/env python3
"""The smallest pair for fire's test: pair.todo, the rows without "n"; pair.try, an answer that is a whole number."""
import json, sys
_, once, verb, params = sys.argv
p = json.loads(params)
rows = [json.loads(l) for l in open(p["table"], encoding="utf-8") if l.strip()]
if verb == "pair.todo":
    print(json.dumps([{"id": r["id"], "say": "n が無い", "ask": "整数"} for r in rows if "id" in r and "n" not in r]))
elif verb == "pair.try":
    a = p["answer"]
    if a == "bad":
        print(json.dumps({"ok": True, "value": {"other": 1}}))
    elif a == "die":
        sys.exit("it broke")
    else:
        print(json.dumps({"ok": True, "value": {"n": int(a)}, "say": "よし"} if a.isdigit() else {"ok": False, "say": "整数ではない: " + a}))
