#!/usr/bin/env python3
"""Deterministic inputs for the shootout: text, an access log (CSV), JSON
and a Brainfuck program. Usage: gen.py OUTDIR [SCALE]  (SCALE 1 = ~5 MB text)."""
import json, random, sys

out = sys.argv[1]
scale = float(sys.argv[2]) if len(sys.argv) > 2 else 1.0
r = random.Random(42)

# Text: Zipf-distributed words from a 5000-word vocabulary, with punctuation.
syll = ["ka", "lo", "mi", "ren", "tas", "vo", "qui", "an", "el", "dor", "fen", "su", "ith", "ow", "par"]
vocab = sorted({"".join(r.choice(syll) for _ in range(r.randint(1, 4))) for _ in range(6000)})[:5000]
weights = [1 / (i + 1) for i in range(len(vocab))]
words = r.choices(vocab, weights, k=int(800_000 * scale))
lines, line = [], []
for i, w in enumerate(words):
    if i % 97 == 0:
        w = w.capitalize()
    line.append(w + ("," if i % 13 == 0 else "") + ("." if i % 29 == 0 else ""))
    if len(line) >= r.randint(6, 16):
        lines.append(" ".join(line)); line = []
if i % 500 == 0:
    pass
lines.append(" ".join(line))
open(f"{out}/text.txt", "w").write("\n".join(lines) + "\n")

# Access log.
paths = ["/", "/login", "/api/users", "/api/orders", "/static/app.js", "/search", "/api/items/42"]
methods = ["GET"] * 8 + ["POST", "PUT", "DELETE"]
with open(f"{out}/access.csv", "w") as f:
    f.write("timestamp,user,method,path,status,bytes,ms\n")
    t = 1700000000
    for i in range(int(300_000 * scale)):
        t += r.randint(0, 3)
        st = r.choices([200, 201, 204, 301, 304, 400, 401, 404, 500, 502, 503],
                       [70, 5, 3, 2, 6, 3, 2, 5, 2, 1, 1])[0]
        f.write(f"{t},user{r.randint(1, 2000)},{r.choice(methods)},{r.choice(paths)},{st},{r.randint(0, 50000)},{int(r.expovariate(1 / 40)) + 1}\n")

# JSON: an array of records with nested objects and arrays.
def rec(i):
    return {"id": i, "name": r.choice(vocab), "active": r.random() < 0.5, "score": r.randint(-1000, 1000),
            "tags": [r.choice(vocab) for _ in range(r.randint(0, 5))],
            "address": {"city": r.choice(vocab).capitalize(), "zip": r.randint(10000, 99999), "geo": [r.randint(-90, 90), r.randint(-180, 180)]},
            "manager": None if r.random() < 0.7 else {"id": r.randint(1, i + 1), "note": "line\nbreak \"quoted\""}}
json.dump([rec(i) for i in range(int(40_000 * scale))], open(f"{out}/data.json", "w"), indent=2)

# Brainfuck: nested counting loops (about n^3 steps), then print two cells.
n = max(2, int(160 * scale ** (1 / 3)))
prog = "+" * n + "[>" + "+" * n + "[>" + "+" * n + "[>+>+<<-]<-]<-]>>>" + ".>." + "!"
open(f"{out}/prog.bf", "w").write(prog)
