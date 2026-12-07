from collections import defaultdict, deque
import sys
from fractions import Fraction

known = {}
formulas = {}
postreqs = defaultdict(set)

for line in sys.stdin:
    if line.strip() == "": continue
    if "is at" in line:
        v, locs = line.strip().split(" is at ")
        locs = locs.split(",")
        known[v] = (int(locs[0]), int(locs[1]))
    elif "is between" in line:
        v, rst = line.strip().split(" is between ")
        w1, w2 = rst.split(" and ")
        formulas[v] = ("and", w1, w2)
        postreqs[w1].add(v)
        postreqs[w2].add(v)
    else:
        v, rst = line.strip().split(" is ")
        locs, w = rst.split(" from ")
        locs = locs.split(",")
        formulas[v] = ("add", w, (int(locs[0]), int(locs[1])))
        postreqs[w].add(v)

def addv(v1, v2):
    return (v1[0]+v2[0], v1[1]+v2[1])
        
bfs_q = deque()
for v in known: bfs_q.append(v)
while len(bfs_q) > 0:
    v = bfs_q[0]
    if v == "SHOVEL":
        print(known[v])
        break
    bfs_q.popleft()
    for w in postreqs[v]:
        if formulas[w][0] == "add":
            known[w] = addv(known[v], formulas[w][2])
            bfs_q.append(w)
        else:
            assert formulas[w][0] == "and"
            if formulas[w][1] in known and formulas[w][2] in known:
                comb = addv(known[formulas[w][1]], known[formulas[w][2]])
                comb = (Fraction(comb[0], 2), Fraction(comb[1], 2))
                known[w] = comb
                bfs_q.append(w)
