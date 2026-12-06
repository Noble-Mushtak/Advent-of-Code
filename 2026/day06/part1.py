from collections import defaultdict, deque
import sys
import math

adj = defaultdict(set)
for line in sys.stdin:
    if line.strip() == "": continue
    v, vs = line.strip().split("-")
    for w in vs.split(","):
        adj[int(v)].add(int(w))
        adj[int(w)].add(int(v))

side = math.isqrt(len(adj))
assert side % 2 == 1

corners = []
for v, vs in adj.items():
    if len(vs) == 2:
        corners.append(v)

def find_all_with_dst(v, needed_dst):
    dst = {v: 0}
    bfs_q = deque()
    bfs_q.append(v)
    ans = set()
    while len(bfs_q) > 0:
        w = bfs_q.popleft()
        for wn in adj[w]:
            if wn not in dst:
                dst[wn] = dst[w]+1
                if dst[wn] == needed_dst:
                    ans.add(wn)
                else:
                    assert dst[wn] < needed_dst
                    bfs_q.append(wn)
    return ans
    
s = find_all_with_dst(corners[0], side-1)
for c in corners[1:]:
    s = s & find_all_with_dst(c, side-1)
print(s)
