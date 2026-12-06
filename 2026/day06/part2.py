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

def comp_dst(v):
    dst = {v: 0}
    bfs_q = deque()
    bfs_q.append(v)
    while len(bfs_q) > 0:
        w = bfs_q.popleft()
        for wn in adj[w]:
            if wn not in dst:
                dst[wn] = dst[w]+1
                bfs_q.append(wn)
    return dst

corners_dst = {}
for c in corners:
    corners_dst[c] = comp_dst(c)
c = corners[0]
adjs = []
opp_c = None
for c2 in corners[1:]:
    if corners_dst[c][c2] == side-1:
        adjs.append(c2)
    else:
        opp_c = c2

def orient(v):
    perp_side0 = (corners_dst[c][v] + corners_dst[adjs[0]][v]) // 2
    away_from_c = corners_dst[c][v]-perp_side0
    return (away_from_c, perp_side0)

def subv(v1, v2):
    return (v1[0]-v2[0], v1[1]-v2[1])

orients = [orient(i) for i in range(1, 4)]
locs = [(47, 30), (29, 59), (56, 35)]

coeffs1 = subv(orients[0], orients[1])
consts1 = subv(locs[0], locs[1])
coeffs2 = subv(orients[1], orients[2])
consts2 = subv(locs[1], locs[2])

det = coeffs2[1]*coeffs1[0]-coeffs2[0]*coeffs1[1]
inv_mat = [
    [coeffs2[1]/det, -coeffs1[1]/det],
    [-coeffs2[0]/det, coeffs1[0]/det]
]

def matmul(mat, v):
    newv = [0 for _ in range(len(mat))]
    for i in range(len(mat)):
        for j in range(len(mat[i])):
            newv[i] += mat[i][j] * v[j]
    return newv

xs = matmul(inv_mat, [consts1[0], consts2[0]])
ys = matmul(inv_mat, [consts1[1], consts2[1]])
away_v = [xs[0], ys[0]]
perp_v = [xs[1], ys[1]]

def addv(v1, v2):
    return (v1[0]+v2[0], v1[1]+v2[1])
def scalev(sc, v):
    return (sc*v[0], sc*v[1])

any_v = 0 # Can be 0, 1, 2
c_loc = subv(locs[any_v], addv(scalev(orients[any_v][0], away_v), scalev(orients[any_v][1], perp_v)))

o2026 = orient(2026)
print(addv(c_loc, addv(scalev(o2026[0], away_v), scalev(o2026[1], perp_v))))
