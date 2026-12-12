from collections import deque, defaultdict
import heapq
import sys

room_st = 0
lines = []

cur_room_name = None
recursives = {}
manuals = {}
def finish_st():
    global cur_room_name
    if room_st == 0:
        cur_room_name = lines[0][-3]
        return
    if room_st == 1:
        recursives[cur_room_name] = lines
        return
    assert room_st == 2
    manuals[cur_room_name] = lines

for line in sys.stdin:
    if line.strip() == "" and len(lines) > 0:
        finish_st()
        lines = []
        room_st = (room_st+1) % 3
    elif line.strip() != "":
        lines.append(line.strip())
finish_st()

room_size = None
ALL_DIRS = [(0, -1), (0, 1), (1, 0), (-1, 0)]
def to_dir(level, st):
    if st[0] == 0: return (-1, 0)
    if st[1] == 0: return (0, -1)
    if st[0] == room_size**(level+1)-1: return (1, 0)
    if st[1] == room_size**(level+1)-1: return (0, 1)

def bfs(room, pt):
    dst = defaultdict(lambda: float("inf"))
    dst[pt] = 0
    bfs_q = deque()
    bfs_q.append(pt)
    while len(bfs_q) > 0:
        cx, cy = bfs_q[0]
        bfs_q.popleft()
        for dx, dy in ALL_DIRS:
            if cx+dx < 0 or cy+dy < 0 or cx+dx >= room_size or cy+dy >= room_size or dst[(cx+dx, cy+dy)] != float("inf") or room[cx+dx][cy+dy] == "#":
                continue
            dst[(cx+dx, cy+dy)] = dst[(cx, cy)]+1
            bfs_q.append((cx+dx, cy+dy))
    return dst

expansion_costs = [defaultdict(lambda: defaultdict(dict))]
for room_name, room in manuals.items():
    room_size = len(room)
    sts = [(0, room_size//2), (room_size//2, 0), (room_size-1, room_size//2), (room_size//2, room_size-1)]
    cur_costs = {}
    for pt in sts:
        dst = bfs(room, pt)
        for pt2 in sts:
            if pt != pt2 and dst[pt2] < float("inf"):
                expansion_costs[0][room_name][pt][pt2] = dst[pt2]

"""
for room_name in manuals:
    for pt in sts:
        for pt2 in sts:
            if pt != pt2 and expansion_costs[(0, room_name, to_dir(pt), to_dir(pt2))] != float("inf"):
                print(room_name, to_dir(pt), to_dir(pt2), expansion_costs[(0, room_name, to_dir(pt), to_dir(pt2))])
"""

def flip_bound(level, bound):
    if bound[0] == 0: return (room_size**(level+1)-1, bound[1])
    if bound[1] == 0: return (bound[0], room_size**(level+1)-1)
    if bound[0] == room_size**(level+1)-1: return (0, bound[1])
    if bound[1] == room_size**(level+1)-1: return (bound[0], 0)

def dijk(level, room, st):
    dst = defaultdict(lambda: defaultdict(lambda: float("inf")))
    dst[st[0]][st[1]] = 0
    dijk_q = [(0, st)]
    while len(dijk_q) > 0:
        c, pr = heapq.heappop(dijk_q)
        if c > dst[pr[0]][pr[1]]:
            continue
        loc, bound = pr
        cx, cy = loc
        bx, by = bound
        dx, dy = to_dir(level-1, bound)
        new_st = ((cx+dx, cy+dy), flip_bound(level-1, bound))
        if not (cx+dx < 0 or cy+dy < 0 or cx+dx >= room_size or cy+dy >= room_size or dst[new_st[0]][new_st[1]] <= dst[loc][bound]+1 or room[cx+dx][cy+dy] == "#"):
            dst[new_st[0]][new_st[1]] = dst[loc][bound]+1
            heapq.heappush(dijk_q, (dst[new_st[0]][new_st[1]], new_st))

        for bound2, c in expansion_costs[level-1][room[cx][cy]][bound].items():
            new_dst = dst[loc][bound] + c
            if dst[loc][bound2] > new_dst:
                dst[loc][bound2] = new_dst
                heapq.heappush(dijk_q, (dst[loc][bound2], (loc, bound2)))
        
    return dst

levels = 9
def derive_loc(level, loc, bound):
    return (room_size**level*loc[0]+bound[0], room_size**level*loc[1]+bound[1])

boundaries = {
    (0, -1): [(i, 0) for i in range(room_size)],
    (-1, 0): [(0, i) for i in range(room_size)],
    (0, 1): [(i, room_size-1) for i in range(room_size)],
    (1, 0): [(room_size-1, i) for i in range(room_size)]
}

for i in range(1, levels+1):
    expansion_costs.append(defaultdict(lambda: defaultdict(dict)))
    for room_name, room in recursives.items():
        for dir in ALL_DIRS:
            for loc in boundaries[dir]:
                st_room_name = room[loc[0]][loc[1]]
                for bound in expansion_costs[i-1][st_room_name]:
                    if not to_dir(i-1, bound) == dir:
                        continue
                    
                    dst = dijk(i, room, (loc, bound))
                    for dir2 in ALL_DIRS:
                        if dir != dir2:
                            for loc2 in boundaries[dir2]:
                                for bound2, c in dst[loc2].items():
                                    if to_dir(i-1, bound2) != dir2 or c == float("inf"):
                                        continue
                                    expansion_costs[i][room_name][derive_loc(i, loc, bound)][derive_loc(i, loc2, bound2)] = c

ans = float("inf")
for loc, dct in expansion_costs[levels]["T"].items():
    if to_dir(levels, loc) == (0, -1):
        for loc2, c in dct.items():
            if to_dir(levels, loc2) == (0, 1):
                ans = min(ans, c)
print(ans)
