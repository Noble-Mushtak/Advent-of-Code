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
def to_dir(st):
    if st[0] == 0: return (-1, 0)
    if st[1] == 0: return (0, -1)
    if st[0] == room_size-1: return (1, 0)
    if st[1] == room_size-1: return (0, 1)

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

expansion_costs = defaultdict(lambda: float("inf"))
for room_name, room in manuals.items():
    room_size = len(room)
    sts = [(0, room_size//2), (room_size//2, 0), (room_size-1, room_size//2), (room_size//2, room_size-1)]
    cur_costs = {}
    for pt in sts:
        dst = bfs(room, pt)
        for pt2 in sts:
            if pt != pt2:
                expansion_costs[(0, room_name, to_dir(pt), to_dir(pt2))] = dst[pt2]

"""
for room_name in manuals:
    for pt in sts:
        for pt2 in sts:
            if pt != pt2 and expansion_costs[(0, room_name, to_dir(pt), to_dir(pt2))] != float("inf"):
                print(room_name, to_dir(pt), to_dir(pt2), expansion_costs[(0, room_name, to_dir(pt), to_dir(pt2))])
"""

boundaries = {
    (0, -1): [(i, 0) for i in range(room_size)],
    (-1, 0): [(0, i) for i in range(room_size)],
    (0, 1): [(i, room_size-1) for i in range(room_size)],
    (1, 0): [(room_size-1, i) for i in range(room_size)]
}

def flip_dir(dir):
    return (-dir[0], -dir[1])

def dijk(level, room, st):
    dst = defaultdict(lambda: float("inf"))
    dst[st] = 0
    dijk_q = [(0, st)]
    while len(dijk_q) > 0:
        c, pr = heapq.heappop(dijk_q)
        if c > dst[pr]:
            continue
        loc, dir = pr
        cx, cy = loc
        dx, dy = dir
        new_st = ((cx+dx, cy+dy), flip_dir(dir))
        if not (cx+dx < 0 or cy+dy < 0 or cx+dx >= room_size or cy+dy >= room_size or dst[new_st] <= dst[(loc, dir)]+1 or room[cx+dx][cy+dy] == "#"):
            dst[new_st] = dst[(loc, dir)]+1
            heapq.heappush(dijk_q, (dst[new_st], new_st))

        for dir2 in ALL_DIRS:
            if dir != dir2:
                new_dst = dst[(loc, dir)] + expansion_costs[(i-1, room[cx][cy], dir, dir2)]
                if dst[(loc, dir2)] > new_dst:
                    new_st = (loc, dir2)
                    dst[new_st] = new_dst
                    heapq.heappush(dijk_q, (dst[new_st], new_st))
        
    return dst

levels = 9

for i in range(1, levels+1):
    for room_name, room in recursives.items():
        for dir in ALL_DIRS:
            for bound in boundaries[dir]:
                dst = dijk(i, room, (bound, dir))
                for dir2 in ALL_DIRS:
                    if dir != dir2:
                        cur_dst = float("inf")
                        for bound2 in boundaries[dir2]:
                            cur_dst = min(cur_dst, dst[(bound2, dir2)])
                        expansion_costs[(i, room_name, dir, dir2)] = min(expansion_costs[(i, room_name, dir, dir2)], cur_dst)

print(expansion_costs[(levels, "T", (0, -1), (0, 1))])
