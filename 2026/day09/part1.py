from collections import deque
import sys

ALL_DIRS = [(0, 1), (0, -1), (1, 0), (-1, 0)]
dirs = {
    "|": {(-1, 0), (1, 0)},
    "-": {(0, -1), (0, 1)},
    "F": {(0, 1), (1, 0)},
    "7": {(0, -1), (1, 0)},
    "L": {(0, 1), (-1, 0)},
    "J": {(0, -1), (-1, 0)},
    "#": set()
}
inv_dirs = {}
for k, v in dirs.items():
    inv_dirs[frozenset(v)] = k

for_dir = {}
for d in ALL_DIRS:
    for_dir[d] = set()
for ch, dir_set in dirs.items():
    for dir in dir_set:
        for_dir[dir].add(ch)

grid = []
for line in sys.stdin:
    if line.strip() == "": continue
    grid.append(["#"] + list(line.strip()) + ["#"])
grid_width = len(grid[0])
grid = [["#" for _ in range(grid_width)]] + grid + [["#" for _ in range(grid_width)]]

def in_bounds(x, y):
    if x < 0 or y < 0: return False
    if x >= len(grid) or y >= len(grid[x]): return False
    return True

posses_for_entry = [[{"|", "-", "F", "7", "L", "J"} for _ in range(len(grid[i]))] for i in range(len(grid))]

vis = set()
bfs_q = deque()

def add_v(pr):
    if pr not in vis:
        vis.add(pr)
        bfs_q.append(pr)

for i in range(len(grid)):
    for j in range(len(grid[i])):
        if grid[i][j] != ".":
            posses_for_entry[i][j] = {grid[i][j]}
            add_v((i, j))

while len(bfs_q) > 0:
    cx, cy = bfs_q[0]
    bfs_q.popleft()
    for dx, dy in ALL_DIRS:
        new_pt = (cx+dx, cy+dy)
        if not in_bounds(cx+dx, cy+dy): continue
        if grid[new_pt[0]][new_pt[1]] == ".":
            if (dx, dy) in dirs[grid[cx][cy]]:
                posses_for_entry[new_pt[0]][new_pt[1]] = posses_for_entry[new_pt[0]][new_pt[1]] & for_dir[(-dx, -dy)]
            else:
                posses_for_entry[new_pt[0]][new_pt[1]] = posses_for_entry[new_pt[0]][new_pt[1]] - for_dir[(-dx, -dy)]
            if len(posses_for_entry[new_pt[0]][new_pt[1]]) == 1:
                for p in posses_for_entry[new_pt[0]][new_pt[1]]:
                    grid[new_pt[0]][new_pt[1]] = p
                add_v(new_pt)

printing = {"|": 2, "-": 3, "F": 5, "7": 7, "L": 11, "J": 13}

ans = 0
for i, line in enumerate(grid):
    # print("".join(line))
    for j, ch in enumerate(line):
        if ch in printing:
            ans += printing[ch] * (1 + (i-1) + (j-1) * 1000)
print(ans)
