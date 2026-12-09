from collections import deque
import sys

from z3 import Bool, Int, And, Implies, Or, Not, Solver, sat

ALL_DIRS = [(0, 1), (0, -1), (1, 0), (-1, 0)]
inv_dir = {}
for i, d in enumerate(ALL_DIRS):
    inv_dir[d] = i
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

def get_bool(i, j, d):
    return Bool(f"b{i}-{j}-{inv_dir[d]}")
def get_outgoing(i, j, d):
    return Bool(f"o{i}-{j}-{inv_dir[d]}")
def get_order(i, j):
    return Int(f"u{i}-{j}")

solv = Solver()
def solv_equal(a, b):
    solv.add(Or(Not(a), b))
    solv.add(Or(Not(b), a))
def diff_one(a, b):
    return b-a == 1
for i in range(len(grid)):
    for j in range(len(grid[i])):
        if i == 1 and j == 1:
            solv.add(get_order(i, j) == 1)
        elif grid[i][j] != "#":
            solv.add(get_order(i, j) >= 2)
            for dx, dy in ALL_DIRS:
                solv.add(Implies(get_outgoing(i, j, (dx, dy)), get_bool(i, j, (dx, dy))))
                if (i+dx, j+dy) != (1, 1):
                    solv.add(Implies(get_outgoing(i, j, (dx, dy)), diff_one(get_order(i, j), get_order(i+dx, j+dy))))
            for d in ALL_DIRS:
                for d2 in ALL_DIRS:
                    if d != d2:
                        solv.add(Or(Not(get_outgoing(i, j, d)), Not(get_outgoing(i, j, d2))))
            solv.add(Or(*(get_outgoing(i, j, d) for d in ALL_DIRS)))
                    
        if grid[i][j] != ".":
            for d in ALL_DIRS:
                if d in dirs[grid[i][j]]:
                    solv.add(get_bool(i, j, d))
                else:
                    solv.add(Not(get_bool(i, j, d)))
        else:
            for d in ALL_DIRS:
                others = []
                for d2 in ALL_DIRS:
                    if d != d2:
                        others.append(get_bool(i, j, d2))
                solv.add(Or(*others))
                solv.add(Or(*(Not(o) for o in others)))

        if i > 0:
            solv_equal(get_bool(i-1, j, (1, 0)), get_bool(i, j, (-1, 0)))
        else:
            solv.add(Not(get_bool(i, j, (-1, 0))))
        if j > 0:
            solv_equal(get_bool(i, j-1, (0, 1)), get_bool(i, j, (0, -1)))
        else:
            solv.add(Not(get_bool(i, j, (0, -1))))
        if i+1 < len(grid):
            solv_equal(get_bool(i+1, j, (-1, 0)), get_bool(i, j, (1, 0)))
        else:
            solv.add(Not(get_bool(i, j, (1, 0))))
        if j+1 < len(grid[i]):
            solv_equal(get_bool(i, j+1, (0, -1)), get_bool(i, j, (0, 1)))
        else:
            solv.add(Not(get_bool(i, j, (0, 1))))
            
assert solv.check() == sat
model = solv.model()

for i in range(len(grid)):
    for j in range(len(grid[i])):
        dirs = set()
        for dir in ALL_DIRS:
            if model[get_bool(i, j, dir)]:
                dirs.add(dir)
        if grid[i][j] != ".":
            assert grid[i][j] == inv_dirs[frozenset(dirs)]
        else:
            grid[i][j] = inv_dirs[frozenset(dirs)]

printing = {"|": 2, "-": 3, "F": 5, "7": 7, "L": 11, "J": 13}

"""
for i in range(len(grid)):
    for j in range(len(grid[i])):
        print(model[get_order(i, j)], end=" ")
    print()
"""

ans = 0
for i, line in enumerate(grid):
    # print("".join(line))
    for j, ch in enumerate(line):
        if ch in printing:
            ans += printing[ch] * (1 + (i-1) + (j-1) * 1000)
print(ans)
