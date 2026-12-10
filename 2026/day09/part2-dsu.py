from collections import deque
import sys

# From https://github.com/kth-competitive-programming/kactl/blob/main/content/data-structures/UnionFindRollback.h
class RollbackUF:
    def __init__(self, n1, n2):
        self.e = {}
        for i in range(n1):
            for j in range(n2):
                self.e[(i, j)] = -1
        self.st = []

    def size(self, x):
        return -self.e[self.find(x)]

    def find(self, x):
        return x if type(self.e[x]) is int else self.find(self.e[x])

    def time(self):
        return len(self.st)

    def rollback(self, t):
        i = self.time()
        while i > t:
            i -= 1
            self.e[self.st[i][0]] = self.st[i][1]
            self.st.pop()

    def join(self, a, b):
        a = self.find(a)
        b = self.find(b)
        if a == b:
            return False
        if self.e[a] > self.e[b]:
            a, b = b, a
        self.st.append((a, self.e[a]))
        self.st.append((b, self.e[b]))
        self.e[a] += self.e[b]
        self.e[b] = a
        return True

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

bfs_q = deque()
non_hashes = 0
            
rollbacks = []
dsu = RollbackUF(len(grid), len(grid[0]))

def new_grid_entry(pt, p):
    grid[pt[0]][pt[1]] = p
    for dx, dy in dirs[p]:
        if grid[pt[0]+dx][pt[1]+dy] == ".":
            continue
        if not dsu.join(pt, (pt[0]+dx, pt[1]+dy)):
            cur_size = dsu.size(pt)
            assert cur_size <= non_hashes
            if cur_size < non_hashes:
                return False
    return True

for i in range(len(grid)):
    for j in range(len(grid[i])):
        non_hashes += int(grid[i][j] != "#")
for i in range(len(grid)):
    for j in range(len(grid[i])):
        if grid[i][j] != ".":
            new_grid_entry((i, j), grid[i][j])
            posses_for_entry[i][j] = {grid[i][j]}
            bfs_q.append((i, j))

def fill_grid_bfs():
    while len(bfs_q) > 0:
        cx, cy = bfs_q[0]
        bfs_q.popleft()
        for dx, dy in ALL_DIRS:
            new_pt = (cx+dx, cy+dy)
            if not in_bounds(cx+dx, cy+dy): continue
            if grid[new_pt[0]][new_pt[1]] == ".":
                old_posses = posses_for_entry[new_pt[0]][new_pt[1]]
                if (dx, dy) in dirs[grid[cx][cy]]:
                    posses_for_entry[new_pt[0]][new_pt[1]] = posses_for_entry[new_pt[0]][new_pt[1]] & for_dir[(-dx, -dy)]
                else:
                    posses_for_entry[new_pt[0]][new_pt[1]] = posses_for_entry[new_pt[0]][new_pt[1]] - for_dir[(-dx, -dy)]
                rollbacks.append((new_pt, old_posses, dsu.time(), True))
                if len(posses_for_entry[new_pt[0]][new_pt[1]]) == 1:
                    for p in posses_for_entry[new_pt[0]][new_pt[1]]:
                        if not new_grid_entry(new_pt, p):
                            return False
                    bfs_q.append(new_pt)
    return True

assert fill_grid_bfs()
                    
printing = {"|": 2, "-": 3, "F": 5, "7": 7, "L": 11, "J": 13}

num_points = len(grid)*len(grid[0])
idx = 0

def perform_rollback():
    global idx
    # print(idx)
    while True:
        pt, old_posses, t, cnt = rollbacks[-1]
        # print(pt, old_posses, t, cnt)
        posses_for_entry[pt[0]][pt[1]] = old_posses
        grid[pt[0]][pt[1]] = "."
        dsu.rollback(t)
        rollbacks.pop()
        if not cnt:
            idx = len(grid[0])*pt[0]+pt[1]
            break

while idx < num_points:
    cx, cy = idx // len(grid[0]), idx % len(grid[0])
    if grid[cx][cy] != ".":
        idx += 1
        continue
    rollbacks.append(((cx, cy), posses_for_entry[cx][cy], dsu.time(), True))
    chosen = False
    while not chosen:
        if len(posses_for_entry[cx][cy]) == 0:
            perform_rollback()
            break
        for p in posses_for_entry[cx][cy]:
            rollbacks.append(((cx, cy), posses_for_entry[cx][cy] - {p}, dsu.time(), False))
            if new_grid_entry((cx, cy), p):
                chosen = True
            else:
                perform_rollback()
            break
    if chosen:
        bfs_q.clear()
        bfs_q.append((cx, cy))
        if not fill_grid_bfs():
            perform_rollback()
            continue
        idx += 1

ans = 0
for i, line in enumerate(grid):
    # print("".join(line))
    for j, ch in enumerate(line):
        if ch in printing:
            ans += printing[ch] * (1 + (i-1) + (j-1) * 1000)
print(ans)
