from collections import deque, defaultdict
import sys

ALL_DIRS = [(0, 1), (0, -1), (1, 0), (-1, 0)]
ans = 1

grid = []
def bfs(st, dsts):
    bfs_q = deque()
    bfs_q.append(st)
    dst = defaultdict(lambda: float("inf"))
    dst[st] = 0
    while len(bfs_q) > 0:
        cx, cy = bfs_q[0]
        bfs_q.popleft()
        for dx, dy in ALL_DIRS:
            if cx+dx < 0 or cy+dy < 0 or cx+dx >= len(grid) or cy+dy >= len(grid[0]) or grid[cx+dx][cy+dy] == "#": continue
            new_pt = cx+dx, cy+dy
            if new_pt not in dst:
                dst[new_pt] = dst[(cx, cy)]+1
                bfs_q.append(new_pt)
    return dst

def find_best_ans(n, dsts, shelters, cur_best, cur, idx, st):
    if cur >= cur_best:
        return cur_best
    if idx == n:
        return cur
    for i in range(n):
        if i in st:
            continue
        st.append(i)
        cur_best = min(cur_best, find_best_ans(n, dsts, shelters, cur_best, cur+dsts[idx][shelters[i]], idx+1, st))
        st.pop()
    return cur_best

def process_grid():
    robots = []
    shelters = []
    for i in range(len(grid)):
        for j in range(len(grid[i])):
            if grid[i][j] == "@":
                robots.append((i, j))
            elif grid[i][j] == "S":
                shelters.append((i, j))
    assert len(robots) == len(shelters)
    
    dsts = []
    for robot in robots:
        dsts.append(bfs(robot, shelters))
        
    best_ans = find_best_ans(len(robots), dsts, shelters, float("inf"), 0, 0, [])
    grid.clear()
    return best_ans

for line in sys.stdin:
    if line.strip() == "":
        ans *= process_grid()
        continue
    grid.append(line.strip())
ans *= process_grid()

print(ans)
