from collections import deque, defaultdict
import copy
import heapq
import sys

ALL_DIRS = [(0, 1), (0, -1), (1, 0), (-1, 0)]
ans = 1

grid = []
def bfs(st):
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

def find_best_ans(robots, shelter_dsts, cur_best, cur, idx, st):
    if cur >= cur_best:
        return cur_best
    if idx == len(robots):
        return cur
    for i in range(len(robots)):
        if i in st:
            continue
        st.append(i)
        cur_best = min(cur_best, find_best_ans(robots, shelter_dsts, cur_best, max(cur, shelter_dsts[idx][robots[i]]), idx+1, st))
        st.pop()
    return cur_best

def comp_ans(robots, shelter_dsts):
    best_ans = find_best_ans(robots, shelter_dsts, float("inf"), 0, 0, [])
    return best_ans

def apply_dir(dir, robot):
    cx, cy = robot
    dx, dy = dir
    if cx+dx < 0 or cy+dy < 0 or cx+dx >= len(grid) or cy+dy >= len(grid[0]) or grid[cx+dx][cy+dy] == "#": return robot
    return cx+dx, cy+dy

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
    shelter_dsts = [bfs(shelter) for shelter in shelters]

    dst = defaultdict(lambda: float("inf"))
    dst[tuple(robots)] = 0
    fscore = {tuple(robots): comp_ans(robots, shelter_dsts)}
    dijk_q = [(fscore[tuple(robots)], fscore[tuple(robots)], tuple(robots))]
    while len(dijk_q) > 0:
        pri, hscore, cur_robots = heapq.heappop(dijk_q)
        if pri > fscore[cur_robots]:
            continue
        if hscore == 0:
            return pri
        for dir in ALL_DIRS:
            new_robots = tuple((apply_dir(dir, robot) for robot in cur_robots))
            if dst[new_robots] > dst[cur_robots] + 1:
                dst[new_robots] = dst[cur_robots] + 1
                cur_hscore = comp_ans(new_robots, shelter_dsts)
                fscore[new_robots] = dst[new_robots] + cur_hscore
                heapq.heappush(dijk_q, (fscore[new_robots], cur_hscore, new_robots))
    assert False 
    
for line in sys.stdin:
    if line.strip() == "":
        ans *= process_grid()
        grid.clear()
        continue
    grid.append(line.strip())
ans *= process_grid()

print(ans)
