import sys

grid = []
for line in sys.stdin:
    if line.strip() == "": continue
    grid.append(line.strip())

def get_cell(x, y):
    if x >= len(grid): return "."
    if y >= len(grid[x]): return "."
    return grid[x][y]

ans = 0
for i, line in enumerate(grid):
    for j, ch in enumerate(line):
        if get_cell(i, j) != "#":
            continue
        for sz in range(1, len(grid)-j+1):
            if get_cell(i+sz, j) == "#" and get_cell(i, j+sz) == "#" and get_cell(i+sz, j+sz) == "#":
                ans += 1
print(ans)
