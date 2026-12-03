import sys

grid = []
for line in sys.stdin:
    if line.strip() == "": continue
    grid.append(line.strip())

def get_cell(x, y):
    if x < 0 or x >= len(grid): return "."
    if y < 0 or y >= len(grid[x]): return "."
    return grid[x][y]

tree_locs = []
for i, line in enumerate(grid):
    for j, ch in enumerate(line):
        if get_cell(i, j) == "#":
            tree_locs.append((i, j))
ans = set()
for i, tree_loc1 in enumerate(tree_locs):
    for tree_loc2 in tree_locs[(i+1):]:
        x1, y1 = tree_loc1
        x2, y2 = tree_loc2
        dx, dy = x2-x1, y2-y1
        if get_cell(x1+dy, y1-dx) == "#" and get_cell(x2+dy, y2-dx) == "#":
            ans.add(frozenset({(x1,y1),(x2,y2),(x1+dy,y1-dx),(x2+dy,y2-dx)}))
print(len(ans))
