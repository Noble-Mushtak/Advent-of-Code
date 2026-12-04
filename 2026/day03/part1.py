import sys

# Parse the input into a list of strings, which will act as our grid:
grid = []
for line in sys.stdin:
    if line.strip() == "": continue
    grid.append(line.strip())

# Gets the cell at some row x and column y,
# treating any (x, y) outside the grid boundaries as not a tree:
def get_cell(x, y):
    if x >= len(grid): return "."
    if y >= len(grid[x]): return "."
    return grid[x][y]

ans = 0
# Go through all locations in the grid:
for i, line in enumerate(grid):
    for j, ch in enumerate(line):
        # Skip non-tree locations:
        if get_cell(i, j) != "#":
            continue

        # Test all possible square sizes:
        for sz in range(1, len(grid)-j+1):
            # If there's a square with size sz where top-left corner is (i, j)
            # add 1 to the answer:
            if get_cell(i+sz, j) == "#" and get_cell(i, j+sz) == "#" and get_cell(i+sz, j+sz) == "#":
                ans += 1
print(ans)
