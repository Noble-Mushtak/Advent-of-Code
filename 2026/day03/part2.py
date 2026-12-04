import sys

# Parse the input into a list of strings, which will act as our grid:
grid = []
for line in sys.stdin:
    if line.strip() == "": continue
    grid.append(line.strip())

# Gets the cell at some row x and column y,
# treating any (x, y) outside the grid boundaries as not a tree:
def get_cell(x, y):
    if x < 0 or x >= len(grid): return "."
    if y < 0 or y >= len(grid[x]): return "."
    return grid[x][y]

# Get all locations of trees in the grid:
tree_locs = []
for i, line in enumerate(grid):
    for j, ch in enumerate(line):
        if get_cell(i, j) == "#":
            tree_locs.append((i, j))

# ans represents the set of all squares in the grid:
ans = set()

# Loop through all pairs of tree locations:
for i, tree_loc1 in enumerate(tree_locs):
    for tree_loc2 in tree_locs[(i+1):]:
        # We're going to treat tree_loc1->tree_loc2 as one side of the square,
        # and (dx, dy) represents the vector of the side tree_loc1->tree_loc2
        x1, y1 = tree_loc1
        x2, y2 = tree_loc2
        dx, dy = x2-x1, y2-y1
        
        # Now, since it's a square, the other side has to be both perpendicular 
        # to the current side, and the same length as the current side.
        # Thus, the other side is (dx, dy) rotated 90-deg clockwise, or
        # rotated 90-deg counterclockwise, so the other side is either
        # (dy, -dx) or (-dy, dx). Since we check all pairs of tree locations
        # in both orders of the pairs, we actually only need to check one of
        # these possibilities since the other possibility will get checked on
        # the other order of the pair.
        # So here, I just check the possibility that (dy, -dx) is the other side
        # and, if that works as a square, I add that square to the set of all
        # squares. A square is represented as a frozenset of the four corners
        # of the square, so that the ans set will deduplicate squares when we
        # encounter the same square twice in this loop.
        if get_cell(x1+dy, y1-dx) == "#" and get_cell(x2+dy, y2-dx) == "#":
            ans.add(frozenset({(x1,y1),(x2,y2),(x1+dy,y1-dx),(x2+dy,y2-dx)}))

print(len(ans))
