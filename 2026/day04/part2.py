import sys

# Sum of all answers across all test cases:
tot = 0

# Combine all the barcodes into a single line:
cur_lines = []
for line in sys.stdin:
    if line.strip() == "": continue
    cur_lines.append(line.strip())
cur_line = "".join(cur_lines)

# "bads" is the set of all numbers X such that
# there are two letters X apart which are different from each other:
bads = set()

# To make this faster, put all locations of non-? letters in a list:
locs = []
for i in range(len(cur_line)):
    if cur_line[i] != "?": locs.append(i)

# Now figure out bads by going through all pairs of non-? letters:
for i in locs:
    for j in locs:
        if j <= i: continue
        ch1 = cur_line[i]
        ch2 = cur_line[j]
        if ch1 != ch2:
            bads.add(j-i)

# Loop through all possible answers, starting from 1:
ans = 1
while True:
    # If there is some "bad" number which is a multiple of ans,
    # then ans can not possibly be our current answer,
    # since if the answer was ans, then all letters which are
    # a multiple of ans away from each other must be the same,
    # which is not the case for "bad" numbers.
    for b in bads:
        if b % ans == 0:
            break
    else:
        # If we didn't break from the loop, then this is the
        # minimum possible answer, so add it to the total
        # and break to continue to the next test case
        tot += ans
        break
    # If we get to this point, then we did break from the for loop,
    # so increment ans to try the next answer
    ans += 1
print(tot)
