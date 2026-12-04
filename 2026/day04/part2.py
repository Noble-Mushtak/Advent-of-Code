import sys

tot = 0
cur_lines = []
for line in sys.stdin:
    if line.strip() == "": continue
    cur_lines.append(line.strip())
cur_line = "".join(cur_lines)
bads = set()

locs = []
for i in range(len(cur_line)):
    if cur_line[i] != "?": locs.append(i)

for i in locs:
    for j in locs:
        if j <= i: continue
        ch1 = cur_line[i]
        ch2 = cur_line[j]
        if ch1 != ch2:
            bads.add(j-i)
ans = 1
while True:
    for b in bads:
        if b % ans == 0:
            break
    else:
        tot += ans
        break
    ans += 1
print(tot)
