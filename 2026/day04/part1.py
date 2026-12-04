import sys

tot = 0
for line in sys.stdin:
    if line.strip() == "": continue
    cur_line = line.strip()
    bads = set()
    for i in range(len(cur_line)):
        for j in range(i+1, len(cur_line)):
            ch1 = cur_line[i]
            ch2 = cur_line[j]
            if ch1 != "?" and ch2 != "?" and ch1 != ch2:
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
