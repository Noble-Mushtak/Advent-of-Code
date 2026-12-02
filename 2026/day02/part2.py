import sys
from collections import Counter

lets = "roygbv"

def part1(inpt):
    offset = 0
    for let in inpt:
        idx = lets.index(let)
        offset += 1
        while offset % 6 != idx:
            offset += 1
    return offset

def dst(let1, let2):
    idx1 = lets.index(let1)
    idx2 = lets.index(let2)
    dst = 0
    while (idx1+dst) % 6 != idx2:
        dst += 1
    return dst

inpt = Counter(sys.stdin.read().strip())
first_let = None
for let in lets:
    if let in inpt:
        first_let = let
if "r" in inpt:
    first_let = "r"

ans = ""
cur_let = first_let
while len(inpt) > 0:
    ans += cur_let*inpt[cur_let]
    del inpt[cur_let]
    best_let = None
    for let in inpt:
        if best_let is None or dst(cur_let, let) > dst(cur_let, best_let):
            best_let = let
    cur_let = best_let
print(part1(ans))
