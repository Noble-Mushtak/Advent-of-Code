from collections import deque
import sys

comms = sys.stdin.read().split()

def apply_c(n, comm):
    if comm == "[oct]":
        return int(f"{n:o}")
    if comm == "[bksp]":
        s = str(n)
        if len(s) == 1: return 0
        return int(s[:-1])
    if comm[:2] == "[*":
        return n*int(comm[2:-1])
    if comm[:2] == "[/":
        return n // int(comm[2:-1])
    if "->" in comm:
        d1, d2 = comm[1:-1].split("->")
        return int(d2.join(str(n).split(d1)))
    return int(str(n)+comm[1:-1])

ans = {0}
q = [0]
while len(q) > 0:
    x = q[-1]
    q.pop()
    for comm in comms:
        x2 = apply_c(x, comm)
        if x2 not in ans and x2 < 10000:
            ans.add(x2)
            q.append(x2)

print(sum(ans))
