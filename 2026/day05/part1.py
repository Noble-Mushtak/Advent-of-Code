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
for comm1 in comms:
    n = apply_c(0, comm1)
    ans.add(n)
    for comm2 in comms:
        n2 = apply_c(n, comm2)
        ans.add(n2)
        for comm3 in comms:
            n3 = apply_c(n2, comm3)
            ans.add(n3)

print(sum(ans))
