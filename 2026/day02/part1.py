import sys

lets = "roygbv"

inpt = sys.stdin.read().strip()

offset = 0
for let in inpt:
    idx = lets.index(let)
    offset += 1
    while offset % 6 != idx:
        offset += 1
print(offset)
