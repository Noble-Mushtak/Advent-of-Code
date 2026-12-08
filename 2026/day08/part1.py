import sys

toks = sys.stdin.read().split()
seed = toks[1]
pass_st = int(toks[4])
pass_len = int(toks[7])

seq = seed
seq += seq[0]
i = 2
while len(seq) < pass_st+pass_len:
    seq += seq[2*i-2:i-2:-1]
    print(seq)
    i += 1
print(seq[pass_st-1:pass_st+pass_len-1])
