import sys

toks = sys.stdin.read().split()
seed = toks[1]
pass_st = int(toks[4])
pass_len = int(toks[7])

seq = seed
seq += seq[0]
i = 2
while len(seq) < 30000000:
    seq += seq[2*i-2:i-2:-1]
    i += 1

spec = 14142136
pass_idx = pass_st+100000000000000-1

start = len(seed)+spec*(spec-1)//2

assert start <= pass_idx and pass_idx+pass_len <= start+spec
print(seq[spec-1:2*spec-1][::-1][pass_idx-start:pass_idx-start+pass_len])
