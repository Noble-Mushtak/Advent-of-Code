import sys

ans = 2026

def eval_cond(cond):
    n = int(cond.split()[2])
    if "<" in cond:
        return ans < n
    else:
        return ans > n

def eval_inst(inst):
    try:
        n = int(inst.split()[4])
    except ValueError:
        n = int(inst.split()[2])
    if "+" in inst:
        return ans + n
    else:
        return n - ans
    
for line in sys.stdin:
    if line.strip() == "": continue
    inst = line.strip()
    if "if" in inst:
        inst_, cond = inst.split(" if ")
        if eval_cond(cond):
            ans = eval_inst(inst_)
    else:
        ans = eval_inst(inst)
print(ans)
