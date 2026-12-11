import bisect
from collections import defaultdict
import sys

ans = 2026

def eval_cond(cond):
    n = int(cond.split()[2])
    if "<" in cond:
        return (True, n)
    else:
        return (False, n)

def eval_inst(inst):
    try:
        n = int(inst.split()[4])
    except ValueError:
        n = int(inst.split()[2])
    if "+" in inst:
        return (1, n)
    else:
        return (-1, n)

insts = []
for line in sys.stdin:
    if line.strip() == "": continue
    inst = line.strip()
    insts.append(inst)
midpoint = len(insts)//2

cur_goals = {2026}

def inv_goal(inst, goal):
    return (goal-inst[1])//inst[0]

for idx, inst in enumerate(insts[midpoint:][::-1]):
    info = None
    if "if" in inst:
        inst_, cond = inst.split(" if ")
        lt, n = eval_cond(cond)
        info = eval_inst(inst_), lt, n
    else:
        info = eval_inst(inst)
        
    print(idx, len(cur_goals))
    goals = set()
    for goal in cur_goals:
        if len(info) == 3:
            inst_, lt, n = info
            if lt:
                if goal >= n:
                    goals.add(goal)
                if inv_goal(inst_, goal) < n:
                    goals.add(inv_goal(inst_, goal))
            else:
                if goal <= n:
                    goals.add(goal)
                if inv_goal(inst_, goal) > n:
                    goals.add(inv_goal(inst_, goal))
        else:
            goals.add(inv_goal(info, goal))
    cur_goals = goals

cur_goals = list(cur_goals)
cur_goals.sort()

def in_range(l, r):
    if l > r:
        l, r = r, l
    idx1 = bisect.bisect_left(cur_goals, l)
    idx2 = bisect.bisect_left(cur_goals, r+1)
    return idx2-idx1

funcs = {(-10**30, 10**30): (1, 0)}

def tpl_comp(tpl1, tpl2):
    return (tpl2[0]*tpl1[0], tpl2[0]*tpl1[1]+tpl2[1])

for idx, inst in enumerate(insts[:midpoint]):
    info = None
    if "if" in inst:
        inst_, cond = inst.split(" if ")
        lt, n = eval_cond(cond)
        info = eval_inst(inst_), lt, n
    else:
        info = eval_inst(inst)
        
    print(idx, len(funcs))
    new_funcs = {}
    for k, v in funcs.items():
        if len(info) == 3:
            inst, lt, n = info
            left_end = v[0]*k[0]+v[1]
            right_end = v[0]*k[1]+v[1]
            if (left_end < n if lt else left_end > n) and \
               (right_end < n if lt else right_end > n):
                new_funcs[k] = tpl_comp(v, inst)
            elif (left_end < n if lt else left_end > n):
                brk = inv_goal(v, n)
                new_funcs[(k[0], brk-1)] = tpl_comp(v, inst)
                new_funcs[(brk, k[1])] = v
            elif (right_end < n if lt else right_end > n):
                brk = inv_goal(v, n)
                new_funcs[(k[0], brk)] = v
                new_funcs[(brk+1, k[1])] = tpl_comp(v, inst)
            else:
                new_funcs[k] = v
        else:
            new_funcs[k] = tpl_comp(v, info)
    funcs = new_funcs
    
ans = 0
for k, v in funcs.items():
    left_end = v[0]*k[0]+v[1]
    right_end = v[0]*k[1]+v[1]
    ans += in_range(left_end, right_end)
print(ans)
