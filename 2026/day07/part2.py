import copy
from collections import defaultdict, deque
import sys
from fractions import Fraction

known = {}
formulas = defaultdict(list)
postreqs = defaultdict(set)
ONE_HALF = Fraction(1, 2)

for line in sys.stdin:
    if line.strip() == "": continue
    if "is at" in line:
        v, locs = line.strip().split(" is at ")
        locs = locs.split(",")
        known[v] = (int(locs[0]), int(locs[1]))
    elif "is between" in line:
        v, rst = line.strip().split(" is between ")
        w1, w2 = rst.split(" and ")
        formulas[v].append((defaultdict(Fraction, {w1: ONE_HALF, w2: ONE_HALF}), (0, 0)))
        postreqs[w1].add(v)
        postreqs[w2].add(v)

        formulas[w1].append((defaultdict(Fraction, {v: 2, w2: -1}), (0, 0)))
        postreqs[w2].add(w1)
        postreqs[v].add(w1)

        formulas[w2].append((defaultdict(Fraction, {v: 2, w1: -1}), (0, 0)))
        postreqs[w1].add(w2)
        postreqs[v].add(w2)
    else:
        v, rst = line.strip().split(" is ")
        locs, w = rst.split(" from ")
        locs = locs.split(",")
        formulas[v].append((defaultdict(Fraction, {w: 1}), (int(locs[0]), int(locs[1]))))
        postreqs[w].add(v)

        formulas[w].append((defaultdict(Fraction, {v: 1}), (-int(locs[0]), -int(locs[1]))))
        postreqs[v].add(w)

def scalev(sc, v):
    return (sc*v[0], sc*v[1])
def addv(v1, v2):
    return (v1[0]+v2[0], v1[1]+v2[1])
def subv(v1, v2):
    return (v1[0]-v2[0], v1[1]-v2[1])

def evalf(formula, v, loc):
    dct, consts = formula
    consts = addv(consts, scalev(dct[v], loc))
    del dct[v]
    return dct, consts

bfs_q = deque()
for v in known: bfs_q.append(v)
while len(bfs_q) > 0:
    v = bfs_q[0]
    bfs_q.popleft()
    for w in postreqs[v]:
        for i, formula in enumerate(formulas[w]):
            if w in known:
                continue
            formulas[w][i] = evalf(formula, v, known[v])
            if w not in known and len(formulas[w][i][0]) == 0:
                known[w] = formulas[w][i][1]
                bfs_q.append(w)
                del formulas[w]

bfs_q = deque()
vis = {"X"}
bfs_q.append("X")
while len(bfs_q) > 0:
    v = bfs_q[0]
    bfs_q.popleft()
    for formula in formulas[v]:
        for c in formula[0]:
            assert c not in known
            if c not in vis:
                vis.add(c)
                bfs_q.append(c)

def evalff(formula, v, formula2):
    dct, consts = formula
    consts = addv(consts, scalev(dct[v], formula2[1]))
    for x, y in formula2[0].items():
        dct[x] += dct[v]*y
    del dct[v]
    return dct, consts

def process_zero_formula(new_formula_dct, new_formula_consts):
    chosen_x, chosen_y = None, None
    for x, y in new_formula_dct.items():
        if y != 0:
            chosen_x, chosen_y = x, y
            break
    if chosen_x is not None:
        assert chosen_x not in erased, (chosen_x, v)
        true_formula_dct = defaultdict(Fraction)
        for x, y in new_formula_dct.items():
            if x != chosen_x:
                true_formula_dct[x] = -Fraction(y, chosen_y)
        true_formula_consts = (-Fraction(new_formula_consts[0], chosen_y), -Fraction(new_formula_consts[1], chosen_y))
        assert true_formula_dct[v] == 0
        formulas[chosen_x].append((true_formula_dct, true_formula_consts))
        for vp in true_formula_dct:
            postreqs[vp].add(chosen_x)

progress = True
erased = set()
while progress:
    vs = []
    for formula in formulas["X"]:
        for x, y in formula[0].items():
            if x != "X" and y != 0:
                vs.append(x)
                break
    progress = False
    for v in vs:
        chosen_index = None
        chosen_formula = None
        prev_nonzero = None
        for i, formula in enumerate(formulas[v]):
            if formula[0][v] == 1:
                new_formula_dct = defaultdict(Fraction)
                for x, y in formula[0].items():
                    if x != v:
                        new_formula_dct[x] = y
                process_zero_formula(new_formula_dct, formula[1])
                continue
            num_nonzero = 0
            for x in formula[0]:
                if x != v:
                    formula[0][x] *= Fraction(1, 1-formula[0][v])
                    if formula[0][x] != 0:
                        num_nonzero += 1
            formula = (formula[0], scalev(Fraction(1, 1-formula[0][v]), formula[1]))
            del formula[0][v]
            formulas[v][i] = formula
            if "X" not in formula[0] and (chosen_index is None or num_nonzero < prev_nonzero):
                chosen_index = i
                chosen_formula = formula
                prev_nonzero = num_nonzero
        if chosen_formula is None:
            for w in postreqs[v]:
                for i, formula in enumerate(formulas[w]):
                    if formula[0][v] != 0:
                        new_formula_dct = defaultdict(Fraction)
                        for x, y in formula[0].items():
                            if x != v:
                                new_formula_dct[x] = -Fraction(y, formula[0][v])
                        new_formula_dct[w] = Fraction(1, formula[0][v])
                        new_formula_consts = (-Fraction(formula[1][0], formula[0][v]), Fraction(formula[1][1], formula[0][v]))
                        chosen_formula = (new_formula_dct, new_formula_consts)
                        break
                if chosen_formula is not None:
                    break
        assert chosen_formula is not None
        progress = True
        for w in postreqs[v]:
            if v == w:
                continue
            for i, formula in enumerate(formulas[w]):
                formulas[w][i] = evalff(formula, v, chosen_formula)
                for vp in formulas[w][i][0]:
                    postreqs[vp].add(w)
        erased.add(v)
        for i, formula in enumerate(formulas[v]):
            if formula[0][v] == 1:
                continue
            new_formula_dct = copy.deepcopy(chosen_formula[0])
            for x, y in formula[0].items():
                new_formula_dct[x] -= y
            new_formula_consts = subv(chosen_formula[1], formula[1])
            process_zero_formula(new_formula_dct, new_formula_consts)
        del formulas[v]

print(formulas["X"])
