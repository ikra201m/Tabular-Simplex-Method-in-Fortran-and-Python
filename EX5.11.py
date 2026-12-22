import numpy as np
from scipy.optimize import linprog


c = [-2.0, 1.0]


A = [
    [1.0, -1.0],
    [-2.0, -1.0]
]
b = [1.0, -6.0]

res = linprog(c, A_ub=A, b_ub=b, bounds=(0, None), method="highs")

if res.status == 3:
    print("Unbounded solution: z -> +infinity")
else:
    print("x1 =", res.x[0], "x2 =", res.x[1], "z =", -res.fun)