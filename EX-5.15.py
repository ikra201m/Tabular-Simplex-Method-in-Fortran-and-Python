import numpy as np
from scipy.optimize import linprog

c = [-7.0, -6.0]
A = [
    [3.0,  1.0],
    [1.0,  2.0],
    [1.0,  0.0],
    [1.75, 1.0]
]
b = [120.0, 160.0, 35.0, 100.0]

res = linprog(c, A_ub=A, b_ub=b, bounds=(0, None), method="highs")

print(f"Optimal x1 = {res.x[0]:.6f}")
print(f"Optimal x2 = {res.x[1]:.6f}")
print(f"Maximum  z = {-res.fun:.6f}")

# Check non-basic reduced costs ~ 0
rc = res.lower.marginals
non_basic_zero = sum(1 for i in range(len(c)) if abs(rc[i]) < 1e-5 and res.x[i] < 1e-5)
if non_basic_zero > 0:
    print("Alternative optimal solutions exist.")