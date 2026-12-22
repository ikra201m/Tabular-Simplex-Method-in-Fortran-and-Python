import numpy as np
from scipy.optimize import linprog

M = 300.0


c = [1.0, 2.0, 0.0, 0.0, M, M]
A = [
    [1.0, 2.0, -1.0,  0.0, 1.0, 0.0],
    [2.0, 3.0,  0.0, -1.0, 0.0, 1.0]
]
b = [12.0, 20.0]

res = linprog(c, A_eq=A, b_eq=b, bounds=(0, None), method="highs")

print(f"Optimal x1 = {res.x[0]:.6f}")
print(f"Optimal x2 = {res.x[1]:.6f}")
print(f"Minimum  z = {res.fun:.6f}")

# Check non-basic reduced costs ~ 0 (for x1, x2, s1, s2)
rc = res.lower.marginals
non_basic_zero = sum(1 for i in range(4) if abs(rc[i]) < 1e-5 and res.x[i] < 1e-5)
if non_basic_zero > 0:
    print("Alternative optimal solutions exist.")