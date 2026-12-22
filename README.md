# Tabular-Simplex-Method-in-Fortran-and-Python
Tabular Simplex method analysis of 6 Linear Programming cases (maximization, unboundedness, alternative optima, degeneracy, Two-Phase, Big-M) in Fortran and Python.


Six Linear Programming cases from Griffin (2012) analyzed via tabular Simplex, Fortran, and Python by Ikram Hossain.

- **Case 1 (Ex. 5.9):** Basic Max — `x1=16, x2=72, z=544`
- **Case 2 (Ex. 5.11):** Unbounded — `z -> +inf`
- **Case 3 (Ex. 5.14):** Alternative Optima — `x1=35, x2=15, z=720`
- **Case 4 (Ex. 5.15):** Degeneracy — `x1=16, x2=72, z=544`
- **Case 5 (Ex. 6.3):** Two-Phase Simplex — `x1=4, x2=4, z=12`
- **Case 6 (Ex. 6.13):** Big-M Simplex — `x1=4, x2=4, z=12`

## Run
- Fortran: `gfortran -O2 fortran/case1_ex5_9.f90 -o case1 && ./case1`
- Python: `python python/EX5.9.py`
