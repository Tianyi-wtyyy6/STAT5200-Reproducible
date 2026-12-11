"""Independent conic solution of the fixed, singly counted Hankel audit problem."""
import json
import sys
import cvxpy as cp
import numpy as np

values = np.array([1.2, -0.35, 0.7, -0.2])
observed = np.array([0, 1, 3, 5])
length = 7
rows = 3
ix = np.add.outer(np.arange(rows), np.arange(length - rows + 1))
dual = np.zeros(length)
dual[observed] = values / len(values)
mult = np.bincount(ix.ravel())
weight = 0.08 * 2 * np.linalg.norm((dual / mult)[ix], ord=2)
x = cp.Variable(length)
hankel = cp.vstack([x[i:i + ix.shape[1]] for i in range(rows)])
problem = cp.Problem(cp.Minimize(cp.sum_squares(x[observed] - values) / len(values)
                                 + weight * cp.normNuc(hankel)))
problem.solve(solver="CLARABEL", tol_gap_abs=1e-10, tol_gap_rel=1e-10, tol_feas=1e-10)
import clarabel
with open(sys.argv[1], "w", encoding="utf-8") as stream:
    json.dump(dict(objective=problem.value, status=problem.status, x=x.value.tolist(), lambda_value=weight,
                   cvxpy=cp.__version__, clarabel=clarabel.__version__, numpy=np.__version__,
                   python=sys.version), stream, indent=2)
