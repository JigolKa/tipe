import numpy as np

# import cvxopt
from lpsolvers import solve_lp

c = np.array([1.0, 2.0, 3.0])
G = np.array([[1.0, 2.0, -1.0], [2.0, 0.0, 1.0], [1.0, 2.0, 1.0], [-1.0, -1.0, -1.0]])
h = np.array([4.0, 1.0, 3.0, 2.0])

x = solve_lp(c, G, h)  # select solver here
print(f"LP solution: {x=}")
