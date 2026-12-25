import numpy as np
from lpsolvers import solve_lp
import typing
from itertools import combinations

"""
On implémente la formulation DFJ du TSP
"""

n = int(input())
mat = [list(map(float,input().split())) for _ in range(n)]

def genere_sous_ensembles(n):
    for k in range(2,n-1):
        yield from combinations(range(n),k)

def get_variables(mat: list[list[int]]):
    c = np.array([x for xs in mat for x in xs]) # on minimise c^T x
    A = []
    # Première contrainte
    for j in range(n):
        res = [0.] * (n*n)
        for i in range(n):
            res[i*n+j]=1.
        A.append(res)

    # Deuxième contrainte
    for i in range(n):
        res = [0.] * (n*n)
        for j in range(n):
            res[i*n+j]=1.
        res[i*n+i]=0.
        A.append(res)
        
    # boucles interdites
    res = [0.] * (n*n)
    for i in range(n):
        res[i*n+i]=1.
    A.append(res)
    A = np.array(A)
    b = np.array([1.]*(2*n) + [0.])


    print(n)
    # Contrainte des sous tours
    # Q inclus dans {1,..,n} avec 2 <= |Q| <= n-2
    G = []
    h = []
    for Q in genere_sous_ensembles(n):
        res = [0.]*(n*n)
        h.append(len(Q)*1. - 1.)
        for i in Q:
            for j in Q:
                if i!=j:
                    res[i*n+j]=1.
        G.append(res)

    # contrainte de positivité
    for i in range(n):
        for j in range(n):
            res = [0.]*(n*n)
            res[i*n+j]=-1.
            h.append(-0.)
            G.append(res)
    G=np.array(G)
    h=np.array(h)

    return c,A,b,G,h

c,A,b,G,h = get_variables(mat)

x = solve_lp(c, G, h, A, b, solver="cvxopt")  
print(f"LP solution: {x=}")
for i in range(n):
    print(x[i*n:i*n+n])
