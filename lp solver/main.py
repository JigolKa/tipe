import numpy as np
from lpsolvers import solve_lp
import typing
from itertools import combinations
import sys
sys.setrecursionlimit(100)
"""
On implémente la formulation DFJ du TSP
"""

n = int(input())
mat = [list(map(float,input().split())) for _ in range(n)]

def genere_sous_ensembles(n):
    for k in range(2,n-1):
        yield from combinations(range(n),k)

def get_variables(mat: list[list[float]]):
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

def get_ans_value(x):
    ans = 0
    for i in range(n*n):
        ans += x[i]*c[i]
    return ans
EPS=1e-6

def is_int(z):
    return abs(z-round(z)) < EPS

def is_int_solution(x):
    return all(is_int(y) for y in x)

def nb_int(x):
    return sum(is_int(y) for y in x)


def brancher(A,b,x):
    ptr=0
    while ptr<n*n and is_int(x[ptr]):
        ptr+=1
    assert(ptr!=n*n)
    ligne = [0.] *(n*n)
    ligne[ptr]=1.
    newA = np.vstack([A,ligne])
    # print(A,newA)
    b0 = np.append(b, 0.)
    b1 = np.append(b, 1.)
    return newA,b0,b1
    

def bnb(cA,cb, mini):
    # print("here",A,b)
    x=[]
    try:
        x = solve_lp(c, G, h, cA, cb, solver="cvxopt")
    except:
        return mini

    val = get_ans_value(x)
    if val >= mini:
        return mini
    if is_int_solution(x):
        return val
    nA,b0,b1 = brancher(cA,cb,x)
    mini=bnb(nA,b0,mini)
    mini=bnb(nA,b1,mini)
    return mini

print(bnb(A,b,float("inf")))