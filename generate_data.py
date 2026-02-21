import numpy as np
import pandas as pd
from pathlib import Path

rng = np.random.default_rng()

n = 2**18
p_1 = 2**8
p_2 = 2**6

# Guassian datasets
def gen_guassian_data(n,p,homo_sced=True, beta=None,var_contri=0):
    X = rng.normal(size=(n, p))
    if  f'normal_p{p}_sced{homo_sced}_var{var_contri}.csv' in [f.name for f in Path('./tests/testthat/data').iterdir()]:
        print(f"Skipped normal_p{p}_sced{homo_sced}_var{var_contri}.csv. Already exists.")
        return
    
    if beta is None:
        if var_contri == 0:
            beta = rng.normal(size=(p,))
        elif var_contri == 1:
            beta = rng.normal(size=(p,)) + rng.choice([0,5,10])
        elif var_contri == 2:
            beta = rng.normal(size=(p,)) + rng.choice([0, 20], p=[0.9, 0.1])
    
    if homo_sced:
        y = X @ beta + rng.normal(size=(n,), scale=10)
    else:
        y = X @ beta + rng.normal(size=(n,), scale=X[0])
        
    df = pd.DataFrame(X)
    df['y'] = y
    df.to_csv(f'tests/testthat/data/normal_p{p}_sced{homo_sced}_var{var_contri}.csv', index=False)

def gen_uniform_data(n,p,homo_sced=True,beta=None,var_contri=0):
    X = rng.uniform(size=(n, p))
    
    if beta is None:
        if var_contri == 0:
            beta = rng.normal(size=(p,))
        elif var_contri == 1:
            beta = rng.normal(size=(p,)) + rng.choice([0,5,10])
        elif var_contri == 2:
            beta = rng.normal(size=(p,)) + rng.choice([0, 20], p=[0.9, 0.1])
    
    if homo_sced:
        y = X @ beta + rng.normal(size=(n,), scale=10)
    else:
        y = X @ beta + rng.normal(size=(n,), scale=X[0])
        
    df = pd.DataFrame(X)
    df['y'] = y
    df.to_csv(f'tests/testthat/data/uniform_p{p}_sced{homo_sced}_var{var_contri}.csv', index=False)

def discrete_var_data(n,p,homo_sced=True,beta=None,var_contri=0):
    X = rng.choice(np.arange(0,100), size=(n,p))
    
    if beta is None:
        if var_contri == 0:
            beta = rng.normal(size=(p,))
        elif var_contri == 1:
            beta = rng.normal(size=(p,)) + rng.choice([0,5,10])
        elif var_contri == 2:
            beta = rng.normal(size=(p,)) + rng.choice([0, 20], p=[0.9, 0.1])
    
    if homo_sced:
        y = X @ beta + rng.normal(size=(n,), scale=10)
    else:
        y = X @ beta + rng.normal(size=(n,), scale=X[0])
        
    df = pd.DataFrame(X)
    df['y'] = y
    df.to_csv(f'tests/testthat/data/discrete_p{p}_sced{homo_sced}_var{var_contri}.csv', index=False)

    
for i in [gen_guassian_data, gen_uniform_data, discrete_var_data]:
    for var_contri in [0,1,2]:
        i(n,p_1,homo_sced=True,beta=None,var_contri=var_contri)
        i(n,p_2,homo_sced=True,beta=None,var_contri=var_contri)    