# PRINT ALL FILE NAMES IN data FOLDER

import os
data_folder = './tests/testthat/data'
f_list = []

for filename in os.listdir(data_folder):
    if filename.endswith('.csv'):
        print(filename)
        f_list.append(os.path.join('tests\\testthat\\data', filename))
        
print(f_list)
        