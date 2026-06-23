import numpy as np
import glob
import re
import matplotlib.pyplot as plt
import math
import sys
import matplotlib.patches as mpatches
import matplotlib.lines as mlines
import os
import matplotlib as plt
from pylab import *
import cmasher as cmr	
from matplotlib.ticker import FormatStrFormatter

col_data = glob.glob("../*000.res")
col_data.remove(str(glob.glob("../reso*.res")[0]))
col_data.remove(str(glob.glob("../qden*.res")[0]))
col_data.sort()

names = []
for f in col_data:
	names.append(f[3:7])


###################################################

number_of_cols = len(names)

x=[[] for i in range(number_of_cols)]
y=[[] for i in range(number_of_cols)]

n_cols = 0
for f in col_data:
	first_line = 1
	for line in reversed(list(open(f,"r"))):

		if (first_line):
			first_line = 0
			continue

		if line == "\n":
			break
		else:
			x[n_cols].append(float(line.split()[0]))
			y[n_cols].append(float(line.split()[1]))
			
	n_cols += 1

for i in range(number_of_cols):
	x[i] = list(reversed(x[i]))
	y[i] = list(reversed(y[i]))

with open('log.dat', 'w') as fo:
	print("points"+','+','.join([str(k) for k in names]), file=fo)
	for i in range(len(x[0])):
		print(str(x[0][i])+','+','.join([str(k[i]) for k in y]), file=fo)

#	print("grid T P velocity", file=fo)
#	for i in range(len(f.grid)):

