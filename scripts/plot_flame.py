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

filepath = sys.argv[1] # name of file and path

number_of_lines = int(sys.argv[2]) # number of last N results to plot


# get colors
intervals = number_of_lines
colorbar = 'cividis' 		# ['viridis', 'plasma', 'inferno', 'magma', 'cividis']
min_val, max_val = 0.1, 0.9	#remove very bright colors

orig_cmap = cm.get_cmap(colorbar,intervals)
cmap = cmr.get_sub_cmap(colorbar,min_val,max_val,N=intervals)
colors=[]
for i in range(cmap.N):
	rgba = cmap(i)
	colors.append(matplotlib.colors.rgb2hex(rgba))



x=[[] for i in range(number_of_lines)]
y=[[] for i in range(number_of_lines)]

first_line = 1
n_lines = 0
for line in reversed(list(open(filepath,"r"))):

	if (first_line):
		first_line = 0
		continue

	if line == "\n":
		n_lines += 1
		if (n_lines >= number_of_lines):
			break
	else:
		x[n_lines].append(float(line.split()[0]))
		y[n_lines].append(float(line.split()[1]))

for i in range(number_of_lines):
	x[i] = list(reversed(x[i]))
	y[i] = list(reversed(y[i]))

if (number_of_lines == 1):
	plt.plot(x[0],y[0],color=colors[0],label="final line")
else:
	for i in range(number_of_lines):
		plt.plot(x[i],y[i],color=colors[i],label="-"+str(i)+" line")
	
#plt.legend(loc="best") 
plt.text(.99, .99,'iter = '+str(number_of_lines), ha='right', va='top', transform=plt.gca().transAxes)

plt.grid(color='lightgrey')

plt.show()
