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
from numpy import diff
import scipy.integrate as it

filepath = sys.argv[1] # name of file and path

number_of_lines = 1

# get colors
intervals = 100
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

x = x[0]
q = y[0]


# compute potential
dx = x[1]-x[0]
epsilon_0 = 8.8541878176203892E-12
Phi = np.zeros(len(q))
Phi_p = np.zeros(len(q))
#Phi[-1] = 50
tol = 1e-7
max_err = 1.0
counter1 = 0
counter2 = 0
counter3 = 0
while (max_err > tol):
	for i in range(1,len(q)-1):
		Phi[i] = dx*dx*q[i]/(2.0*epsilon_0) + Phi[i+1]/2.0 + Phi[i-1]/2.0

	max_err = abs(Phi[0] - Phi_p[0])
	for i in range(1,len(Phi)):
		diff = abs(Phi[i]-Phi_p[i])
		if (max_err < diff):
			max_err = diff
	
	for i in range(len(Phi)):
		Phi_p[i] = Phi[i]
	
	if(counter1 == 1000):
		plt.plot(x,Phi,color=colors[counter3],label="Phi")
		counter1 = 0
		counter3 += 1

	if(counter2 == 100000):
#		plt.show()
		counter2 = 0
		counter3 = 0
		print(max_err)

	counter1 += 1
	counter2 += 1
	
plt.plot(x,q,color="green",label="q")
	
plt.plot(x,Phi,color="black",label="Phi")

plt.show()

# compute electric field
dx = x[1]-x[0]
epsilon_0 = 8.8541878176203892E-12
E = np.zeros(len(q))
E_p = np.zeros(len(q))
#for i in range(len(E)):
#	E[i] = 5000
tol = 1e-7
max_err = 1.0
counter1 = 0
counter2 = 0
counter3 = 0
while (max_err > tol):
	for i in range(1,len(q)):
		E[i] = dx*q[i]/epsilon_0 + E[i-1]

	max_err = abs(E[0] - E_p[0])
	for i in range(1,len(E)):
		diff = abs(E[i]-E_p[i])
		if (max_err < diff):
			max_err = diff
	
	for i in range(len(E)):
		E_p[i] = E[i]
	
	if(counter1 == 1000):
		plt.plot(x,E,color=colors[counter3],label="E")
		counter1 = 0
		counter3 += 1

	if(counter2 == 100000):
		plt.show()
		counter2 = 0
		counter3 = 0
	print(max_err)

	counter1 += 1
	counter2 += 1

plt.plot(x,E,color=colors[0],label="E directly")

print(Phi[0],Phi[1])
# compute electric field
E = np.zeros(len(q))
for i in range(2,len(q)-1):
	E[i] = -(Phi[i+1]-Phi[i])/dx
	
plt.plot(x,E,color="red",label="E from Phi")

E = it.cumtrapz(q)*dx/epsilon_0

plt.plot(x[0:-1],E,color="green",linestyle="dotted",linewidth=5,label="E from module")

plt.legend(loc="best")
plt.show()

##### integrate function (find E)
#####dx = X[1]-X[0]
#####E = np.zeros(len(Y))
#####E[0] = 0.0
#####for i in range(1,len(Y)):
#####	E[i] = Y[i]*dx/8.8541878176203892E-12+E[i-1]
#####	
#####plt.plot(X,E,color=colors[0],linestyle="dashed",label="derivative")

#####Y = [k/8.8541878176203892E-12 for k in Y]
#####E = it.cumtrapz(Y)*dx

#####plt.plot(X[0:-1],E,color=colors[0],linestyle="dotted",linewidth=5,label="derivative")

###### integrate again to find phi
#####phi = -it.cumtrapz(E)*dx
#####plt.plot(X[0:-2],phi,color="green",linestyle="solid",linewidth=2,label="2nd derivative")

plt.legend(loc="best") 

plt.grid(color='lightgrey')

plt.show()
