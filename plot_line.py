import numpy as np
import matplotlib.pyplot as plt
import glob
import sys
from natsort import natsorted, ns
import pyvista as pv

filename = sys.argv[1] 

dat_files=glob.glob(filename)
dat_files=natsorted(dat_files, key=lambda y: y.lower())

# extract x, y and z limits

x,y,z = np.loadtxt(dat_files[0],skiprows=1,delimiter=',',unpack=True,usecols=(0,1,2))

print()
print("x ∈ [",x.min(),",",x.max(),"]")
print("y ∈ [",y.min(),",",y.max(),"]")
print("z ∈ [",z.min(),",",z.max(),"]")
print()

x_input = sys.argv[2]

if (x_input == "half"): 
	xl  = (x.min()+x.max())/2.
	xr  = (x.min()+x.max())/2.
elif(x_input == "lim"): 
	xl  = x.min()
	xr  = x.max()
else:
	print("Error!"); sys.exit()
###else:
###	xl  = float(x_input.split(',')[0])
###	xr  = float(x_input.split(',')[1])
###	
###print("Selected x ∈ [",xl,",",xr,"]")


y_input = sys.argv[3]

if (y_input == "half"): 
	yl  = (y.min()+y.max())/2.
	yr  = (y.min()+y.max())/2.
elif(y_input == "lim"): 
	yl  = y.min()
	yr  = y.max()
else:
	print("Error!"); sys.exit()
####else:
####	yl  = float(y_input.split(',')[0])
####	yr  = float(y_input.split(',')[1])
####	
####print("Selected y ∈ [",yl,",",yr,"]")


z_input = sys.argv[4]

if (z_input == "half"): 
	zl  = (z.min()+z.max())/2.
	zr  = (z.min()+z.max())/2.
elif(z_input == "lim"): 
	zl  = z.min()
	zr  = z.max()
else:
	print("Error!"); sys.exit()
####else:
####	zl  = float(z_input.split(',')[0])
####	zr  = float(z_input.split(',')[1])
####	
####print("Selected x ∈ [",zl,",",zr,"]")

column_for_data=int(sys.argv[5])

print("Selected column for data: ", column_for_data)

filenumber = 0
for f in dat_files:
	x,y,z = np.loadtxt(f,skiprows=1,delimiter=',',unpack=True,usecols=(0,1,2))

	if (x_input == "half"): 
		xl  = (x.min()+x.max())/2.
		xr  = (x.min()+x.max())/2.
	elif(x_input == "lim"): 
		xl  = x.min()
		xr  = x.max()

	if (y_input == "half"): 
		yl  = (y.min()+y.max())/2.
		yr  = (y.min()+y.max())/2.
	elif(y_input == "lim"): 
		yl  = y.min()
		yr  = y.max()

	if (z_input == "half"): 
		zl  = (z.min()+z.max())/2.
		zr  = (z.min()+z.max())/2.
	elif(z_input == "lim"): 
		zl  = z.min()
		zr  = z.max()


	points_x = np.unique(x).size
	points_y = np.unique(y).size
	points_z = np.unique(z).size

	A = np.loadtxt(f,skiprows=1,delimiter=',',unpack=True,usecols=column_for_data)

	dx = x[1]-x[0]
	dy = y[points_x]-y[0]
	dz = z[points_x*points_y]-z[0]
	
	values_grid = np.zeros((points_x,points_y,points_z))
	
	line = 0
	for k in range(points_z):
		for j in range(points_y):
			for i in range(points_x):
				values_grid[i,j,k] = A[line]
				line += 1


	if (x_input == "lim"): 
		values_line = np.zeros(points_x)
		points_line = np.zeros(points_x)
	elif (y_input == "lim"): 
		values_line = np.zeros(points_y)
		points_line = np.zeros(points_y)
	elif (z_input == "lim"): 
		values_line = np.zeros(points_z)
		points_line = np.zeros(points_z)
	else: print("Error!")

	line1 = 0
	line2 = 0
	for k in range(points_z):
		for j in range(points_y):
			for i in range(points_x):
				if (x[line1] <= xr+3.*dx/4. and x[line1] >= xl-3.*dx/4.):
					if (y[line1] <= yr+3.*dy/4. and y[line1] >= yl-3.*dy/4.):
						if (z[line1] <= zr+3.*dz/4. and z[line1] >= zl-3.*dz/4.):
							values_line[line2] = A[line1]

							if (x_input == "lim"):  points_line[line2] = x[line1]
							elif (y_input == "lim"): points_line[line2] = y[line1]
							elif (z_input == "lim"): points_line[line2] = z[line1]

							line2 += 1



				if (x[line1] <= yr+3.*dx/4.-dx and x[line1] >= yl-3.*dx/4.-dx):
					if (y[line1] <= yr+3.*dy/4.-dx and y[line1] >= yl-3.*dy/4.-dx):
						if (z[line1] <= zr+3.*dz/4.-dx and z[line1] >= zl-3.*dz/4.-dx):
							print(f,i,j,k)
							print(values_grid[i,j-1,k],values_grid[i,j,k])
							print(values_grid[i,j-1,k-1],values_grid[i,j,k-1])
							print("-----")


				line1 += 1 	

	plt.plot(points_line,values_line,color=np.random.rand(3,),marker="x",label=f)

plt.legend(loc="best")
plt.show()


### GRID ANALYSIS

###	# cell data
###	grid = pv.UniformGrid()
###	grid.dimensions = np.array(values_grid.shape) + 1
###	grid.origin = (x[0],y[0],z[0])
###	grid.spacing = (dx,dy,dz)
####	grid.cell_data["values"] = values_grid.flatten(order="F")
###	grid.cell_data["values"] = A

##	# point data
##	grid = pv.UniformGrid()
##	grid.dimensions = np.array(values_grid.shape)
##	grid.origin = (x[0],y[0],z[0])
##	grid.spacing = (dx,dy,dz)
####	grid.point_data["values"] = values_grid.flatten(order="F")
##	grid.point_data["values"] = A

###	grid.plot(show_edges=True)
##	

##	a = [xl,yl,zl]
##	b = [xr,yr,zr]
##	line = pv.Line(a,b)
##	
##	arr=grid.plot_over_line(a, b, resolution=points_x)
##	

	
