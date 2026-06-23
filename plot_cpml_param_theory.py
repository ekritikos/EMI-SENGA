import numpy as np
import matplotlib.pyplot as plt
import glob
import sys
from natsort import natsorted, ns
import pyvista as pv

x_input = "lim"

y_input = "half"

z_input = "half"

###m=3.0
###sigma_f=1.5
###k_max=7.0
###a_min=0.0
###a_max=0.05

m=3.0
sigma_f=0.75
k_max=7.0
a_min=0
a_max=0.05

ncells = 10
dt = 1.500000000000000E-12
e_0 = 8.8541878176203892E-12
m_0 = 1.2566370614359171E-6
dp = 1E-3

flag1 = sys.argv[1]   # "elec" or "mag"

flag2 = sys.argv[2]   # "left" or "right"

if flag2 == "left":
	rho_e = (np.linspace(ncells,1,ncells)-0.75)/ncells
	rho_m = (np.linspace(ncells,1,ncells)-0.25)/ncells
	x = np.linspace(-ncells+1,0,ncells)
if flag2 == "right":
	rho_e = (np.linspace(1,ncells,ncells)-0.75)/ncells
	rho_m = (np.linspace(1,ncells,ncells)-0.25)/ncells
	x = np.linspace(2,2+ncells,ncells)


if flag1 == "elec": rho = rho_e
if flag1 == "mag":  rho = rho_m

if flag1 == "elec": factor1 = 1.0
if flag1 == "mag":  factor1 = m_0/e_0

if flag1 == "elec": factor2 = e_0
if flag1 == "mag":  factor2 = m_0
##print((np.linspace(ncells,1,ncells)-0.75)/ncells)
##print((np.linspace(ncells,1,ncells)-0.25)/ncells)
##print("---------")
##print()
##print((np.linspace(ncells,1,ncells)-0.75)/ncells)
##[0.925 0.825 0.725 0.625 0.525 0.425 0.325 0.225 0.125 0.025]
##print((np.linspace(ncells,1,ncells)-0.25)/ncells)
##[0.975 0.875 0.775 0.675 0.575 0.475 0.375 0.275 0.175 0.075]
###python code
##print("elec: ", np.arange(ncells - 0.5, -0.5, -1.0))
##elec:  [9.5 8.5 7.5 6.5 5.5 4.5 3.5 2.5 1.5 0.5]
##print("mag:  ", np.arange(ncells - 1.0, 0, -1.0))
##mag:   [9. 8. 7. 6. 5. 4. 3. 2. 1.]

# _______________________________________________________________________ sigma _______________________________________________________________________

# find analytical value
sigma_max = sigma_f*(m+1)/(150*np.pi*dp)
sigma = factor1*sigma_max*(rho)**m
print(sigma)
if flag1 == "elec":
	sigma_fdtd_python = 40*((np.linspace(ncells,1,ncells)-0.5))**3/(10 + 1) ** 4
if flag1 == "mag":
	sigma_fdtd_python = 40*((np.linspace(ncells,1,ncells)))**3/(10 + 1) ** 4

m_T=3
sigma_Taflove_max = 0.75 * (0.8*(m_T+1)/(dp*(m_0/e_0)**0.5))
sigma_Taflove = sigma_Taflove_max * ( rho )**m_T
	
plt.plot(x,sigma,color="black",marker="+",markersize=5,label="analytical")
plt.plot(x,sigma_fdtd_python,color="green",marker="x",markersize=5,label="Python ref.")
plt.plot(x,sigma_Taflove,color="blue",marker="x",markersize=5,label="Taflove ref.")
plt.axvline(x=1)
plt.title("sigma")
plt.legend(loc="best")
plt.show()

# _______________________________________________________________________ kappa _______________________________________________________________________

# find analytical value
kappa = 1.0 + (k_max-1)*(rho)**m

k_max_T = 15.0
kappa_Taflove =  1.0+(k_max_T-1.0)*rho**m_T

plt.plot(x,kappa,color="black",marker="+",markersize=5,label="analytical")
plt.plot(x,kappa_Taflove,color="blue",marker="x",markersize=5,label="Taflove ref.")
plt.axvline(x=1)
plt.title("kappa")
plt.legend(loc="best")
plt.show()

# _______________________________________________________________________ alpha _______________________________________________________________________

# find analytical value
alpha = factor1*(a_min + (a_max - a_min)*(1-rho))

a_max_T = 0.24
alpha_Taflove = a_max_T*(1-rho)

plt.plot(x,alpha,color="black",marker="+",markersize=5,label="analytical")
plt.plot(x,alpha_Taflove,color="blue",marker="x",markersize=5,label="Taflove ref.")
plt.axvline(x=1)
plt.title("alpha")
plt.legend(loc="best")
plt.show()

# _______________________________________________________________________ beta _______________________________________________________________________

# find analytical value
beta = np.exp(-(sigma/kappa+alpha)*dt/factor2)

beta_fdtd_python = np.exp(-(sigma_fdtd_python)*dt/factor2)

beta_Taflove = np.exp(-(sigma_Taflove/kappa_Taflove+alpha_Taflove)*dt/e_0)

plt.plot(x,beta,color="black",marker="+",markersize=5,label="analytical")
plt.plot(x,beta_fdtd_python,color="green",marker="x",markersize=5,label="Python ref.")
plt.plot(x,beta_Taflove,color="blue",marker="x",markersize=5,label="Taflove ref.")
plt.axvline(x=1)
plt.title("beta")
plt.legend(loc="best")
plt.show()

# _______________________________________________________________________ gamma _______________________________________________________________________

####values from fdtd python
###gamma = sigma/(sigma)*(beta-1)

# find analytical value
gamma = sigma/(sigma*kappa+alpha*kappa**2.0)*(beta-1)

gamma_fdtd_python = sigma_fdtd_python/(sigma_fdtd_python)*(beta-1)

gamma_Taflove = sigma_Taflove/(sigma_Taflove+alpha_Taflove*kappa_Taflove)*(beta_Taflove-1)/kappa_Taflove

plt.plot(x,gamma,color="black",marker="+",markersize=5,label="analytical")
plt.plot(x,gamma_fdtd_python,color="green",marker="x",markersize=5,label="Python ref.")
plt.plot(x,gamma_Taflove,color="blue",marker="x",markersize=5,label="Taflove ref.")
plt.axvline(x=1)
plt.title("gamma")
plt.legend(loc="best")
plt.show()



for i in range(ncells):
	print(i,"\t",sigma[i],"\t",alpha[i],"\t",kappa[i],"\t",beta[i],"\t",gamma[i])












































############ PLOT FOR ALL GRID POINTS:
##########import numpy as np
##########import matplotlib.pyplot as plt
##########import glob
##########import sys
##########from natsort import natsorted, ns
##########import pyvista as pv

##########filename = "dataa5000.csv"


##########x_input = "lim"

##########y_input = "half"

##########z_input = "half"

##########m=3.0
##########sigma_f=1.5
##########k_max=7.0
##########a_min=0.0
##########a_max=0.05

##########cpml_region = 5

##########dt = 1.6600000000000000E-012

##########e_0 = 8.8541878176203892E-12

##########m_0 = 1.2566370614359171E-6




########### extract x, y and z limits

##########x,y,z = np.loadtxt(filename,skiprows=1,delimiter=',',unpack=True,usecols=(0,1,2))

##########print()
##########print("x ∈ [",x.min(),",",x.max(),"]")
##########print("y ∈ [",y.min(),",",y.max(),"]")
##########print("z ∈ [",z.min(),",",z.max(),"]")
##########print()


##########if (x_input == "half"): 
##########	xl  = (x.min()+x.max())/2.
##########	xr  = (x.min()+x.max())/2.
##########elif(x_input == "lim"): 
##########	xl  = x.min()
##########	xr  = x.max()
##########else:
##########	print("Error!"); sys.exit()
##########	
##########if (y_input == "half"): 
##########	yl  = (y.min()+y.max())/2.
##########	yr  = (y.min()+y.max())/2.
##########elif(y_input == "lim"): 
##########	yl  = y.min()
##########	yr  = y.max()
##########else:
##########	print("Error!"); sys.exit()

##########if (z_input == "half"): 
##########	zl  = (z.min()+z.max())/2.
##########	zr  = (z.min()+z.max())/2.
##########elif(z_input == "lim"): 
##########	zl  = z.min()
##########	zr  = z.max()
##########else:
##########	print("Error!"); sys.exit()


##########points_x = np.unique(x).size
##########points_y = np.unique(y).size
##########points_z = np.unique(z).size

##########dx = x[1]-x[0]
##########dy = y[points_x]-y[0]
##########dz = z[points_x*points_y]-z[0]


########### _______________________________________________________________________ sigma _______________________________________________________________________
##########column_for_data = 3
##########A = np.loadtxt(filename,skiprows=1,delimiter=',',unpack=True,usecols=column_for_data)

##########values_grid = np.zeros((points_x,points_y,points_z))
##########	
##########line = 0
##########for k in range(points_z):
##########	for j in range(points_y):
##########		for i in range(points_x):
##########			values_grid[i,j,k] = A[line]
##########			line += 1


##########if (x_input == "lim"): 
##########	values_line = np.zeros(points_x)
##########	points_line = np.zeros(points_x)
##########elif (y_input == "lim"): 
##########	values_line = np.zeros(points_y)
##########	points_line = np.zeros(points_y)
##########elif (z_input == "lim"): 
##########	values_line = np.zeros(points_z)
##########	points_line = np.zeros(points_z)
##########else: print("Error!")

##########line1 = 0
##########line2 = 0
##########for k in range(points_z):
##########	for j in range(points_y):
##########		for i in range(points_x):
##########			if (x[line1] <= xr+3.*dx/4. and x[line1] >= xl-3.*dx/4.):
##########				if (y[line1] <= yr+3.*dy/4. and y[line1] >= yl-3.*dy/4.):
##########					if (z[line1] <= zr+3.*dz/4. and z[line1] >= zl-3.*dz/4.):
##########						values_line[line2] = A[line1]

##########						if (x_input == "lim"):  points_line[line2] = x[line1]
##########						elif (y_input == "lim"): points_line[line2] = y[line1]
##########						elif (z_input == "lim"): points_line[line2] = z[line1]

##########						line2 += 1

##########			line1 += 1 	

##########plt.plot(points_line,values_line,color="black",marker="x",markersize=16,label="SENGA")



########### find analytical value

##########sigma = np.zeros(points_line.size)
##########dp = 0.005

##########sigma_max = sigma_f*(m+1)/(150*np.pi*dp)
##########ncells = cpml_region

##########rho_e = (np.linspace(ncells,1,ncells)-0.75)/ncells
##########rho_m = (np.linspace(ncells,1,ncells)-0.25)/ncells

##########sigma = sigma_max*(rho_e)**m

##########plt.plot(np.linspace(-ncells+1,0,ncells),sigma,color="red",marker="+",markersize=16,label="analytical")

##########plt.axvline(x=1)

##########plt.legend(loc="best")
##########plt.show()





########### _______________________________________________________________________ kappa _______________________________________________________________________
##########column_for_data = 4
##########A = np.loadtxt(filename,skiprows=1,delimiter=',',unpack=True,usecols=column_for_data)

##########values_grid = np.zeros((points_x,points_y,points_z))
##########	
##########line = 0
##########for k in range(points_z):
##########	for j in range(points_y):
##########		for i in range(points_x):
##########			values_grid[i,j,k] = A[line]
##########			line += 1


##########if (x_input == "lim"): 
##########	values_line = np.zeros(points_x)
##########	points_line = np.zeros(points_x)
##########elif (y_input == "lim"): 
##########	values_line = np.zeros(points_y)
##########	points_line = np.zeros(points_y)
##########elif (z_input == "lim"): 
##########	values_line = np.zeros(points_z)
##########	points_line = np.zeros(points_z)
##########else: print("Error!")

##########line1 = 0
##########line2 = 0
##########for k in range(points_z):
##########	for j in range(points_y):
##########		for i in range(points_x):
##########			if (x[line1] <= xr+3.*dx/4. and x[line1] >= xl-3.*dx/4.):
##########				if (y[line1] <= yr+3.*dy/4. and y[line1] >= yl-3.*dy/4.):
##########					if (z[line1] <= zr+3.*dz/4. and z[line1] >= zl-3.*dz/4.):
##########						values_line[line2] = A[line1]

##########						if (x_input == "lim"):  points_line[line2] = x[line1]
##########						elif (y_input == "lim"): points_line[line2] = y[line1]
##########						elif (z_input == "lim"): points_line[line2] = z[line1]

##########						line2 += 1

##########			line1 += 1 	

##########plt.plot(points_line,values_line,color="black",marker="x",markersize=16,label="SENGA")



########### find analytical value

##########kappa = np.zeros(points_line.size)
##########dp = 0.005

##########ncells = cpml_region

##########rho_e = (np.linspace(ncells,1,ncells)-0.75)/ncells
##########rho_m = (np.linspace(ncells,1,ncells)-0.25)/ncells

##########kappa = 1.0 + (k_max-1)*(rho_e)**m


##########plt.plot(np.linspace(-ncells+1,0,ncells),kappa,color="red",marker="+",markersize=16,label="analytical")

##########plt.axvline(x=1)

##########plt.legend(loc="best")
##########plt.show()






########### _______________________________________________________________________ gamma _______________________________________________________________________
##########column_for_data = 5
##########A = np.loadtxt(filename,skiprows=1,delimiter=',',unpack=True,usecols=column_for_data)

##########values_grid = np.zeros((points_x,points_y,points_z))
##########	
##########line = 0
##########for k in range(points_z):
##########	for j in range(points_y):
##########		for i in range(points_x):
##########			values_grid[i,j,k] = A[line]
##########			line += 1


##########if (x_input == "lim"): 
##########	values_line = np.zeros(points_x)
##########	points_line = np.zeros(points_x)
##########elif (y_input == "lim"): 
##########	values_line = np.zeros(points_y)
##########	points_line = np.zeros(points_y)
##########elif (z_input == "lim"): 
##########	values_line = np.zeros(points_z)
##########	points_line = np.zeros(points_z)
##########else: print("Error!")

##########line1 = 0
##########line2 = 0
##########for k in range(points_z):
##########	for j in range(points_y):
##########		for i in range(points_x):
##########			if (x[line1] <= xr+3.*dx/4. and x[line1] >= xl-3.*dx/4.):
##########				if (y[line1] <= yr+3.*dy/4. and y[line1] >= yl-3.*dy/4.):
##########					if (z[line1] <= zr+3.*dz/4. and z[line1] >= zl-3.*dz/4.):
##########						values_line[line2] = A[line1]

##########						if (x_input == "lim"):  points_line[line2] = x[line1]
##########						elif (y_input == "lim"): points_line[line2] = y[line1]
##########						elif (z_input == "lim"): points_line[line2] = z[line1]

##########						line2 += 1

##########			line1 += 1 	

##########plt.plot(points_line,values_line,color="black",marker="x",markersize=16,label="SENGA")



########### find analytical value
##########dp = 0.005
##########ncells = cpml_region

##########rho_e = (np.linspace(ncells,1,ncells)-0.75)/ncells
##########rho_m = (np.linspace(ncells,1,ncells)-0.25)/ncells

##########sigma = np.zeros(points_line.size)
##########sigma_max = sigma_f*(m+1)/(150*np.pi*dp)
##########sigma = sigma_max*(rho_e)**m


##########kappa = np.zeros(points_line.size)
##########kappa = 1.0 + (k_max-1)*(rho_e)**m

##########alpha = a_min + (a_max - a_min)*(1-rho_e)


##########gamma = np.exp(-(sigma/kappa+alpha)*dt/e_0)
##########beta = sigma/(dp*(sigma*kappa+alpha*kappa**2.0))*(gamma-1)

##########plt.plot(np.linspace(-ncells+1,0,ncells),gamma,color="red",marker="+",markersize=16,label="analytical")

##########plt.axvline(x=1)

##########plt.legend(loc="best")
##########plt.show()







########### _______________________________________________________________________ beta _______________________________________________________________________
##########column_for_data = 6
##########A = np.loadtxt(filename,skiprows=1,delimiter=',',unpack=True,usecols=column_for_data)

##########values_grid = np.zeros((points_x,points_y,points_z))
##########	
##########line = 0
##########for k in range(points_z):
##########	for j in range(points_y):
##########		for i in range(points_x):
##########			values_grid[i,j,k] = A[line]
##########			line += 1


##########if (x_input == "lim"): 
##########	values_line = np.zeros(points_x)
##########	points_line = np.zeros(points_x)
##########elif (y_input == "lim"): 
##########	values_line = np.zeros(points_y)
##########	points_line = np.zeros(points_y)
##########elif (z_input == "lim"): 
##########	values_line = np.zeros(points_z)
##########	points_line = np.zeros(points_z)
##########else: print("Error!")

##########line1 = 0
##########line2 = 0
##########for k in range(points_z):
##########	for j in range(points_y):
##########		for i in range(points_x):
##########			if (x[line1] <= xr+3.*dx/4. and x[line1] >= xl-3.*dx/4.):
##########				if (y[line1] <= yr+3.*dy/4. and y[line1] >= yl-3.*dy/4.):
##########					if (z[line1] <= zr+3.*dz/4. and z[line1] >= zl-3.*dz/4.):
##########						values_line[line2] = A[line1]

##########						if (x_input == "lim"):  points_line[line2] = x[line1]
##########						elif (y_input == "lim"): points_line[line2] = y[line1]
##########						elif (z_input == "lim"): points_line[line2] = z[line1]

##########						line2 += 1

##########			line1 += 1 	

##########plt.plot(points_line,values_line,color="black",marker="x",markersize=16,label="SENGA")



########### find analytical value
##########dp = 0.005
##########ncells = cpml_region

##########rho_e = (np.linspace(ncells,1,ncells)-0.75)/ncells
##########rho_m = (np.linspace(ncells,1,ncells)-0.25)/ncells

##########sigma = np.zeros(points_line.size)
##########sigma_max = sigma_f*(m+1)/(150*np.pi*dp)
##########sigma = sigma_max*(rho_e)**m


##########kappa = np.zeros(points_line.size)
##########kappa = 1.0 + (k_max-1)*(rho_e)**m

##########alpha = a_min + (a_max - a_min)*(1-rho_e)


##########gamma = np.exp(-(sigma/kappa+alpha)*dt/e_0)
##########beta = sigma/(dp*(sigma*kappa+alpha*kappa**2.0))*(gamma-1)

##########plt.plot(np.linspace(-ncells+1,0,ncells),beta,color="red",marker="+",markersize=16,label="analytical")

##########plt.axvline(x=1)

##########plt.legend(loc="best")
##########plt.show()














