import magpylib as magpy
import numpy as np
import matplotlib.pyplot as plt
import sys

Lx              = 1.0E-2	# m (Domain length in x direction)
Ly		= 0.74E-2	# m (Domain length in y direction)
Ny              = 370		# - (Numper of points in the direction perpendicular of the magnet)
Bm  		= 1.0  		# T (Magnetization strength of magnet)
Dm		= Ly 	# m (Diameter of magnet)
Lm              = Ly	# m (Length of magnet)
P 		= 0.0 #1.0E-5	# m (Distance from magnet to start measuring the magnetic potential)

#   magnet    P point
#   ####     ^ |                |
#   ####     Ly|                |
#   ####     v |<----- Lx ----->|

# ---------------------------------


# --------- check input values ---------
contLx, contLy, contLz = np.loadtxt("cont.dat",unpack=True,skiprows=7,max_rows=1,dtype=str)
contLx = float(contLx.replace('D', 'E'))
contLy = float(contLy.replace('D', 'E'))
contNx, contNy, contNz = np.loadtxt("cont.dat",unpack=True,skiprows=10,max_rows=1,dtype=int)

if(abs(contLx-Lx) > 1E-6):
	print("Error 1! Check cont.dat file.")
	#print("Error 1. Exiting...")
	#sys.exit()
if(abs(contLy-Ly) > 1E-6):
	print("Error 2! Check cont.dat file.")
	#print("Error 2. Exiting...")
	#sys.exit()
if(contNy != Ny):
	print("Error 3! Check cont.dat file.")
	#print("Error 3. Exiting...")
	#sys.exit()
	
# --------------------------------------	


source = magpy.magnet.Cylinder(magnetization=(Bm*1000.0,0,0), 
                                 dimension=(Dm*1000.0,Lm*1000.0), 
                                  position=(0-Lm*1000.0/2.0-0.1,0,0))
                                  
#source = magpy.magnet.Cuboid(magnetization=(Bm*1000.0,0,0), 
#                                 dimension=(Dm*1000.0,Lm*1000.0,Dm*1000.0), 
#                                  position=(0-Lm*1000.0/2.0-0.1,0,0))                                

y = []
Psi = []
H0x = []
H0y = []
H0z = []
H1x = []
H1y = []
H1z = []

dy = Ly/(float(Ny))
for i in range(1,Ny+1):
	index = i-Ny/2
	ypos = index*dy
	y.append(ypos)

	observer0 = (P*1000.0,ypos*1000.0,0)
	H0 = source.getH(observer0)*1000.0
	H0x.append(H0[0])
	H0y.append(H0[1])
	H0z.append(H0[2])
	
	observer1 = ((P+Lx)*1000.0,ypos*1000.0,0)
	H1 = source.getH(observer1)*1000.0
	H1x.append(H1[0])
	H1y.append(H1[1])
	H1z.append(H1[2])

	Psi.append((H0[0]-H1[0])*Lx)

with open("input_mag_pot.dat", 'w') as f:
	print("dy","Psi",file=f)
	for i in range(len(Psi)):
		print(dy*i,Psi[i],file=f)

plt.plot(y,Psi,color="black",marker="x")
plt.ylabel("Potential [A]")
plt.xlabel("x [m]")
plt.grid(color="lightgray")

#magpy.show(source)

#plt.plot(y,H1x,label="H1x",color="red")
#plt.plot(y,H1y,label="H1y",color="blue")
#plt.plot(y,H1z,label="H1z",color="green")
#plt.ylabel("H [A/m]")
#plt.xlabel("x [m]")
#plt.grid(color="lightgray")
#plt.legend(loc="best")


plt.show()

