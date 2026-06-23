import numpy as np
import matplotlib.pyplot as plt
import glob
import sys
from natsort import natsorted, ns

filename = "dataa*.csv"

dat_files=glob.glob(filename)
dat_files=natsorted(dat_files, key=lambda y: y.lower())

# extract limits from first file
Nx,Ny,Nz,Ex,Ey,Ez,Bx,By,Bz = np.loadtxt(dat_files[0],skiprows=1,delimiter=',',unpack=True)

dx       = Nx[1]-Nx[0]
ylim     = (Ny.min()+Ny.max())/2.
zlim     = (Nz.min()+Nz.max())/2.
points   = np.unique(Nx).size



N = np.zeros(points)
Y = np.zeros(points)

filenumber = 0
for f in dat_files:
	Nx,Ny,Nz,Ex,Ey,Ez,Bx,By,Bz = np.loadtxt(f,skiprows=1,delimiter=',',unpack=True)

	j = 0
	for i in range(len(Nx)):
		if (Ny[i] <= ylim+3.*dx/4. and Ny[i] >= ylim-3.*dx/4.):
			if (Nz[i] <= zlim+3.*dx/4. and Nz[i] >= zlim-3.*dx/4.):
				N[j] = Nx[i]
				Y[j] = Ez[i]
				j += 1


	plt.axvline(x=dx-dx/2)
	plt.axvline(x=51*dx+dx/2)
#	plt.ylim(-0.2,0.2)
#	plt.xlim(-1,52)
	plt.title(filenumber)
	plt.grid(color='lightgrey', which="both")
	plt.plot(N,Y,color="black",linewidth=1,marker='x')
	plt.savefig("graphs/graph_"+str(filenumber), bbox_inches = 'tight')
	filenumber += 1
	plt.clf()
