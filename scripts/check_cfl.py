import numpy as np
import sys

#######################################
#dx=dy=dz=float(sys.argv[1])
#dt=float(sys.argv[2])

global_dx=float(sys.argv[1])
nodes=float(sys.argv[2])
dx=dy=dz=global_dx/(nodes-1)
dt=float(sys.argv[3])

c_0=299792458.0
#######################################

print("dx = ", dx)
print("dt = ", dt)

print("")
print("")

dx2=1./(dx*dx)
dy2=1./(dy*dy)
dz2=1./(dz*dz)

if (dt != 0.0):
	CFL = (np.sqrt(dx2+dy2+dz2))*c_0*dt
	print("CFL = ", CFL)

dt_max = 1./(c_0*np.sqrt(dx2+dy2+dz2))
print("dt_max = ", dt_max)


