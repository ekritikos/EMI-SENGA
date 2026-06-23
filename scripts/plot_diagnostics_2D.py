import numpy as np
import matplotlib.pyplot as plt
import sys
from matplotlib import cm

filename=sys.argv[1]

Nx, Ny, Nz = np.loadtxt("cont.dat",unpack=True,skiprows=10,max_rows=1,dtype=int)

NPx, NPy, NPz = np.loadtxt("cont.dat",unpack=True,skiprows=13,max_rows=1,dtype=int)

px = int(Nx/NPx)+5+5
py = int(Ny/NPy)+5+5

y, x, z = np.loadtxt(filename,unpack=True)

X = np.reshape(x,(px,py))
Y = np.reshape(y,(px,py))
Z = np.reshape(z,(px,py))

fig = plt.figure()
ax = fig.add_subplot(111, projection='3d')

ax.plot_surface(X, Y, Z,cmap=cm.plasma)#,linewidth=0, antialiased=False)

ax.set_xlabel('X Label')
ax.set_ylabel('Y Label')
ax.set_zlabel('Z Label')


print("Max value = ",max(z))
print("Min value = ",min(z))
plt.show()

