import numpy as np
import matplotlib.pyplot as plt

Nprocs = 5
x = []
qden = []

for i in range(5):
	x_temp, qden_temp = np.loadtxt("qden00000"+str(i)+".res",unpack=True,skiprows=402,max_rows=200)
	
	for j in range(len(x_temp)):
		x.append(x_temp[j])
		qden.append(qden_temp[j])


gridsize = len(x)
A = np.zeros(shape=(gridsize,gridsize),dtype='d')
epsilon = 8.8541878128*10**(-12)
b = -np.array(qden)/epsilon
    
dx = x[1]-x[0]
    
# discretized differential operator
for i in range(1,gridsize-1):
	A[i,i-1] = A[i,i+1] = 1.0/dx**2
	A[i,i] = -2.0/dx**2
    
# boundary conditions
A[0,0] = A[-1,-1] = 1
b[0] = b[-1] = 0.0
    
       
phi = np.linalg.tensorsolve(A,b)
    
elf = -np.gradient(phi)/dx
    
with open('pot_log.dat', 'w') as fo:
	print("grid qden potf", file=fo)
	for i in range(len(phi)):
		print(x[i],qden[i],phi[i],elf[i],file=fo)


plt.plot(x,elf)
plt.show()
