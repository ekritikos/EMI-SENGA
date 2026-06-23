import numpy as np
import matplotlib.pyplot as plt
import glob
import sys
from natsort import natsorted, ns
import pyvista as pv
from multiprocessing import Pool
import os.path


def process_file(f0):
	print("Processing file: ",f0)

	nxproc, nyproc, nzproc = np.loadtxt(f0,skiprows=0,max_rows=1,delimiter=',',unpack=True,usecols=(0,1,2),dtype=int)
	ixproc, iyproc, izproc = np.loadtxt(f0,skiprows=1,max_rows=1,delimiter=',',unpack=True,usecols=(0,1,2),dtype=int)
	xoffst, yoffst, zoffst = np.loadtxt(f0,skiprows=2,max_rows=1,delimiter=',',unpack=True,usecols=(0,1,2),dtype=int)

	# total number of procs
	nprocs = nxproc*nyproc*nzproc

	# NOTE! preffix and suffix should be changed if the filename format changes (here for lemf000000_000001.csv)
	file_preffix = f0[:4]
	file_suffix = f0[10:]

	for i in range(nprocs):
		f = file_preffix+str(i).zfill(6)+file_suffix
		x_p, y_p, z_p = np.loadtxt(f,skiprows=4,delimiter=',',unpack=True,usecols=(0,1,2),dtype=int)
#		ex_p, ey_p, ez_p, hx_p, hy_p, hz_p = np.loadtxt(f,skiprows=4,delimiter=',',unpack=True,usecols=(3,4,5,6,7,8))

		ex_p,ey_p,ez_p,hx_p,hy_p,hz_p,epsilon_p,mu_p,sigma_p,c01_p,c02_p,c03_p,c04_p,c05_p,c06_p,c08_p,c10_p,c12_p = \
		             np.loadtxt(f,skiprows=4,delimiter=',',unpack=True,usecols=(3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20))

		if i == 0:
			x  = x_p
			y  = y_p
			z  = z_p
			ex = ex_p
			ey = ey_p
			ez = ez_p
			hx = hx_p
			hy = hy_p
			hz = hz_p
			
			epsilon = epsilon_p
			mu = mu_p
			sigma = sigma_p
			c01 = c01_p
			c02 = c02_p
			c03 = c03_p
			c04 = c04_p
			c05 = c05_p
			c06 = c06_p
			c08 = c08_p
			c10 = c10_p
			c12 = c12_p
		else:
			x  = np.append(x,x_p)
			y  = np.append(y,y_p)
			z  = np.append(z,z_p)
			ex = np.append(ex,ex_p)
			ey = np.append(ey,ey_p)
			ez = np.append(ez,ez_p)
			hx = np.append(hx,hx_p)
			hy = np.append(hy,hy_p)
			hz = np.append(hz,hz_p)

			epsilon = np.append(epsilon,epsilon_p)
			mu = np.append(mu,mu_p)
			sigma = np.append(sigma,sigma_p)
			c01 = np.append(c01,c01_p)
			c02 = np.append(c02,c02_p)
			c03 = np.append(c03,c03_p)
			c04 = np.append(c04,c04_p)
			c05 = np.append(c05,c05_p)
			c06 = np.append(c06,c06_p)
			c08 = np.append(c08,c08_p)
			c10 = np.append(c10,c10_p)
			c12 = np.append(c12,c12_p)

	# sort by z then by y then by x
	indeces = np.lexsort((x,y,z))

	x  = x[indeces]
	y  = y[indeces]
	z  = z[indeces]
	ex = ex[indeces]
	ey = ey[indeces]
	ez = ez[indeces]
	hx = hx[indeces]
	hy = hy[indeces]
	hz = hz[indeces]
			
	epsilon = epsilon[indeces]
	mu = mu[indeces]
	sigma = sigma[indeces]
	c01 = c01[indeces]
	c02 = c02[indeces]
	c03 = c03[indeces]
	c04 = c04[indeces]
	c05 = c05[indeces]
	c06 = c06[indeces]
	c08 = c08[indeces]
	c10 = c10[indeces]
	c12 = c12[indeces]
	
			
	points_x = np.unique(x).size
	points_y = np.unique(y).size
	points_z = np.unique(z).size
	
	dx = x[1]-x[0]
	dy = y[points_x]-y[0]
	dz = z[points_x*points_y]-z[0]

	values_grid = np.zeros((points_x,points_y,points_z))

	grid = pv.UniformGrid()
	grid.dimensions = np.array(values_grid.shape)
	grid.origin = (x[0],y[0],z[0])
	grid.spacing = (dx,dy,dz)
	grid.point_data["ex"] = ex
	grid.point_data["ey"] = ey
	grid.point_data["ez"] = ez
	grid.point_data["hx"] = hx
	grid.point_data["hy"] = hy
	grid.point_data["hz"] = hz

	grid.point_data["Gx"] = x
	grid.point_data["Gy"] = y
	grid.point_data["Gz"] = z
	grid.point_data["epsilon"] = epsilon
	grid.point_data["mu"] = mu
	grid.point_data["sigma"] = sigma
	grid.point_data["c01"] = c01
	grid.point_data["c02"] = c02
	grid.point_data["c03"] = c03
	grid.point_data["c04"] = c04
	grid.point_data["c05"] = c05
	grid.point_data["c06"] = c06
	grid.point_data["c08"] = c08
	grid.point_data["c10"] = c10
	grid.point_data["c12"] = c12


#	grid = grid.point_data_to_cell_data()

	output_filename = file_preffix.replace("lemf","emf_view")+file_suffix.replace(".csv",".vtk")

	grid.save(output_filename)

if __name__ == '__main__':

	multi_proc = 1

	filename = "lemf000000_*.csv"

	filename_1proc = "lemf000000_009999.csv"

	if (multi_proc):
		dat_files=glob.glob(filename)
		dat_files=natsorted(dat_files, key=lambda y: y.lower())

		pool = Pool()
		pool.map(process_file, dat_files)
	else:
		process_file(filename_1proc)
