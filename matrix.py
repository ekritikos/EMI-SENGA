import numpy as np
import csv
import scipy
import matplotlib.pyplot as plt
import glob
import sys

def matrix(f):

	flag_csv = 0
	with open(f) as fp:
		if ',' in fp.readline():
			flag_csv = 1

	with open(f) as fp:
		if (flag_csv==1):
			reader = csv.reader(fp, delimiter=",")
			
			# next(reader, None)  # skip the headers
			data = [row for row in reader]

			for row in data:
				del row[0]
			for row in data:
				del row[-1]

			data = np.array(data)
			data = data.astype(float)

		else:
			data = np.loadtxt(fp,dtype=float)
				
	print(data.shape)
	return data


def diag_dom(X):
	D = np.diag(np.abs(X)) # Find diagonal coefficients
	S = np.sum(np.abs(X), axis=1) - D # Find row sum without diagonal
	if np.all(D >= S):
		print('matrix is diagonally dominant')
	else:
		print('NOT diagonally dominant')
#		sys.exit()
	return

def check_symmetric(a, rtol=1e-03, atol=1e-04):
	if not np.allclose(a, a.T, rtol=rtol, atol=atol):
		print('NOT symmetric')
	else:
		print('Symmetric')
	return 

def is_pos_def(x):

	if not np.all(np.linalg.eigvals(x) > 0):
		print('NOT positive definite')
	else:
		print('Positive definite')
	return 
	
def bandwidth_of_matrix(x):
	
	l,h = scipy.linalg.bandwidth(x)
	
	print("lower bandwith: ",l)
	print("upper bandwith: ",h)
	

finput = sys.argv[1]

if "*" not in finput:
	finput = finput+"*"

files = glob.glob(finput)

files.sort()

check_flag = 1
if len(sys.argv) < 3:
	check_flag = 0

N_f = len(files)
fig, axs = plt.subplots(N_f, N_f, sharex=True, sharey=True)

plt.subplots_adjust(wspace=0., hspace=0.0)

counter = 0
for f in files:
	A = matrix(f)

	if (check_flag):
		check_symmetric(A)
		diag_dom(A)
		is_pos_def(A)
		bandwidth_of_matrix(A)
	
	if (N_f == 1): axs.spy(scipy.sparse.csr_matrix(A),markersize=1,color="black")
	else: axs[counter, counter].spy(scipy.sparse.csr_matrix(A),markersize=1,color="black")
	counter += 1

for i in range(N_f):
	for j in range(N_f):
		if (i != j):
			fig.delaxes(axs[i][j])
			
plt.show()

