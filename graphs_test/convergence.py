import sys

filepath = sys.argv[1] # name of file and path

number_of_lines = 2

x=[[] for i in range(number_of_lines)]
y=[[] for i in range(number_of_lines)]

files = [
"temp",
"dens",
"ener",
"pres",
"uvel",
"yf01",
"yf02",
"yf03",
"yf04",
"yf05",
"yf06",
"yf07",
"yf08",
"yf09",
"yf10",
"yf11",
"yf12",
"yf13",
"yf14",
"yf15",
"yf16"
]

print("param\tmax diff\tmin diff\tmax val diff")

for f in files:

	filename = filepath+'/'+f+'000000.res'

	first_line = 1
	n_lines = 0
	for line in reversed(list(open(filename,"r"))):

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

	diff = [0.0 for i in range(len(x[0]))]

	for i in range(len(x[0])):
		diff[i] = abs((y[0][i] - y[1][i])/y[0][i])
		
	max_diff = max(diff)
	ave_diff = sum(diff)/len(diff)

	index_max_val = y[0].index(max(y[0]))
	diff_val = abs((y[0][index_max_val] - y[1][index_max_val])/y[0][index_max_val])
	
	print(f+"\t"+"{:.2E}".format(max_diff)
	       +"\t"+"{:.2E}".format(ave_diff)
	       +"\t"+"{:.2E}".format(diff_val))
	
	
	

