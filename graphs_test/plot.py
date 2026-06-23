import numpy as np
import matplotlib.pyplot as plt

header = np.loadtxt("log.dat",delimiter=",",max_rows=1,dtype=str)

data = np.loadtxt("log.dat",delimiter=",",skiprows=1)

Yorder = {
    "yf01":   "CH4",
    "yf02":   "O2",
    "yf03":   "CO2",
    "yf04":   "H2O",
    "yf05":   "H2",
    "yf06":   "O",
    "yf07":   "OH",
    "yf08":   "H",
    "yf09":   "HO2",
    "yf10":   "H2O2",
    "yf11":   "CO",
    "yf12":   "CH2O",
    "yf13":   "HCO",
    "yf14":   "CH3",
    "yf15":   "CH3O",
    "yf16":   "CH2",
    "yf17":   "CH2(S)",
    "yf18":   "C",
    "yf19":   "CH",
    "yf20":   "CH3OH",
    "yf21":   "CH2OH",
    "yf22":   "CHO+",
    "yf23":   "H3O+",
    "yf24":   "O2-",
    "yf25":   "E",
    "yf26":   "N2",
}

header_comp = np.loadtxt("log_comp.dat",delimiter=",",max_rows=1,dtype=str)
data_comp = np.loadtxt("log_comp.dat",delimiter=",",skiprows=1)

##########################################################################################################

sum_Y = [0.0]*len(data[:,0])

for i in range(1,len(header)):

	plt.plot(data_comp[:,0],data_comp[:,i],color="green",linewidth=3.5,linestyle="dotted",ms=4,label="SENGA input")
	plt.plot(data[:,0],data[:,i],color="blue",linewidth=1.5,ms=4,label="SENGA output")

	if ("uvel" in header[i]):
		plt.ylabel("$u$ [m/s]",fontsize=14)
		
	if ("temp" in header[i]):
		plt.ylabel("$T$ [K]",fontsize=14)
	
	if ("dens" in header[i]):
		plt.ylabel(r"$\rho$ [kg/m$^3$]",fontsize=14)

	if ("yf" in header[i]):
		plt.ylabel(Yorder[header[i]],fontsize=14)

	if ("pres" in header[i]):
		plt.ylabel("$P$ [Pa]",fontsize=14)

	if ("ener" in header[i]):
		plt.ylabel("$E$ [kJ/mol]",fontsize=14)

	plt.xlabel("x [m]",fontsize=14)

	plt.ticklabel_format(style='sci', axis='y', scilimits=(0,0), useOffset=False)
	plt.legend(loc="best")
	plt.grid(color='lightgrey')

	plt.savefig("graph_"+header[i]+".pdf",bbox_inches='tight')
	plt.clf()


