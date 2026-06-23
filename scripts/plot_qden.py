from matplotlib.widgets import Slider, TextBox, Button
import matplotlib.pyplot as plt
import numpy as np
import glob
import sys

# ------------------------------------
# ------------------------------------
# ------------------------------------

if len(sys.argv) > 1:
	filenames = sys.argv[1]
else:
	filenames = "qden"
	
xl = -1
xr = -1
if len(sys.argv) > 2:
	xl = int(sys.argv[2])
	xr = int(sys.argv[3])
	
static_range = 0

plot_init = 1

def plotArg1():

    mwidth            =      1.5
    msize             =      8

    return {
        "linestyle"  : "solid",
        "linewidth"  : 1,        
#        "marker"     : marker,
#        "label"      : "",
        "zorder"     : 10,
#       "mfc"        : 'none',
#        "mew"        : mwidth,
        "color"      : "darkblue",
#        "mec"        : "darkblue",
#        "clip_on"    : False,
#        "markersize" : msize
        }

def plotArg2():

    mwidth            =      1.5
    msize             =      8

    return {
        "linestyle"  : "dashed",
        "linewidth"  : 1,        
#        "marker"     : marker,
#        "label"      : "",
        "zorder"     : 10,
#       "mfc"        : 'none',
#        "mew"        : mwidth,
        "color"      : "darkgreen",
#        "mec"        : "darkgreen",
#        "clip_on"    : False,
#        "markersize" : msize
        }

def plotArg25():

    mwidth            =      1.5
    msize             =      8

    return {
        "linestyle"  : "dotted",
        "linewidth"  : 1,        
#        "marker"     : marker,
#        "label"      : "",
        "zorder"     : 10,
#       "mfc"        : 'none',
#        "mew"        : mwidth,
        "color"      : "black",
#        "mec"        : "black",
#        "clip_on"    : False,
#        "markersize" : msize
        }
# ------------------------------------
# ------------------------------------
# ------------------------------------
	
def process(filenames):

	global x,Nprocs,Ntime,Nsize,qneg,qpos,qd25

	NA = 6.02214076*(10**(23))

	filenames = "dens*"
	filenames = glob.glob(filenames)
	filenames.sort()
	Nprocs = len(filenames)	
	flag_Nsize_init = 1
	for iproc in range(Nprocs):
		x_perproc = []
		y_perproc = []
		x_perproc_perdt = []
		y_perproc_perdt = []
		with open(filenames[iproc]) as f:
			for line in f:
				# if new line the data correspond to the next timestep
				if len(line.strip()) == 0:
					# save number of points
					Nsize = len(x_perproc_perdt)				
					if (flag_Nsize_init): 
						Nsize_init = Nsize
						flag_Nsize_init = 0
					if (Nsize == Nsize_init):
						x_perproc.append(x_perproc_perdt)
						y_perproc.append(y_perproc_perdt)				
					# reset per timestep arrays								
					x_perproc_perdt = []
					y_perproc_perdt = []							
				else:
					x_perproc_perdt_line, y_perproc_perdt_line = line.rstrip().split()
					x_perproc_perdt.append(float(x_perproc_perdt_line))
					try: # in cases where a number is written like -1.4046041-150 because it is too small
						y_perproc_perdt.append(float(y_perproc_perdt_line))
					except ValueError:
						y_perproc_perdt.append(0.0)				
		if (iproc == 0):
			Ntime = len(x_perproc)			
			# if first proc, allocate global arrays
			x = np.zeros((Ntime,Nprocs*Nsize))
			y = np.zeros((Ntime,Nprocs*Nsize))		
		for i in range(Ntime):
			for j in range(Nsize):
				x[i,iproc*Nsize+j] = x_perproc[i][j]
				y[i,iproc*Nsize+j] = y_perproc[i][j]	
	dens = y

	filenames = "yf22*"
	filenames = glob.glob(filenames)
	filenames.sort()
	Nprocs = len(filenames)	
	flag_Nsize_init = 1
	for iproc in range(Nprocs):
		x_perproc = []
		y_perproc = []
		x_perproc_perdt = []
		y_perproc_perdt = []
		with open(filenames[iproc]) as f:
			for line in f:
				# if new line the data correspond to the next timestep
				if len(line.strip()) == 0:
					# save number of points
					Nsize = len(x_perproc_perdt)				
					if (flag_Nsize_init): 
						Nsize_init = Nsize
						flag_Nsize_init = 0
					if (Nsize == Nsize_init):
						x_perproc.append(x_perproc_perdt)
						y_perproc.append(y_perproc_perdt)				
					# reset per timestep arrays								
					x_perproc_perdt = []
					y_perproc_perdt = []							
				else:
					x_perproc_perdt_line, y_perproc_perdt_line = line.rstrip().split()
					x_perproc_perdt.append(float(x_perproc_perdt_line))
					try: # in cases where a number is written like -1.4046041-150 because it is too small
						y_perproc_perdt.append(float(y_perproc_perdt_line))
					except ValueError:
						y_perproc_perdt.append(0.0)				
		if (iproc == 0):
			Ntime = len(x_perproc)			
			# if first proc, allocate global arrays
			x = np.zeros((Ntime,Nprocs*Nsize))
			y = np.zeros((Ntime,Nprocs*Nsize))		
		for i in range(Ntime):
			for j in range(Nsize):
				x[i,iproc*Nsize+j] = x_perproc[i][j]
				y[i,iproc*Nsize+j] = y_perproc[i][j]	
	MW = 2.9018E+01
	qd22 = y*dens*NA/(MW/1000.)
	
	
	filenames = "yf23*"
	filenames = glob.glob(filenames)
	filenames.sort()
	Nprocs = len(filenames)	
	flag_Nsize_init = 1
	for iproc in range(Nprocs):
		x_perproc = []
		y_perproc = []
		x_perproc_perdt = []
		y_perproc_perdt = []
		with open(filenames[iproc]) as f:
			for line in f:
				# if new line the data correspond to the next timestep
				if len(line.strip()) == 0:
					# save number of points
					Nsize = len(x_perproc_perdt)				
					if (flag_Nsize_init): 
						Nsize_init = Nsize
						flag_Nsize_init = 0
					if (Nsize == Nsize_init):
						x_perproc.append(x_perproc_perdt)
						y_perproc.append(y_perproc_perdt)				
					# reset per timestep arrays								
					x_perproc_perdt = []
					y_perproc_perdt = []							
				else:
					x_perproc_perdt_line, y_perproc_perdt_line = line.rstrip().split()
					x_perproc_perdt.append(float(x_perproc_perdt_line))
					try: # in cases where a number is written like -1.4046041-150 because it is too small
						y_perproc_perdt.append(float(y_perproc_perdt_line))
					except ValueError:
						y_perproc_perdt.append(0.0)				
		if (iproc == 0):
			Ntime = len(x_perproc)			
			# if first proc, allocate global arrays
			x = np.zeros((Ntime,Nprocs*Nsize))
			y = np.zeros((Ntime,Nprocs*Nsize))		
		for i in range(Ntime):
			for j in range(Nsize):
				x[i,iproc*Nsize+j] = x_perproc[i][j]
				y[i,iproc*Nsize+j] = y_perproc[i][j]	
	MW = 1.9023E+01
	qd23 = y*dens*NA/(MW/1000.)	


	filenames = "yf24*"
	filenames = glob.glob(filenames)
	filenames.sort()
	Nprocs = len(filenames)	
	flag_Nsize_init = 1
	for iproc in range(Nprocs):
		x_perproc = []
		y_perproc = []
		x_perproc_perdt = []
		y_perproc_perdt = []
		with open(filenames[iproc]) as f:
			for line in f:
				# if new line the data correspond to the next timestep
				if len(line.strip()) == 0:
					# save number of points
					Nsize = len(x_perproc_perdt)				
					if (flag_Nsize_init): 
						Nsize_init = Nsize
						flag_Nsize_init = 0
					if (Nsize == Nsize_init):
						x_perproc.append(x_perproc_perdt)
						y_perproc.append(y_perproc_perdt)				
					# reset per timestep arrays								
					x_perproc_perdt = []
					y_perproc_perdt = []							
				else:
					x_perproc_perdt_line, y_perproc_perdt_line = line.rstrip().split()
					x_perproc_perdt.append(float(x_perproc_perdt_line))
					try: # in cases where a number is written like -1.4046041-150 because it is too small
						y_perproc_perdt.append(float(y_perproc_perdt_line))
					except ValueError:
						y_perproc_perdt.append(0.0)				
		if (iproc == 0):
			Ntime = len(x_perproc)			
			# if first proc, allocate global arrays
			x = np.zeros((Ntime,Nprocs*Nsize))
			y = np.zeros((Ntime,Nprocs*Nsize))		
		for i in range(Ntime):
			for j in range(Nsize):
				x[i,iproc*Nsize+j] = x_perproc[i][j]
				y[i,iproc*Nsize+j] = y_perproc[i][j]	
	MW = 3.1999E+01
	qd24 = -y*dens*NA/(MW/1000.)	


	filenames = "yf25*"
	filenames = glob.glob(filenames)
	filenames.sort()
	Nprocs = len(filenames)	
	flag_Nsize_init = 1
	for iproc in range(Nprocs):
		x_perproc = []
		y_perproc = []
		x_perproc_perdt = []
		y_perproc_perdt = []
		with open(filenames[iproc]) as f:
			for line in f:
				# if new line the data correspond to the next timestep
				if len(line.strip()) == 0:
					# save number of points
					Nsize = len(x_perproc_perdt)				
					if (flag_Nsize_init): 
						Nsize_init = Nsize
						flag_Nsize_init = 0
					if (Nsize == Nsize_init):
						x_perproc.append(x_perproc_perdt)
						y_perproc.append(y_perproc_perdt)				
					# reset per timestep arrays								
					x_perproc_perdt = []
					y_perproc_perdt = []							
				else:
					x_perproc_perdt_line, y_perproc_perdt_line = line.rstrip().split()
					x_perproc_perdt.append(float(x_perproc_perdt_line))
					try: # in cases where a number is written like -1.4046041-150 because it is too small
						y_perproc_perdt.append(float(y_perproc_perdt_line))
					except ValueError:
						y_perproc_perdt.append(0.0)				
		if (iproc == 0):
			Ntime = len(x_perproc)			
			# if first proc, allocate global arrays
			x = np.zeros((Ntime,Nprocs*Nsize))
			y = np.zeros((Ntime,Nprocs*Nsize))		
		for i in range(Ntime):
			for j in range(Nsize):
				x[i,iproc*Nsize+j] = x_perproc[i][j]
				y[i,iproc*Nsize+j] = y_perproc[i][j]	
	MW = 5.4860E-04
	qd25 = -y*dens*NA/(MW/1000.)	
	
	qpos = qd22+qd23
	qneg = qd24+qd25
	
	qneg = -qneg
	
	qpos = qpos[:] - qpos[0]
	qneg = qneg[:] - qneg[0]
	qd25 = -(qd25[:] - qd25[0])

def plot(idx):
	ax.cla()
	ax.plot(x[idx],qpos[idx],**plotArg1())
	ax.plot(x[idx],qneg[idx],**plotArg2())	
	ax.plot(x[idx],qd25[idx],**plotArg25())		
	if (static_range):
		ax.set_xlim(np.amin(x),np.amax(x))
		ax.set_ylim(np.amin(y),np.amax(y))
	ax.grid(color="lightgray")

def update_graph(val):
	idx = int(sliderwave.val)
	plot(idx)
	fig.canvas.draw_idle()

def submit(val):
	idx = int(val)
	plot(idx)
	fig.canvas.draw_idle()
	sliderwave.set_val(idx)

def lastdt(text):
	idx = Ntime-1
	plot(idx)
	sliderwave.set_val(idx)
	fig.canvas.draw_idle()

def newfilename(text):
	process(text)
	plot(0)
	sliderwave.valmax = Ntime-1
	sliderwave.set_val(0)
	sliderwave.ax.set_xlim(0,sliderwave.valmax)
	fig.canvas.draw_idle()
	
def update(text):
	process(last_text)
	plot(Ntime-1)
	sliderwave.valmax = Ntime-1
	sliderwave.set_val(Ntime-1)
	sliderwave.ax.set_xlim(0,sliderwave.valmax)
	fig.canvas.draw_idle()

def widgets():
	global axwave,sliderwave,axtext1,text_box1,axtext2,text_box2,axtext3,text_box3,axtext4,text_box4
	axwave = plt.axes([0.15, 0.05, 0.5, 0.03])
	sliderwave = Slider(axwave,'Time ',0,Ntime-1,valinit=0,valfmt='%d',handle_style={'size':20,'facecolor':"darkblue"})
	sliderwave.on_changed(update_graph)

	axtext1 = plt.axes([0.7, 0.05, 0.05, 0.03])
	text_box1 = TextBox(axtext1, '')
	text_box1.on_submit(submit)
	
	axtext2 = plt.axes([0.75, 0.05, 0.02, 0.03])
	text_box2 = Button(axtext2, '', color="darkgray")
	text_box2.on_clicked(lastdt)

	axtext3 = plt.axes([0.8, 0.05, 0.08, 0.03])
	text_box3 = TextBox(axtext3, 'file: ')
	text_box3.on_submit(newfilename)

	axtext4 = plt.axes([0.88, 0.05, 0.02, 0.03])
	text_box4 = Button(axtext4, '', color="black")
	text_box4.on_clicked(update)

fig, ax = plt.subplots()
plt.subplots_adjust(bottom=0.15)
process(filenames)
plot(0)
widgets()

figManager = plt.get_current_fig_manager()
figManager.window.showMaximized()

plt.show()
