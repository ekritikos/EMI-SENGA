import numpy as np
import re
import matplotlib.pyplot as plt
import sys

#######################################
omega             =     float(sys.argv[1])
dt                =     float(sys.argv[2])
total_dt          =     100
#######################################

t = np.linspace(0.,total_dt*dt,total_dt,endpoint=True)

wave = np.sin(omega*t)

plt.plot(wave,marker='x',color="black")

plt.show()
