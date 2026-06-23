import numpy as np
import matplotlib.pyplot as plt

# based on the functions/classes of gprMax

class Waveform(object):
    """Definitions of waveform shapes that can be used with sources."""

    types = ['gaussian', 'gaussiandot', 'gaussiandotnorm', 'gaussiandotdot', 'gaussiandotdotnorm', 'gaussianprime', 'gaussiandoubleprime', 'ricker', 'sine', 'contsine', 'impulse', 'user']

    # Information about specific waveforms:
    #
    # gaussianprime and gaussiandoubleprime waveforms are the first derivative and second derivative of the 'base' gaussian
    # waveform, i.e. the centre frequencies of the waveforms will rise for the first and second derivatives.
    #
    # gaussiandot, gaussiandotnorm, gaussiandotdot, gaussiandotdotnorm, ricker waveforms have their centre frequencies
    # specified by the user, i.e. they are not derived from the 'base' gaussian

    def __init__(self):
        self.ID = None
        self.type = None
        self.amp = 1.0
        self.freq = None
        self.userfunc = None
        self.chi = 0.0
        self.zeta = 0.0
        self.delay = 0.0

    def calculate_coefficients(self):
        """Calculates coefficients (used to calculate values) for specific waveforms."""

        if self.type == 'gaussian' or self.type == 'gaussiandot' or self.type == 'gaussiandotnorm' or self.type == 'gaussianprime' or self.type == 'gaussiandoubleprime':
            self.chi = 1.0 / self.freq
            self.zeta = 2.0 * np.pi**2.0 * self.freq**2.0
        elif self.type == 'gaussiandotdot' or self.type == 'gaussiandotdotnorm' or self.type == 'ricker':
            self.chi = np.sqrt(2.0) / self.freq
            self.zeta = np.pi**2.0 * self.freq**2.0

    def calculate_value(self, time, dt):
        """Calculates value of the waveform at a specific time.

        Args:
            time (float): Absolute time.
            dt (float): Absolute time discretisation.

        Returns:
            ampvalue (float): Calculated value for waveform.
        """

        self.calculate_coefficients()

        # Waveforms
        if self.type == 'gaussian':
            delay = time - self.chi
            ampvalue = np.exp(-self.zeta * delay**2.0)

        elif self.type == 'gaussiandot' or self.type == 'gaussianprime':
            delay = time - self.chi
            ampvalue = -2.0 * self.zeta * delay * np.exp(-self.zeta * delay**2.0)

        elif self.type == 'gaussiandotnorm':
            delay = time - self.chi
            normalise = np.sqrt(np.exp(1.0) / (2.0 * self.zeta))
            ampvalue = -2.0 * self.zeta * delay * np.exp(-self.zeta * delay**2.0) * normalise

        elif self.type == 'gaussiandotdot' or self.type == 'gaussiandoubleprime':
            delay = time - self.chi
            ampvalue = 2.0 * self.zeta * (2.0 * self.zeta * delay**2.0 - 1.0) * np.exp(-self.zeta * delay**2.0)

        elif self.type == 'gaussiandotdotnorm':
            delay = time - self.chi
            normalise = 1.0 / (2.0 * self.zeta)
            ampvalue = 2.0 * self.zeta * (2.0 * self.zeta * delay**2.0 - 1.0) * np.exp(-self.zeta * delay**2.0) * normalise

        elif self.type == 'ricker':
            delay = time - self.chi
            normalise = 1.0 / (2.0 * self.zeta)
            ampvalue = - (2.0 * self.zeta * (2.0 * self.zeta * delay**2.0 - 1.0) * np.exp(-self.zeta * delay**2.0)) * normalise

        elif self.type == 'sine':
            ampvalue = np.sin(2.0 * np.pi * self.freq * time)
            if time * self.freq > 1.0:
                ampvalue = 0.0

        elif self.type == 'contsine':
            rampamp = 0.25
            ramp = rampamp * time * self.freq
            if ramp > 1.0:
                ramp = 1.0
            ampvalue = ramp * np.sin(2.0 * np.pi * self.freq * time)

        elif self.type == 'impulse':
            # time < dt condition required to do impulsive magnetic dipole
            if time == 0 or time < dt:
                ampvalue = 1.0
            elif time >= dt:
                ampvalue = 0.0

        elif self.type == 'user':
            ampvalue = self.userfunc(time)

        ampvalue *= self.amp

        return ampvalue
    
# constants
c = 299792458.0
e0 = 8.8541878176203892E-12

def hertzian_dipole_fs(iterations, dt, dxdydz, rx):
    """Analytical solution of a z-directed Hertzian dipole in free space with a Gaussian current waveform (http://dx.doi.org/10.1016/0021-9991(83)90103-1).

    Args:
        iterations (int): Number of time steps.
        dt (float): Time step (seconds).
        dxdydz (float): Tuple of spatial resolution (metres).
        rx (float): Tuple of coordinates of receiver position relative to transmitter position (metres).

    Returns:
        fields (float): Array contain electric and magnetic field components.
    """

    # Waveform
    w = Waveform()
    w.type = 'gaussianprime'
    w.amp = 1.0
    w.freq = 1.0e9

    # Waveform integral
    wint = Waveform()
    wint.type = 'gaussian'
    wint.amp = w.amp
    wint.freq = w.freq

    # Waveform first derivative
    wdot = Waveform()
    wdot.type = 'gaussiandoubleprime'
    wdot.amp = w.amp
    wdot.freq = w.freq

    # Spatial resolution
    dx = dxdydz[0]
    dy = dxdydz[1]
    dz = dxdydz[2]

    # Length of Hertzian dipole
    dl = dz

    # Coordinates of Rx relative to Tx
    x = rx[0]
    y = rx[1]
    z = rx[2]
    print(x,y,z)
    # Coordinates of Rx for Ex FDTD component from the Ez source component
    Ex_x = x + 0.5 * dx
    Ex_y = y
    Ex_z = z - 0.5 * dz
    Er_x = np.sqrt((Ex_x**2.0 + Ex_y**2.0 + Ex_z**2.0))
    tau_Ex = Er_x / c

    # Coordinates of Rx for Ey FDTD component from the Ez source component
    Ey_x = x
    Ey_y = y + 0.5 * dy
    Ey_z = z - 0.5 * dz
    Er_y = np.sqrt((Ey_x**2.0 + Ey_y**2.0 + Ey_z**2.0))
    tau_Ey = Er_y / c

    # Coordinates of Rx for Ez FDTD component from the Ez source component
    Ez_x = x
    Ez_y = y
    Ez_z = z
    Er_z = np.sqrt((Ez_x**2.0 + Ez_y**2.0 + Ez_z**2.0))
    tau_Ez = Er_z / c

    # Coordinates of Rx for Hx FDTD component from the Ez source component
    Hx_x = x
    Hx_y = y + 0.5 * dy
    Hx_z = z
    Hr_x = np.sqrt((Hx_x**2.0 + Hx_y**2.0 + Hx_z**2.0))
    tau_Hx = Hr_x / c

    # Coordinates of Rx for Hy FDTD component from the Ez source component
    Hy_x = x + 0.5 * dx
    Hy_y = y
    Hy_z = z
    Hr_y = np.sqrt((Hy_x**2.0 + Hy_y**2.0 + Hy_z**2.0))
    tau_Hy = Hr_y / c

    # Coordinates of Rx for Hz FDTD component from the Ez source component
    Hz_x = x + 0.5 * dx
    Hz_y = y + 0.5 * dy
    Hz_z = z - 0.5 * dz
    Hr_z = np.sqrt((Hz_x**2.0 + Hz_y**2.0 + Hz_z**2.0))
    tau_Hz = Hr_z / c

    # Initialise fields
    fields = np.zeros((iterations, 6))

    # Calculate fields
    for timestep in range(iterations):

        # Calculate values for waveform, I * dl (current multiplied by dipole length) to match gprMax behaviour
        fint_Ex = wint.calculate_value(((timestep) * dt) - tau_Ex, dt) * dl
        f_Ex = w.calculate_value(((timestep) * dt) - tau_Ex, dt) * dl
        fdot_Ex = wdot.calculate_value(((timestep) * dt) - tau_Ex, dt) * dl

        fint_Ey = wint.calculate_value(((timestep) * dt) - tau_Ey, dt) * dl
        f_Ey = w.calculate_value(((timestep) * dt) - tau_Ey, dt) * dl
        fdot_Ey = wdot.calculate_value(((timestep) * dt) - tau_Ey, dt) * dl

        fint_Ez = wint.calculate_value(((timestep) * dt) - tau_Ez, dt) * dl
        f_Ez = w.calculate_value(((timestep) * dt) - tau_Ez, dt) * dl
        fdot_Ez = wdot.calculate_value(((timestep) * dt) - tau_Ez, dt) * dl

        fint_Hx = wint.calculate_value(((timestep+0.5) * dt) - tau_Hx, dt) * dl
        f_Hx = w.calculate_value(((timestep+0.5) * dt) - tau_Hx, dt) * dl
        fdot_Hx = wdot.calculate_value(((timestep+0.5) * dt) - tau_Hx, dt) * dl

        fint_Hy = wint.calculate_value(((timestep+0.5) * dt) - tau_Hy, dt) * dl
        f_Hy = w.calculate_value(((timestep+0.5) * dt) - tau_Hy, dt) * dl
        fdot_Hy = wdot.calculate_value(((timestep+0.5) * dt) - tau_Hy, dt) * dl

        fint_Hz = wint.calculate_value(((timestep+0.5) * dt) - tau_Hz, dt) * dl
        f_Hz = w.calculate_value(((timestep+0.5) * dt) - tau_Hz, dt) * dl
        fdot_Hz = wdot.calculate_value(((timestep+0.5) * dt) - tau_Hz, dt) * dl

        # Ex
        fields[timestep, 0] = ((Ex_x * Ex_z) / (4.0 * np.pi * e0 * Er_x**5.0)) * (3.0 * (fint_Ex + (tau_Ex * f_Ex)) + (tau_Ex**2.0 * fdot_Ex))

        # Ey
        try:
            tmp = Ey_y / Ey_x
        except ZeroDivisionError:
            tmp = 0
        fields[timestep, 1] = tmp * ((Ey_x * Ey_z) / (4.0 * np.pi * e0 * Er_y**5.0)) * (3.0 * (fint_Ey + (tau_Ey * f_Ey)) + (tau_Ey**2.0 * fdot_Ey))

        # Ez
        fields[timestep, 2] = (1.0 / (4.0 * np.pi * e0 * Er_z**5.0)) * ((2.0 * Ez_z**2.0 - (Ez_x**2.0 + Ez_y**2.0)) * (fint_Ez + (tau_Ez * f_Ez)) - (Ez_x**2.0 + Ez_y**2.0) * tau_Ez**2.0 * fdot_Ez)

        # Hx
        fields[timestep, 3] = - (Hx_y / (4.0 * np.pi * Hr_x**3.0)) * (f_Hx + (tau_Hx * fdot_Hx))

        # Hy
        try:
            tmp = Hy_x / Hy_y
        except ZeroDivisionError:
            tmp = 0
        fields[timestep, 4] = - tmp * (- (Hy_y / (4.0 * np.pi * Hr_y**3.0)) * (f_Hy + (tau_Hy * fdot_Hy)))

        # Hz
        fields[timestep, 5] = 0

    return fields

max_rows=2001
# read SENGA results
iter,SEx,SEy,SEz = np.loadtxt("../fort.11",unpack=True,max_rows=max_rows)
iter,SHx,SHy,SHz = np.loadtxt("../fort.12",unpack=True,max_rows=max_rows)

# read gprmax results
iter,GEx,GEy,GEz = np.loadtxt("/home/ekritikos/Direct_Numerical_Simulation/studies/FDTD/gprMax/gprMax/out_E.txt",unpack=True,max_rows=max_rows)
iter,GHx,GHy,GHz = np.loadtxt("/home/ekritikos/Direct_Numerical_Simulation/studies/FDTD/gprMax/gprMax/out_H.txt",unpack=True,max_rows=max_rows)

## read taflove results
#iter,TEx,TEy,TEz = np.loadtxt("/home/ekritikos/Direct_Numerical_Simulation/testing/taflove/FDTD/Taflove/fort.11",unpack=True,max_rows=3001)
#iter,THx,THy,THz = np.loadtxt("/home/ekritikos/Direct_Numerical_Simulation/testing/taflove/FDTD/Taflove/fort.12",unpack=True,max_rows=3001)


# compute fields
dt = 1.0E-12
dxdydz = [1.0E-3,1.0E-3,1.0E-3]
rx = [0.085-0.020, 0.085-0.020, 0.085-0.020]
iterations = len(iter)
fields = hertzian_dipole_fs(iterations, dt, dxdydz, rx)
AEx = fields[:,0]
AEy = fields[:,1]
AEz = fields[:,2]
AHx = fields[:,3]
AHy = fields[:,4]
AHz = fields[:,5]



# create plots
# ______ Graph parameters ______
SMALL_SIZE        =      14
MEDIUM_SIZE       =      16
BIGGER_SIZE       =      16
plt.rc('font'  , size      = SMALL_SIZE )			# Default text sizes
plt.rc('axes'  , titlesize = MEDIUM_SIZE)			# Fontsize of the axes titles
plt.rc('axes'  , labelsize = MEDIUM_SIZE)			# Fontsize of the x and y labels
plt.rc('xtick' , labelsize = SMALL_SIZE )			# Fontsize of the x tick label
plt.rc('ytick' , labelsize = SMALL_SIZE )			# Fontsize of the y tick label
plt.rc('legend', fontsize  = 14 )			# Legend fontsize
plt.rc('figure', titlesize = BIGGER_SIZE)			# Fontsize of the figure title

plt.rc('text', usetex=True)
plt.rc('text.latex', preamble=r'\usepackage{chemformula}')

# create a figure with two columns and three rows
fig, axes = plt.subplots(nrows=3, ncols=2, figsize=(15, 10), sharex=True)
t = dt*np.arange(iterations)*1.0E9

# create the first subplot in the first column
axes[0, 0].plot(t, SEx,color="blue")
axes[0, 0].plot(t, AEx,color="green",linestyle="dashed")
axes[0, 0].plot(t, GEx,color="red",linestyle="dotted")
#axes[0, 0].plot(t, TEx,color="black",linestyle="dashed")
axes[0, 0].set_ylabel(r"$E_x$ [V/m]")

# create the second subplot in the first column
axes[1, 0].plot(t, SEy,color="blue")
axes[1, 0].plot(t, AEy,color="green",linestyle="dashed")
axes[1, 0].plot(t, GEy,color="red",linestyle="dotted")
#axes[1, 0].plot(t, TEy,color="black",linestyle="dashed")
axes[1, 0].set_ylabel(r"$E_y$ [V/m]")

# create the third subplot in the first column
axes[2, 0].plot(t, SEz,color="blue")
axes[2, 0].plot(t, AEz,color="green",linestyle="dashed")
axes[2, 0].plot(t, GEz,color="red",linestyle="dotted")
#axes[2, 0].plot(t, TEz,color="black",linestyle="dashed")
axes[2, 0].set_ylabel(r"$E_z$ [V/m]")

# create the first subplot in the second column
axes[0, 1].plot(t, SHx,color="blue")
axes[0, 1].plot(t, AHx,color="green",linestyle="dashed")
axes[0, 1].plot(t, GHx,color="red",linestyle="dotted")
#axes[0, 1].plot(t, THx,color="black",linestyle="dashed")
axes[0, 1].set_ylabel(r"$H_x$ [H/m]")

# create the second subplot in the second column
axes[1, 1].plot(t, SHy,color="blue")
axes[1, 1].plot(t, AHy,color="green",linestyle="dashed")
axes[1, 1].plot(t, GHy,color="red",linestyle="dotted")
#axes[1, 1].plot(t, THy,color="black",linestyle="dashed")
axes[1, 1].set_ylabel(r"$H_y$ [H/m]")

# create the third subplot in the second column
axes[2, 1].plot(t, SHz,color="blue")
axes[2, 1].plot(t, AHz,color="green",linestyle="dashed")
axes[2, 1].plot(t, GHz,color="red",linestyle="dotted")
#axes[2, 1].plot(t, THz,color="black",linestyle="dashed")
axes[2, 1].set_ylabel(r"$H_z$ [H/m]")

# set the common x-label for the bottom row
fig.text(0.5, 0.04, 'time [ns]', ha='center', fontsize=14)

# adjust the layout of the subplots
plt.tight_layout()

# show the plot
plt.show()



# create difference plots
def convert_to_decibel(arr):
    ref = 1.0
    if arr!=0:
        return 20.0 * np.log10(abs(arr) / ref)
        
    else:
        return -60.0

SAEx = [convert_to_decibel(k) for k in np.divide(np.abs((AEx-SEx)),np.amax(np.abs(AEx)),out=np.zeros_like(AEx),where=np.amax(np.abs(AEx)) != 0)]
SAEy = [convert_to_decibel(k) for k in np.divide(np.abs((AEy-SEy)),np.amax(np.abs(AEy)),out=np.zeros_like(AEy),where=np.amax(np.abs(AEy)) != 0)]
SAEz = [convert_to_decibel(k) for k in np.divide(np.abs((AEz-SEz)),np.amax(np.abs(AEz)),out=np.zeros_like(AEz),where=np.amax(np.abs(AEz)) != 0)]
SAHx = [convert_to_decibel(k) for k in np.divide(np.abs((AHx-SHx)),np.amax(np.abs(AHx)),out=np.zeros_like(AHx),where=np.amax(np.abs(AHx)) != 0)]
SAHy = [convert_to_decibel(k) for k in np.divide(np.abs((AHy-SHy)),np.amax(np.abs(AHy)),out=np.zeros_like(AHy),where=np.amax(np.abs(AHy)) != 0)]
SAHz = [convert_to_decibel(k) for k in np.divide(np.abs((AHz-SHz)),np.amax(np.abs(AHz)),out=np.zeros_like(AHz),where=np.amax(np.abs(AHz)) != 0)]

GAEx = [convert_to_decibel(k) for k in np.divide(np.abs((AEx-GEx)),np.amax(np.abs(AEx)),out=np.zeros_like(AEx),where=np.amax(np.abs(AEx)) != 0)]
GAEy = [convert_to_decibel(k) for k in np.divide(np.abs((AEy-GEy)),np.amax(np.abs(AEy)),out=np.zeros_like(AEy),where=np.amax(np.abs(AEy)) != 0)]
GAEz = [convert_to_decibel(k) for k in np.divide(np.abs((AEz-GEz)),np.amax(np.abs(AEz)),out=np.zeros_like(AEz),where=np.amax(np.abs(AEz)) != 0)]
GAHx = [convert_to_decibel(k) for k in np.divide(np.abs((AHx-GHx)),np.amax(np.abs(AHx)),out=np.zeros_like(AHx),where=np.amax(np.abs(AHx)) != 0)]
GAHy = [convert_to_decibel(k) for k in np.divide(np.abs((AHy-GHy)),np.amax(np.abs(AHy)),out=np.zeros_like(AHy),where=np.amax(np.abs(AHy)) != 0)]
GAHz = [convert_to_decibel(k) for k in np.divide(np.abs((AHz-GHz)),np.amax(np.abs(AHz)),out=np.zeros_like(AHz),where=np.amax(np.abs(AHz)) != 0)]


# SAEx = (AEx-SEx)/AEx
# SAEy = (AEy-SEy)/AEy
# SAEz = (AEz-SEz)/AEz
# SAHx = (AHx-SHx)/AHx
# SAHy = (AHy-SHy)/AHy
# SAHz = (AHz-SHz)/AHz
# GAEx = (AEx-GEx)/AEx
# GAEy = (AEy-GEy)/AEy
# GAEz = (AEz-GEz)/AEz
# GAHx = (AHx-GHx)/AHx
# GAHy = (AHy-GHy)/AHy
# GAHz = (AHz-GHz)/AHz

# ______ Graph parameters ______
SMALL_SIZE        =      14
MEDIUM_SIZE       =      16
BIGGER_SIZE       =      16
plt.rc('font'  , size      = SMALL_SIZE )			# Default text sizes
plt.rc('axes'  , titlesize = MEDIUM_SIZE)			# Fontsize of the axes titles
plt.rc('axes'  , labelsize = MEDIUM_SIZE)			# Fontsize of the x and y labels
plt.rc('xtick' , labelsize = SMALL_SIZE )			# Fontsize of the x tick label
plt.rc('ytick' , labelsize = SMALL_SIZE )			# Fontsize of the y tick label
plt.rc('legend', fontsize  = 14 )			# Legend fontsize
plt.rc('figure', titlesize = BIGGER_SIZE)			# Fontsize of the figure title

plt.rc('text', usetex=True)
plt.rc('text.latex', preamble=r'\usepackage{chemformula}')

# create a figure with two columns and three rows
fig, axes = plt.subplots(nrows=3, ncols=2, figsize=(15, 10), sharex=True)
t = dt*np.arange(iterations)*1.0E9

# create the first subplot in the first column
axes[0, 0].plot(t, SAEx,color="blue")
axes[0, 0].plot(t, GAEx,color="green",linestyle="dashed")
axes[0, 0].set_ylabel(r"$E_x$ difference [dB]")

# create the second subplot in the first column
axes[1, 0].plot(t, SAEy,color="blue")
axes[1, 0].plot(t, GAEy,color="green",linestyle="dashed")
axes[1, 0].set_ylabel(r"$E_y$ difference [dB]")

# create the third subplot in the first column
axes[2, 0].plot(t, SAEz,color="blue")
axes[2, 0].plot(t, GAEz,color="green",linestyle="dashed")
axes[2, 0].set_ylabel(r"$E_z$ difference [dB]")

# create the first subplot in the second column
axes[0, 1].plot(t, SAHx,color="blue")
axes[0, 1].plot(t, GAHx,color="green",linestyle="dashed")
axes[0, 1].set_ylabel(r"$H_x$ difference [dB]")

# create the second subplot in the second column
axes[1, 1].plot(t, SAHy,color="blue")
axes[1, 1].plot(t, GAHy,color="green",linestyle="dashed")
axes[1, 1].set_ylabel(r"$H_y$ difference [dB]")

# create the third subplot in the second column
axes[2, 1].plot(t, SAHz,color="blue")
axes[2, 1].plot(t, GAHz,color="green",linestyle="dashed")
axes[2, 1].set_ylabel(r"$H_z$ difference [dB]")

# set the common x-label for the bottom row
fig.text(0.5, 0.04, 'time [ns]', ha='center', fontsize=14)

for i in range(3):
    for j in range(2):
        axes[i,j].set_ylim(None,0.0)

# adjust the layout of the subplots
plt.tight_layout()

# show the plot
plt.show()
