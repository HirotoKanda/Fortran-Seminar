import numpy as np
import matplotlib.pyplot as plt

# Load data (w, loop_number)
data = np.loadtxt("fort.70")

w = data[:, 0]
loops = data[:, 1]

# Plot
plt.figure()
plt.plot(w, loops, 'o-', linewidth=2)

plt.xlabel(r'$\omega$')
plt.ylabel('Iterations to converge')
plt.title('SOR convergence vs relaxation parameter')

plt.grid(True)
plt.show()
