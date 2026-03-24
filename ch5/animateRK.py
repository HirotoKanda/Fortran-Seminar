import matplotlib.pyplot as plt
import numpy as np
from matplotlib.animation import FuncAnimation

# ====== CONFIG ======
filename = "fort.70"   # or whatever file unit 69 maps to

# ====== LOAD DATA ======
rows = []

with open(filename, "r") as f:
    for line in f:
        line = line.strip()
        if not line:
            continue

        parts = line.split()

        # Skip non-numeric lines robustly (e.g. header)
        try:
            values = list(map(float, parts))
        except ValueError:
            continue

        rows.append(values)

if not rows:
    raise ValueError(f"No numeric data found in {filename}")

data = np.array(rows, dtype=float)

# Each row should be: [z(0:N), v(0:N), time]
ncols = data.shape[1]
print(ncols)
if (ncols - 1) % 2 != 0:
    raise ValueError(
        f"Unexpected number of columns ({ncols}). "
        "Expected 2*(N+1) + 1 columns."
    )

num_points = (ncols - 1) // 2
N = num_points - 1

# Split into z, v, time
z = data[:, :num_points]
v = data[:, num_points:2 * num_points]
t = data[:, -1]

# Spatial positions (i index)
x = np.arange(num_points)

# ====== SETUP FIGURE ======
fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(6, 8))

line_z, = ax1.plot([], [], 'o-', label='z')
line_v, = ax2.plot([], [], 'o-', label='v')

ax1.set_title(f"Position z (N = {N})")
ax2.set_title(f"Velocity v (N = {N})")

for ax in (ax1, ax2):
    ax.set_xlim(0, num_points - 1)
    ax.grid()

def padded_limits(arr, pad_fraction=0.1, min_pad=1e-12):
    amin = np.min(arr)
    amax = np.max(arr)
    span = amax - amin
    pad = max(pad_fraction * span, min_pad)
    return amin - pad, amax + pad

ax1.set_ylim(*padded_limits(z))
ax2.set_ylim(*padded_limits(v))

time_text = ax1.text(0.02, 0.9, '', transform=ax1.transAxes)

# ====== ANIMATION FUNCTION ======
def update(frame):
    line_z.set_data(x, z[frame])
    line_v.set_data(x, v[frame])
    time_text.set_text(f"t = {t[frame]:.3f}")
    return line_z, line_v, time_text

# ====== CREATE ANIMATION ======
ani = FuncAnimation(
    fig,
    update,
    frames=len(t),
    interval=5,
    blit=True
)

plt.tight_layout()
plt.show()
