import argparse
import re
from pathlib import Path

import numpy as np
import matplotlib.pyplot as plt
from matplotlib.animation import FuncAnimation


def load_fortran_output(filepath: str, npoints: int) -> np.ndarray:
    """
    Load a text file written by Fortran list-directed output.
    Extract all numeric tokens, convert D-exponents to E-exponents,
    and reshape into (nframes, npoints).
    """
    text = Path(filepath).read_text(encoding="utf-8", errors="ignore")

    # Match integers, decimals, and scientific notation with E/D exponents
    pattern = r"""
        [+-]?(
            (?:\d+\.\d*|\.\d+|\d+)      # number body
            (?:[eEdD][+-]?\d+)?         # optional exponent
        )
    """
    tokens = re.findall(pattern, text, flags=re.VERBOSE)

    if not tokens:
        raise ValueError(f"No numeric data found in {filepath!r}")

    data = np.array([float(tok.replace("D", "E").replace("d", "e")) for tok in tokens])

    if data.size % npoints != 0:
        raise ValueError(
            f"Found {data.size} numbers, which is not divisible by npoints={npoints}.\n"
            f"Expected the file to contain whole frames of length {npoints}."
        )

    frames = data.reshape((-1, npoints))
    return frames

def main():
    parser = argparse.ArgumentParser(description="Animate 1D heat-equation output from Fortran.")
    parser.add_argument("file", help="Path to Fortran output text file")
    parser.add_argument("--npoints", type=int, default=101,
                        help="Number of spatial points per frame (default: 101)")
    parser.add_argument("--dt", type=float, default=None,
                        help="Time step between saved frames (optional)")
    parser.add_argument("--interval", type=int, default=30,
                        help="Animation interval in ms (default: 30)")
    parser.add_argument("--every", type=int, default=1,
                        help="Use every k-th frame to speed up animation (default: 1)")
    parser.add_argument("--save", type=str, default=None,
                        help="Optional output filename, e.g. heat.mp4 or heat.gif")
    args = parser.parse_args()

    frames = load_fortran_output(args.file, args.npoints)

    if args.every > 1:
        frames = frames[::args.every]

    x = np.arange(args.npoints)

    ymin = frames.min()
    ymax = frames.max()
    pad = 0.05 * (ymax - ymin if ymax > ymin else 1.0)
    fig, ax = plt.subplots(figsize=(8, 4.5))
    line, = ax.plot(x, frames[0], lw=2)
    time_text = ax.text(0.02, 0.95, "", transform=ax.transAxes, va="top")

    ax.set_xlim(x[0], x[-1])
    ax.set_ylim(ymin - pad, ymax + pad)
    ax.set_xlabel("Spatial index i")
    ax.set_ylabel("Temperature T")
    ax.set_title("1D Heat Equation")
    ax.grid(True, alpha=0.3)

    def update(frame_idx):
        y = frames[frame_idx]
        line.set_ydata(y)

        if args.dt is not None:
            t = frame_idx * args.every * args.dt
            time_text.set_text(f"t = {t:.6g}")
        else:
            time_text.set_text(f"frame = {frame_idx}")

        return line, time_text

    ani = FuncAnimation(
        fig,
        update,
        frames=len(frames),
        interval=args.interval,
        blit=True,
        repeat=True
    )

    if args.save:
        ani.save(args.save, dpi=150)

    plt.tight_layout()
    plt.show()


if __name__ == "__main__":
    main()
