# /// script
# requires-python = ">=3.12"
# dependencies = ["numpy", "matplotlib"]
# ///
"""Visualise a terrain file written by the Fortran generator.

The generator writes a self-describing binary file (see ``src/io.f90``):

    int32   rank             1 (line) or 2 (grid)
    int32   extent[rank]     one extent per rank
    float32 data[...]        heights, Fortran column-major (order='F')

The format is defined as little-endian (the generator forces it on every host),
so the '<' dtypes below match it regardless of the machine that wrote the file.

Only the 1D and 2D cases are handled here: a 1D line is drawn as a value-vs-
position line plot, and a 2D grid as a 3D surface with height as the z-axis.

Run with uv (dependencies are declared inline above):

    uv run scripts/visualise.py out.bin          # show interactively
    uv run scripts/visualise.py out.bin -o p.png  # save to a PNG
"""

import argparse

import numpy as np
import matplotlib.pyplot as plt
from matplotlib.figure import Figure


def load(path: str) -> np.ndarray:
    """Read a terrain file and return its heights as a numpy array.

    The array is 1D for a line or 2D for a grid, reshaped to the extents in the
    header. Fortran writes the data column-major, so we reshape with order="F".
    """
    with open(path, "rb") as f:
        rank = int(np.fromfile(f, dtype="<i4", count=1)[0])
        if rank not in (1, 2):
            raise ValueError(f"unsupported rank {rank}; only 1D and 2D are handled")
        extent = np.fromfile(f, dtype="<i4", count=rank)
        data = np.fromfile(f, dtype="<f4")
    return data.reshape(extent, order="F")


def plot_line(heights: np.ndarray) -> Figure:
    """Draw a 1D terrain as a height-vs-position line plot."""
    fig, ax = plt.subplots()
    ax.plot(np.arange(heights.size), heights)
    ax.set_xlabel("position")
    ax.set_ylabel("height")
    ax.set_title("Terrain (1D)")
    return fig


def plot_surface(grid: np.ndarray) -> Figure:
    """Draw a 2D terrain as a 3D surface, with height as the z-axis."""
    nx, ny = grid.shape
    x, y = np.meshgrid(np.arange(nx), np.arange(ny), indexing="ij")
    fig, ax = plt.subplots(subplot_kw={"projection": "3d"})
    surf = ax.plot_surface(x, y, grid, cmap="terrain")
    ax.set_xlabel("x")
    ax.set_ylabel("y")
    ax.set_zlabel("height")
    ax.set_title("Terrain (2D)")
    fig.colorbar(surf, ax=ax, shrink=0.6, label="height")
    return fig


def main() -> None:
    parser = argparse.ArgumentParser(description="Visualise a terrain binary file.")
    parser.add_argument("file", help="terrain file written by the generator")
    parser.add_argument(
        "-o", "--output", help="save the figure to this path instead of showing it"
    )
    args = parser.parse_args()

    heights = load(args.file)
    fig = plot_line(heights) if heights.ndim == 1 else plot_surface(heights)

    if args.output:
        fig.savefig(args.output)
    else:
        plt.show()


if __name__ == "__main__":
    main()
