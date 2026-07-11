# Terrain

**NOTE 1**: This is me mucking around with a toy projcet, it is NOT production
ready.

**NOTE 2**: I haven't got around to including output yet, as I haven't found
a nice way to plot the visualisations, and don't want to spam the terminal
with massive arrays. This will need to be implemented.


## Running the terrain:

Generation parameters come from a namelist config file; the output path is a
command-line argument:

```sh
fpm run -- example.nml out.bin
```

See `example.nml` for the full `&terrain` group. Every key is optional and falls
back to a default:

| key | meaning | default |
| --- | --- | --- |
| `dims` | noise dimensions, 1..15 (1D line or 2D+ grid slice) | 2 |
| `width` | axis-1 extent (line length for 1D) | 64 |
| `height` | axis-2 extent (ignored for 1D) | 64 |
| `scale` | sample spacing in noise space; smaller = smoother | 0.01 |
| `octaves` | fBm layers summed; more = finer detail | 5 |
| `persistence` | per-octave amplitude falloff | 0.5 |
| `lacunarity` | per-octave frequency growth | 2.0 |
| `offsets` | `offsets(n)` is the base coordinate of axis n; output axes sweep from it, axes 3+ stay fixed | 0 |

## Visualising output:

The generator writes terrain to a self-describing binary file. `scripts/visualise.py`
reads one and plots it (a line for 1D, a 3D surface for 2D). It declares its own
dependencies inline, so [uv](https://docs.astral.sh/uv/) runs it with no setup:

```sh
fpm run -- example.nml out.bin      # generate from the sample config
uv run scripts/visualise.py out.bin # show it (add -o plot.png to save instead)
```

## Installing the binary:

```sh
fpm install --prefix="."
```

## Linting

```sh
fprettify --indent 4 --recursive .
```

