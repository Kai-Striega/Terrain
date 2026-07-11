# Terrain

**NOTE 1**: This is me mucking around with a toy projcet, it is NOT production
ready.

**NOTE 2**: I haven't got around to including output yet, as I haven't found
a nice way to plot the visualisations, and don't want to spam the terminal
with massive arrays. This will need to be implemented.


## Running the terrain:

```sh
fpm run
```

## Visualising output:

The generator writes terrain to a self-describing binary file. `scripts/visualise.py`
reads one and plots it (a line for 1D, a 3D surface for 2D). It declares its own
dependencies inline, so [uv](https://docs.astral.sh/uv/) runs it with no setup:

```sh
fpm run -- out.bin 2 48 48          # write a 48x48 grid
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

