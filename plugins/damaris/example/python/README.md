# Damaris plugin with Python and Dask support

These examples pass simulation data to Python through the Damaris `pyscript` support.
They require Damaris built with Python support (`-DENABLE_PYTHON=ON`), plus the `damaris4py`
and `dask[distributed]` Python packages for the Dask examples (`mpi4py` and `matplotlib` for
Example 4).

Examples 1 to 3 use the same simulation code, `3dmesh_py.c`. A global 3D cube of size
`[depth, height, width]` (set by `cube:` at the top of the YAML file) is split along its depth
between the Damaris client processes. At each iteration, the code exposes `cube_i` (int),
`cube_f` (float), `last_iter` and `array_sum` (the sum of the whole cube, computed in C) to PDI.
The Damaris plugin writes them to Damaris and ends the Damaris iteration. The Damaris server
cores then run the Python script on the datasets that reference it with `script: MyPyAction`.

```
Usage: 3dmesh_py <config.yml> [-v X] [-r] [-s Y] [-i I]
-v  <X>    X = 0 default, do not print arrays
           X = 1 Verbose mode, prints arrays
           X = 2 Verbose mode, prints summation of arrays
-r         Array values set as rank of process
-s  <Y>    Y is integer time to sleep in seconds between iterations
-i  <I>    I is the number of iterations of simulation to run
```

The cube depth must be divisible by the number of client processes (the total number of MPI
processes minus the Damaris server cores).

The commands below use `-r`, which gives the same value to all the cells of a rank: released
Damaris versions give 2D and 3D blocks to Python with wrong NumPy strides (bug in
`PyAction::ReturnNpNdarrayTyped()`), and `-r` makes the sums independent of which cells are read.
Once a Damaris version with the fix is released, run without `-r` so that the Python sums check
every cell: the expected sums are then 130816 for iteration 0 (32640 + 98176 with 2 server cores),
and 2097152.0 for the time-average of Example 3.

## Example 1: Python only

YAML config: `3dmesh_py.yml`. Python script: `3dmesh_py.py`.

The datasets passed to Python reference the `pyscript` by its name with `script:`, and the
`pyscript` gives the Python file to run (no `scheduler_file`, as Dask is not used):
```yaml
pdi:
  ...
  plugins:
    ...
    damaris:
      ...
      architecture:
        ...
        dedicated:
          core: 1   # one Damaris server core per node runs the Python script
          node: 0
      ...
      datasets:
        - dataset:
            name: cube_i
            layout: cells_whd_wf
            script: MyPyAction    # makes the dataset available to the pyscript below
        ...
      pyscript:
        name: MyPyAction
        file: 3dmesh_py.py        # can be absolute or relative path
        language: python
        frequency: 1              # run the script every N iterations
      write:
        cube_i:
          position: [ '$prank*$gsize[0]/$psize', 0, 0 ]
        ...
```

With 4 clients and 1 Damaris server core:
```
mpirun --oversubscribe -np 5 ./3dmesh_py 3dmesh_py.yml -i 3 -v 2 -r
```

Expected result: for the same iteration, the sum printed by C should match the sum computed by
the `3dmesh_py.py` script.

N.B. The Python script only has access to the NumPy data of the clients that are working with
its own Damaris server core. To see this in action, set `dedicated: { core: 2 }` in
`3dmesh_py.yml` and run with one more process:
```
mpirun --oversubscribe -np 6 ./3dmesh_py 3dmesh_py.yml -i 3 -v 2 -r
```
There are now 2 outputs from the Python script on each iteration, one for each Damaris server,
and their sum is equal to the C total:
```
C      iteration 0 , Sum () = 98304
...
Python iteration  0 , Sum() =  16384
Python iteration  0 , Sum() =  81920
```

## Example 2: Python and Dask distributed

YAML config: `3dmesh_dask.yml`. Python script: `3dmesh_dask.py`.

This version creates a `dask.array` from the blocks held by every Damaris server core, so it
can sum the whole dataset over multiple server cores and even over distributed nodes.

A Dask scheduler must be started first (it is quite verbose, so a separate terminal helps):
```
dask-scheduler --scheduler-file dask_file.json &
```

The `--scheduler-file` argument must match `pyscript.scheduler_file` in `3dmesh_dask.yml`:
```yaml
      pyscript:
        name: MyPyAction
        file: 3dmesh_dask.py
        scheduler_file: dask_file.json
```

`3dmesh_dask.yml` uses 2 Damaris server cores (`dedicated: { core: 2 }`), so with 4 clients:
```
mpirun --oversubscribe -np 6 ./3dmesh_py 3dmesh_dask.yml -i 3 -v 2 -r
```

Damaris creates the Dask workers (one per Damaris server core) and connects them to the
scheduler. It removes them at the end of the execution, unless `keep_workers: yes` is set under
`pyscript`.

To stop the scheduler:
```
python3 -c "from dask.distributed import Client; Client(scheduler_file='dask_file.json', timeout='2s').shutdown()"
```

## Example 3: Dask with a persistent client and state between iterations

YAML config: `3dmesh_dask_client.yml`. Python script: `3dmesh_dask_client.py`.

Same setup and same check as Example 2 (2 Damaris server cores, a Dask scheduler started first),
with two changes meant for large data and long simulations:
- The Dask client is opened once, on the first iteration, and reused until the last one, instead
  of being opened and closed on every iteration.
- A result is kept on the Dask workers from one iteration to the next: the running sum of
  `cube_i`, from which the time-average of every cell is computed. It stays distributed on the
  workers (`persist()`); nothing is gathered on the Damaris servers.

This works because Damaris runs the script on every iteration with the same Python globals: a
variable set at the top level of the script keeps its value from one iteration to the next.

```
dask-scheduler --scheduler-file dask_file.json &
mpirun --oversubscribe -np 6 ./3dmesh_py 3dmesh_dask_client.yml -i 3 -v 2 -r
```

On each iteration, in addition to the output of Example 2, the script prints the sum of the
time-average and checks it against the mean of the sums computed in C:
```
Python iteration  1  time-average over 2 iterations, sum := 1573888.0 PASS
```
The client is closed on the last iteration, given by `last_iter`, so the script expects
`frequency: 1`.

## Example 4: matplotlib images of a 2D heat equation

Files: `heat2d_images.c`, `heat2d_images.yml`, `heat2d_images.py`.

This is the Damaris version of step `02_pycall` of the PDI tutorial (`pdidev/tutorial`, branch
`numpex`), where the PDI `pycall` plugin draws the field with matplotlib on the simulation
processes. Here the simulation code is the same 2D heat equation, `pycall:` is replaced by
`damaris:` in the YAML, and the images are drawn by the Damaris server processes while the
simulation goes on.

Each Damaris server only receives the blocks of its own simulation processes, so the number of
images depends on what the script does. It is set with the `HEAT2D_IMAGES` environment variable,
a comma-separated list of forms (default `process,global`, as in the PDI version). With 4
simulation processes and 2 server processes, per iteration:

| Form | Images | Files |
|---|---|---|
| `process` | 4, one per simulation process | `output_r<py>x<px>_iter<it>.png` |
| `server` | 2, one per server, each showing the part of the domain it holds | `output_server<s>_iter<it>.png` |
| `global` | 1, the whole domain, assembled with MPI on the servers | `output_global_domain_iter<it>.png` |

```
mpirun --oversubscribe -np 6 ./heat2d_images heat2d_images.yml
HEAT2D_IMAGES=process,server,global mpirun --oversubscribe -np 6 ./heat2d_images heat2d_images.yml
```

Examples with 4 simulation processes, 2 Damaris servers (`-np 6`) and the 11 iterations of
`heat2d_images.yml`:

| Command | Images per iteration | Total (11 iterations) |
|---|---|---|
| `HEAT2D_IMAGES=global mpirun --oversubscribe -np 6 ./heat2d_images heat2d_images.yml` | 1 (whole domain) | 11 |
| `HEAT2D_IMAGES=server mpirun --oversubscribe -np 6 ./heat2d_images heat2d_images.yml` | 2 (one per server) | 22 |
| `HEAT2D_IMAGES=process mpirun --oversubscribe -np 6 ./heat2d_images heat2d_images.yml` | 4 (one per simulation process) | 44 |
| `HEAT2D_IMAGES=server,global mpirun --oversubscribe -np 6 ./heat2d_images heat2d_images.yml` | 2 + 1 = 3 | 33 |
| `mpirun --oversubscribe -np 6 ./heat2d_images heat2d_images.yml` (default `process,global`) | 4 + 1 = 5 | 55 |
| `HEAT2D_IMAGES=process,server mpirun --oversubscribe -np 6 ./heat2d_images heat2d_images.yml` | 4 + 2 = 6 | 66 |
| `HEAT2D_IMAGES=process,server,global mpirun --oversubscribe -np 6 ./heat2d_images heat2d_images.yml` | 4 + 2 + 1 = 7 | 77 |

The order of the forms in the list does not matter. In general, `process` gives one image per
simulation process, `server` one per Damaris server (`dedicated: core:` in the YAML), and `global`
always 1. To count the images of a run (remove the PNG files between two runs, or the counts add
up):
```
ls output_global_domain_iter*.png | wc -l    # global
ls output_server*_iter*.png | wc -l          # server
ls output_r*x*_iter*.png | wc -l             # process
```

When running by hand from the build directory (`<build>/example/python`):
- set `PDI_PLUGIN_PATH=<build>`, so that PDI loads this Damaris plugin and not another installed
  one;
- set `PYTHONPATH` so that the Python of the Damaris servers finds `damaris4py`, `mpi4py` and
  `matplotlib`.

The process grid is set by `parallelism:` at the top of `heat2d_images.yml` (2 x 2 by default);
the number of MPI processes is its product plus the Damaris server cores (`dedicated: core: 2`).

N.B.
- Damaris runs the script with separate Python globals and locals, so imports and functions must
  be inside `main()`: names defined at the top level of the file are not visible there. A Python
  error does not stop the run: look for `Error Running Python Script` in the output.
- Damaris versions with the NumPy strides bug (`PyAction::ReturnNpNdarrayTyped()`, see the top of
  this file; all released versions so far) give 2D blocks to Python with wrong strides. `heat2d_images.py` rebuilds correct
  views with its `c_ordered()` function, so the images are right with any Damaris version (the
  function changes nothing when the strides are already right).
- Tests (with `-DBUILD_TESTING=ON`): `heat2d_images.forms` checks the number of images of each
  form; `heat2d_images.same_as_tutorial` (option `-DDAMARIS_EXAMPLE_TEST_TUTORIAL=ON`) runs the
  original tutorial step with the PDI pycall plugin and checks that both give the same images,
  pixel by pixel. See `CMakeLists.txt` for their settings (`DAMARIS_EXAMPLE_PYTHONPATH`,
  `DAMARIS_EXAMPLE_PYCALL_PLUGIN_DIR`, `DAMARIS_EXAMPLE_TUTORIAL_DIR`).

## Which example to start from

| Example | Advantages | Costs |
|---|---|---|
| 1. Python only | Simplest and fastest: NumPy directly on the Damaris shared memory, nothing else to install or start. | Each server only sees the blocks of its own clients: no global view of the dataset. |
| 2. Dask, new client each iteration | Global view: one `dask.array` over all the servers and nodes. Iterations are independent, so a failure does not carry over. | Needs a Dask scheduler and a consistent Python environment. Workers start at the first iteration, plus a scheduler round trip on every iteration. |
| 3. Dask, persistent client | For large data and long runs: no reconnection on every iteration (it matters with a remote scheduler), and results kept distributed on the workers across iterations (time statistics, accumulations, ...). | The script manages the client and the kept data itself, closing them on the last iteration; it must not keep more than the workers' memory can hold. |
| 4. Images with matplotlib (MPI, no Dask) | A global view without Dask: the servers combine their blocks with `mpi4py`. The number of images per iteration is a setting. | Only `mpi4py` collectives, so every server must run the same steps; the whole domain is gathered on server 0. |

Measured on a laptop (scheduler on the same machine, 4 clients and 2 server cores, 16×8×16
cube), Python script time on server 0:

| | iteration 0 | iterations 1 to 4 |
|---|---|---|
| Example 2, new client each iteration | 1.30 to 1.60 s | 0.070 to 0.080 s |
| Example 3, client reuse only (no time-average) | 1.29 s | 0.065 to 0.076 s |
| Example 3, with the time-average | 1.55 s | 0.11 to 0.13 s |

Iteration 0 is mostly the start of the Dask workers. The gain from reusing the client is small
here because the scheduler is local and the data tiny; it grows with a remote scheduler and many
iterations. The time-average costs one more distributed computation per iteration, but its result
stays on the workers, which is the point for data too large to gather.

## Writing your own Python script

A Python script is attached to Damaris in the YAML, under the `damaris:` plugin configuration
(see `3dmesh_py.yml`): a `pyscript:` entry gives its `name`, `file` and `frequency`, and each
dataset the script needs refers to it with `script: <name>`. What a script author needs to know:

- **Damaris runs the whole file** on each Damaris server (dedicated core or node), from top to
  bottom, at every iteration matching the `frequency` of the `pyscript`.
  No `main()` function and no `if __name__ == '__main__':` guard are required.
- **`DamarisData` is provided by Damaris.** It is a dictionary already defined when the script
  starts; do not define or import it. Its entries are:
  - `DamarisData['iteration_data']`: the data of the current iteration: `'iteration'` (the
    iteration number) and one entry per dataset, whose `'numpy_data'` dictionary holds one
    NumPy array per block, keyed `P<client rank>_B<block number>`. A block is the part of the
    dataset written by one simulation process (its subdomain), ghost cells included.
  - `DamarisData['damaris_env']`: the run layout (`servers_per_node`, `clients_per_node`,
    `number_of_nodes`, `simulation_name`, ...).
  - `DamarisData['dask_env']`: the Dask settings taken from the `pyscript` entry
    (`dask_scheduler_file`, from its `scheduler_file`, ...).

  The `damaris4py` helpers read these dictionaries for you: `return_iteration()`,
  `return_numpy_array()`, `return_dask_array()` in `damaris4py.dask.damaris_dask`.
- **Each server only sees the blocks of its own clients.** To work on the whole domain, gather
  the blocks with Dask (`return_dask_array()`, see `3dmesh_dask.py`) or with MPI over the server
  communicator (`damaris4py.server.getservercomm()`, see `heat2d_images.py`).
- **Damaris runs the script with separate global and local dictionaries**, and top-level names
  go into the local one. Code at the top level sees them, but functions do not: an `import` or a
  helper function defined at the top of the file is not visible inside `main()`
  (`NameError`). Put imports and helpers inside the function that uses them, as the examples
  do.
- **Top-level variables are kept from one iteration to the next**, because Damaris reuses the
  same dictionaries. Use this to keep state, e.g. `try: state` / `except NameError: state = {}`
  at the top of the script, and pass it to your functions as an argument (e.g.
  `main(DamarisData, state)`, see `3dmesh_dask_client.py`). Do not test `globals()`, for the
  reason above.
- **A Python error does not stop the run**: Damaris logs `Error Running Python Script` and the
  simulation goes on. Check the output.
- **NumPy strides:** released Damaris versions give blocks of 2 dimensions or more with wrong
  NumPy strides (see the note at the top of this file). `heat2d_images.py` shows a workaround,
  `c_ordered()`.

A minimal script:

```python
from damaris4py.dask import damaris_dask

it   = damaris_dask.return_iteration(DamarisData)
cube = DamarisData['iteration_data']['cube_i']['numpy_data']

for key, block in cube.items():          # key = 'P<client>_B<block>'
    print(f'iteration {it}, {key}: sum = {block.sum()}')
```

The examples wrap their code in a `main(DamarisData)` function called under
`if __name__ == '__main__':`. This is only a matter of style: the condition is always true when
Damaris runs the script, and it lets the file be imported (e.g. to test `main()`) without
calling `main()`. If you define a `main()` function, remember to call it.
