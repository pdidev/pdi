#=============================================================================
# Copyright (C) 2026 Commissariat a l'energie atomique et aux energies alternatives (CEA)
# Copyright (C) 2026 Institut national de recherche en informatique et en automatique (Inria)
#
# All rights reserved.
#
# Redistribution and use in source and binary forms, with or without
# modification, are permitted provided that the following conditions are met:
# * Redistributions of source code must retain the above copyright notice,
#   this list of conditions and the following disclaimer.
# * Redistributions in binary form must reproduce the above copyright notice,
#   this list of conditions and the following disclaimer in the documentation
#   and/or other materials provided with the distribution.
# * Neither the names of CEA, nor the names of the contributors may be used to
#   endorse or promote products derived from this software without specific
#   prior written  permission.
#
# THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
# AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
# IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
# ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE
# LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
# CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
# # SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
# INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
# CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
# ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
# POSSIBILITY OF SUCH DAMAGE.
#=============================================================================
"""
Images of the 2D heat field (heat2d_images.c), drawn with matplotlib on the Damaris servers.

This is the Damaris version of the PDI pycall example (pycall `on_event` + myplot.py): the
images are drawn by the Damaris server processes, while the simulation keeps computing.

How Damaris calls this script
-----------------------------
- Damaris runs this file on every server process, at every iteration (`frequency` in the YAML).
- With 4 simulation processes and 2 server processes, each server receives the blocks of
  2 simulation processes only. No server has the global domain by itself.
- The data of the iteration is in the `DamarisData` dictionary (`DD` below):
    DD['iteration_data']['iteration']             the iteration number
    DD['iteration_data']['temp']['numpy_data']    {'P<client>_B<block>': numpy array, ...}
                                                  one array per block, ghost cells included
    DD['iteration_data']['temp']['sort_list']     [[<S_I key>, 'P<client>_B<block>', [pos_h, pos_w]], ...]
                                                  the global position of each block (from `write: position`)

Which images (set with the HEAT2D_IMAGES environment variable)
--------------------------------------------------------------
A comma-separated list of forms, default "process,global". With 4 simulation processes and
2 servers, per iteration:
  - process: 4 images, one per simulation process: output_r<py>x<px>_iter<it>.png
             (same names as the PDI pycall version)
  - server:  2 images, one per server, each showing the part of the domain it holds:
             output_server<s>_iter<it>.png
  - global:  1 image of the whole domain, assembled with MPI on the servers and drawn by
             server 0: output_global_domain_iter<it>.png
Example: HEAT2D_IMAGES=process,server,global mpirun -np 6 ./heat2d_images heat2d_images.yml

N.B. Damaris runs this file with separate Python globals and locals: names defined at the top
     level of the file (imports, functions) are NOT visible inside main(). This is why every
     import and helper function is inside main().
"""


def main(DD):
    import os
    import numpy as np
    import matplotlib
    matplotlib.use('Agg')            # no display on the servers: draw to files only
    import matplotlib.pyplot as plt
    from mpi4py import MPI
    from damaris4py.server import getservercomm

    def plot(field, filename):
        """Draws one 2D field to a PNG file, as the PDI tutorial does for its per-process images."""
        plt.imshow(field, origin='lower', cmap='viridis', vmax=200)
        plt.colorbar()
        plt.axis('off')
        plt.savefig(filename)
        plt.close()

    def c_ordered(block):
        """Returns `block` with correct C-order strides.

        Damaris (PyAction::ReturnNpNdarrayTyped) builds the NumPy view of a multi-dimensional
        block with wrong strides: in 2D, both strides are the size of one element, so
        block[r, c] reads element r + c instead of r * width + c. The data in memory is right,
        only the view is wrong, so the view is rebuilt here from the same memory.
        """
        strides = [block.itemsize] * block.ndim
        for dim in range(block.ndim - 2, -1, -1):
            strides[dim] = strides[dim + 1] * block.shape[dim + 1]
        return np.lib.stride_tricks.as_strided(block, shape=block.shape, strides=strides, writeable=False)

    it = DD['iteration_data']['iteration']
    temp = DD['iteration_data'].get('temp')   # None if this server received no block
    comm = getservercomm()                    # MPI communicator of the Damaris servers only
    rank = comm.Get_rank()

    # 1. The blocks held by this server: interior (ghost cells removed) and global position
    blocks = []
    if temp is not None:
        for _, key, position in temp['sort_list']:
            interior = c_ordered(temp['numpy_data'][key])[1:-1, 1:-1]
            blocks.append((int(position[0]), int(position[1]), interior))

    forms = [f.strip() for f in os.environ.get('HEAT2D_IMAGES', 'process,global').split(',') if f.strip()]

    # 2. "process": one image per simulation process. Its coordinates in the process grid are
    #    its global position divided by the block size.
    if 'process' in forms:
        for pos_h, pos_w, interior in blocks:
            py, px = pos_h // interior.shape[0], pos_w // interior.shape[1]
            plot(interior, 'output_r{}x{}_iter{}'.format(py, px, it))

    if 'server' not in forms and 'global' not in forms:
        return

    # 3. Size of the global domain: the largest block end over all the servers.
    #    N.B. From here on, every server must run the same MPI calls (collective operations).
    local_end = np.zeros(2, dtype=np.int64)
    for pos_h, pos_w, interior in blocks:
        local_end = np.maximum(local_end, [pos_h + interior.shape[0], pos_w + interior.shape[1]])
    global_size = np.zeros(2, dtype=np.int64)
    comm.Allreduce(local_end, global_size, op=MPI.MAX)

    # The global domain as seen by this server: its blocks at their position, NaN elsewhere
    part = np.full(tuple(global_size), np.nan)
    for pos_h, pos_w, interior in blocks:
        part[pos_h:pos_h + interior.shape[0], pos_w:pos_w + interior.shape[1]] = interior

    # 4. "server": one image per server, of the part of the domain it holds (NaN shows blank)
    if 'server' in forms:
        plot(part, 'output_server{}_iter{}'.format(rank, it))

    # 5. "global": one image of the whole domain. The blocks do not overlap, so summing the
    #    servers' parts (NaN replaced by 0) on server 0 gives the global field.
    if 'global' in forms:
        mine = np.nan_to_num(part, nan=0.0)
        whole = np.zeros_like(mine) if rank == 0 else None
        comm.Reduce(mine, whole, op=MPI.SUM, root=0)
        if rank == 0:
            # same drawing as plot_global_image() in the tutorial's myplot.py (axes kept, no
            # colorbar), so that the images can be compared pixel by pixel
            plt.imshow(whole, origin='lower', cmap='viridis', vmax=200)
            plt.savefig('output_global_domain_iter{}'.format(it))
            plt.close()


# How Damaris runs this script (see "Writing your own Python script" in README.md):
# - Damaris runs this whole file on each Damaris server (dedicated core or node),
#   at every iteration that matches the pyscript frequency (YAML `pyscript:` entry).
# - DamarisData is not defined or imported here: Damaris puts it into the
#   script's namespace before each run. It holds 'iteration_data',
#   'damaris_env' and 'dask_env'.
# - Damaris runs the file in Python's __main__ namespace, so this test is
#   always true under Damaris. It is kept as standard Python practice: the file
#   can still be imported (e.g. to test main() with a hand-made dictionary)
#   without calling main().
if __name__ == '__main__':
    main(DamarisData)
