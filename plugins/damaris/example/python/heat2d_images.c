/*******************************************************************************
 * Copyright (C) 2026 Commissariat a l'energie atomique et aux energies alternatives (CEA)
 * Copyright (C) 2026 National Institute for Research in Digital Science and Technology (Inria)
 * All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions are met:
 * * Redistributions of source code must retain the above copyright
 *   notice, this list of conditions and the following disclaimer.
 * * Redistributions in binary form must reproduce the above copyright
 *   notice, this list of conditions and the following disclaimer in the
 *   documentation and/or other materials provided with the distribution.
 * * Neither the name of CEA nor the names of its contributors may be used to
 *   endorse or promote products derived from this software without specific
 *   prior written permission.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
 * AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 * OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
 * THE SOFTWARE.
 ******************************************************************************/

/*
 * 2D heat equation (the PDI tutorial code) whose field is drawn with matplotlib by the Damaris
 * server processes (heat2d_images.py), instead of by the simulation processes with the PDI
 * pycall plugin.
 *
 *   mpirun -np 6 ./heat2d_images heat2d_images.yml   (4 simulation + 2 Damaris server processes)
 *
 * What changes compared with the PDI pycall version:
 * - At startup, the Damaris plugin splits the MPI processes between simulation processes
 *   (Damaris "clients") and Damaris server processes (`is_client' / `mpi_comm' below). The
 *   simulation then uses `main_comm', the communicator of the simulation processes only.
 * - `psize' is exposed too: the Damaris layout needs it to know the global domain size.
 * - At each iteration, the PDI_multi_expose("loop", ...) is unchanged. The plugin sends `temp'
 *   to Damaris (see `write:' in the YAML), then the simulation goes on, while the servers run
 *   heat2d_images.py on the data.
 */
#include <mpi.h>
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>

#include <paraconf.h>
#include <pdi.h>

int dsize[2];   // local size [HEIGHT, WIDTH] including 1 ghost layer per side
int psize[2];   // process grid [HEIGHT, WIDTH]
int pcoord[2];  // coordinates of this process in the grid [YY, XX]
double alpha;

double L = 1.0;
// sources: disks of uniform value {center_y, center_x, radius, value}
double source1[4] = {0.4, 0.4, 0.2, 100};
double source2[4] = {0.7, 0.8, 0.1, 200};

/** Sets the initial field: 0 everywhere, except in the two disks (the heat sources). */
void init(double dat[dsize[0]][dsize[1]])
{
	double dy = L / ((dsize[0] - 2) * psize[0]);
	double dx = L / ((dsize[1] - 2) * psize[1]);
	for (int yy = 0; yy < dsize[0]; ++yy) {
		double cpos_y = (yy + pcoord[0] * (dsize[0] - 2)) * dy - 0.5 * dy;
		for (int xx = 0; xx < dsize[1]; ++xx) {
			double cpos_x = (xx + pcoord[1] * (dsize[1] - 2)) * dx - 0.5 * dx;
			dat[yy][xx] = 0;
			double d1 = (cpos_y - source1[0]) * (cpos_y - source1[0]) + (cpos_x - source1[1]) * (cpos_x - source1[1]);
			if (d1 <= source1[2] * source1[2]) dat[yy][xx] = source1[3];
			double d2 = (cpos_y - source2[0]) * (cpos_y - source2[0]) + (cpos_x - source2[1]) * (cpos_x - source2[1]);
			if (d2 <= source2[2] * source2[2]) dat[yy][xx] = source2[3];
		}
	}
}

/** Computes the next time step (explicit 5-point stencil) on the interior cells. */
void iter(double cur[dsize[0]][dsize[1]], double next[dsize[0]][dsize[1]])
{
	for (int yy = 1; yy < dsize[0] - 1; ++yy)
		for (int xx = 1; xx < dsize[1] - 1; ++xx)
			next[yy][xx] = (1. - 4. * alpha) * cur[yy][xx]
			             + alpha * (cur[yy][xx - 1] + cur[yy][xx + 1] + cur[yy - 1][xx] + cur[yy + 1][xx]);
}

/** Exchanges the ghost cells with the 4 neighbours in the (periodic) process grid. */
void exchange(MPI_Comm cart_comm, double cur[dsize[0]][dsize[1]])
{
	MPI_Status status;
	int src, dst;
	static MPI_Datatype column, row;
	static int initialized = 0;
	if (!initialized) {
		MPI_Type_vector(dsize[0] - 2, 1, dsize[1], MPI_DOUBLE, &column);
		MPI_Type_commit(&column);
		MPI_Type_contiguous(dsize[1] - 2, MPI_DOUBLE, &row);
		MPI_Type_commit(&row);
		initialized = 1;
	}
	MPI_Cart_shift(cart_comm, 0, 1, &src, &dst);
	MPI_Sendrecv(&cur[dsize[0] - 2][1], 1, row, dst, 100, &cur[0][1], 1, row, src, 100, cart_comm, &status);
	MPI_Cart_shift(cart_comm, 0, -1, &src, &dst);
	MPI_Sendrecv(&cur[1][1], 1, row, dst, 100, &cur[dsize[0] - 1][1], 1, row, src, 100, cart_comm, &status);
	MPI_Cart_shift(cart_comm, 1, 1, &src, &dst);
	MPI_Sendrecv(&cur[1][dsize[1] - 2], 1, column, dst, 100, &cur[1][0], 1, column, src, 100, cart_comm, &status);
	MPI_Cart_shift(cart_comm, 1, -1, &src, &dst);
	MPI_Sendrecv(&cur[1][1], 1, column, dst, 100, &cur[1][dsize[1] - 1], 1, column, src, 100, cart_comm, &status);
}

int main(int argc, char *argv[])
{
	if (argc < 2) {
		fprintf(stderr, "usage: %s heat2d_images.yml\n", argv[0]);
		return EXIT_FAILURE;
	}
	MPI_Init(&argc, &argv);
	PC_tree_t conf = PC_parse_path(argv[1]);
	PDI_init(PC_get(conf, ".pdi"));

	// Starts Damaris: server ranks run their loop inside this expose and come back
	// with is_client == 0; client ranks get the client communicator in main_comm.
	int is_client = 0;
	MPI_Comm main_comm = MPI_COMM_WORLD;
	PDI_expose("is_client", &is_client, PDI_INOUT);
	PDI_expose("mpi_comm", &main_comm, PDI_INOUT);

	// Only the simulation processes run the simulation. The Damaris server processes come back
	// from the expose above only at the end, with is_client == 0, and go to PDI_finalize().
	if (is_client) {
		int psize_1d, pcoord_1d;
		MPI_Comm_size(main_comm, &psize_1d);
		MPI_Comm_rank(main_comm, &pcoord_1d);

		long longval;
		PC_double(PC_get(conf, ".alpha"), &alpha);
		int global_size[2];
		PC_int(PC_get(conf, ".global_size.height"), &longval);
		global_size[0] = longval;
		PC_int(PC_get(conf, ".global_size.width"), &longval);
		global_size[1] = longval;
		PC_int(PC_get(conf, ".parallelism.height"), &longval);
		psize[0] = longval;
		PC_int(PC_get(conf, ".parallelism.width"), &longval);
		psize[1] = longval;
		assert(global_size[0] % psize[0] == 0);
		assert(global_size[1] % psize[1] == 0);
		assert(psize[0] * psize[1] == psize_1d);

		// local size = interior + 1 ghost cell on each side
		dsize[0] = global_size[0] / psize[0] + 2;
		dsize[1] = global_size[1] / psize[1] + 2;
		// The Damaris layout of `temp' depends on these two metadata (`depends_on' in the YAML)
		PDI_expose("local_size", dsize, PDI_OUT);
		PDI_expose("psize", psize, PDI_OUT);

		int cart_period[2] = {1, 1};
		MPI_Comm cart_comm;
		MPI_Cart_create(main_comm, 2, psize, cart_period, 1, &cart_comm);
		MPI_Comm_rank(cart_comm, &pcoord_1d);
		MPI_Cart_coords(cart_comm, pcoord_1d, 2, pcoord);
		// Used by the YAML to compute the global position of the block (`write: temp: position')
		PDI_expose("pcoord", pcoord, PDI_OUT);

		double(*cur)[dsize[1]] = malloc(sizeof(double) * dsize[1] * dsize[0]);
		double(*next)[dsize[1]] = malloc(sizeof(double) * dsize[1] * dsize[0]);
		init(cur);

		int ii = 0;
		for (; ii < 10; ++ii) {
			// the plugin writes temp to Damaris and ends the Damaris iteration
			PDI_multi_expose("loop", "iteration", &ii, PDI_OUT, "temp", cur, PDI_OUT, NULL);
			iter(cur, next);
			exchange(cart_comm, next);
			double(*tmp)[dsize[1]] = cur;
			cur = next;
			next = tmp;
		}
		// last state (iteration 10), as in the PDI version
		PDI_multi_expose("loop", "iteration", &ii, PDI_OUT, "temp", cur, PDI_OUT, NULL);

		free(cur);
		free(next);
		MPI_Comm_free(&cart_comm);
		fprintf(stderr, "[%d] SUCCESS\n", pcoord_1d);
	}

	PDI_finalize();
	PC_tree_destroy(&conf);
	MPI_Finalize();
	return EXIT_SUCCESS;
}
