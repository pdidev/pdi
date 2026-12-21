/*******************************************************************************
 * Copyright (C) 2026 Commissariat a l'energie atomique et aux energies alternatives (CEA)
 * Copyright (C) 2026 Institut National de Recherche en Sciences et Technologies du Numérique (INRIA)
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
 * Writer for the PyScriptND.* tests: 2 Damaris clients write a 2D and a 3D dataset whose cells all
 * have different values, so that the pyscript can check every cell (a sum is not enough when the
 * values are uniform). Both datasets are split along their first dimension between the clients.
 *
 *   value of a cell = 1000 * client rank + 100 * iteration + index of the cell in the local block
 */

#include <mpi.h>
#include <paraconf.h>
#include <stdio.h>
#include <stdlib.h>

#include <pdi.h>

// Must match test_damaris_pyscript_nd.yml and test_pyscript_nd.py
#define ND_H 4  // local 2D block: ND_H x ND_W
#define ND_W 6
#define ND_D0 2 // local 3D block: ND_D0 x ND_D1 x ND_D2
#define ND_D1 3
#define ND_D2 5
#define ND_NB_ITER 3

int main(int argc, char* argv[])
{
	if (argc != 2) {
		fprintf(stderr, "Usage: %s <config_file>\n", argv[0]);
		exit(1);
	}
	MPI_Init(&argc, &argv);

	PC_tree_t conf = PC_parse_path(argv[1]);
	PDI_init(PC_get(conf, ".pdi"));

	int is_client = 0;
	MPI_Comm main_comm = MPI_COMM_WORLD;
	PDI_expose("is_client", &is_client, PDI_INOUT);
	PDI_expose("mpi_comm", &main_comm, PDI_INOUT); // returns the Damaris client communicator

	if (is_client) {
		int psize, prank;
		MPI_Comm_size(main_comm, &psize);
		MPI_Comm_rank(main_comm, &prank);
		PDI_expose("psize", &psize, PDI_OUT);
		PDI_expose("prank", &prank, PDI_OUT);

		int field2d[ND_H][ND_W];
		double field3d[ND_D0][ND_D1][ND_D2];
		for (int it = 0; it < ND_NB_ITER; ++it) {
			for (int i = 0; i < ND_H * ND_W; ++i) {
				field2d[i / ND_W][i % ND_W] = 1000 * prank + 100 * it + i;
			}
			for (int i = 0; i < ND_D0 * ND_D1 * ND_D2; ++i) {
				field3d[i / (ND_D1 * ND_D2)][(i / ND_D2) % ND_D1][i % ND_D2] = 1000 * prank + 100 * it + i;
			}
			PDI_multi_expose("newiter", "iter", &it, PDI_OUT, "field2d", field2d, PDI_OUT, "field3d", field3d, PDI_OUT, NULL);
		}
	}

	PDI_finalize();
	PC_tree_destroy(&conf);
	MPI_Finalize();

	return EXIT_SUCCESS;
}
