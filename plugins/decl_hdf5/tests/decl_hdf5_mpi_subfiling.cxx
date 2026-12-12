/*******************************************************************************
 * Copyright (C) 2026 Commissariat a l'energie atomique et aux energies alternatives (CEA)
 * All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions are met:
 * * Redistributions of source code must retain the above copyright
 *   notice, this list of conditions and the following disclaimer.
 * * Redistributions in binary form must reproduce the above copyright
 *   notice, this list of conditions and the following disclaimer in the
 *   forcumentation and/or other materials provided with the distribution.
 * * Neither the name of CEA nor the names of its contributors may be used to
 *   enforrse or promote products derived from this software without specific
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

#include <mpi.h>
#include <algorithm>
#include <cstdlib>
#include <string>
#include <hdf5.h>
#include <pdi.h>

#define IMX 50
#define JMX 40
#define NI_GHOST 1
#define NJ_GHOST 2
#define DIM 2

constexpr char CONFIG_YAML[] = R"(
logging: trace
metadata:
  input: int
  ni: int
  nj: int
  nig: int
  njg: int
  nit: int
  njt: int
  istart: int
  jstart: int
data:
  reals:
    type: array
    subtype: double
    size: [$nj + 2*$njg, $ni + 2*$nig]
    subsize: [$nj, $ni]
    start: [$njg, $nig]
  values:
    type: array
    subtype: int
    size: [$nj + 2*$njg, $ni + 2*$nig]
    subsize: [$nj, $ni]
    start: [$njg, $nig]
plugins:
  mpi:
  decl_hdf5:
    - file: subfiling_reals.h5
      communicator: $MPI_COMM_WORLD
      subfiling:
        stripe_size: 4096
        count: 4
        ioc_selection: {EVERY_NTH_RANK: 2}
      datasets:
        reals: {type: array, subtype: double, size: [$njt, $nit]}
      write:
        reals:
          dataset_selection: {start: [$jstart, $istart]}
    - file: subfiling_values.h5
      communicator: $MPI_COMM_WORLD
      subfiling:
        stripe_size: 4096
        count: 2
        ioc_selection: {TOTAL: 2}
      datasets:
        values: {type: array, subtype: int, size: [$njt, $nit]}
      write:
        values:
          dataset_selection: {start: [$jstart, $istart]}
    - file: subfiling_one_per_node.h5
      communicator: $MPI_COMM_WORLD
      subfiling:
        count: 4
        ioc_selection: ONE_PER_NODE
      datasets:
        values: {type: array, subtype: int, size: [$njt, $nit]}
      write:
        values:
          dataset_selection: {start: [$jstart, $istart]}
    - file: subfiling_n_per_node.h5
      communicator: $MPI_COMM_WORLD
      subfiling:
        count: 4
        ioc_selection: {N_PER_NODE: 2}
      datasets:
        values: {type: array, subtype: int, size: [$njt, $nit]}
      write:
        values:
          dataset_selection: {start: [$jstart, $istart]}
    - file: subfiling_n_per_node_env.h5
      communicator: $MPI_COMM_WORLD
      subfiling:
        count: 4
        ioc_selection: N_PER_NODE
      datasets:
        values: {type: array, subtype: int, size: [$njt, $nit]}
      write:
        values:
          dataset_selection: {start: [$jstart, $istart]}
    - file: subfiling_short_form.h5
      communicator: $MPI_COMM_WORLD
      subfiling: 2
      datasets:
        values: {type: array, subtype: int, size: [$njt, $nit]}
      write:
        values:
          dataset_selection: {start: [$jstart, $istart]}
)";

int main(int argc, char* argv[])
{
#ifndef H5_HAVE_SUBFILING_VFD
	return 77; // skipped: this HDF5 has no subfiling driver
#endif
	const int icst = -1; /// constants values in the ghost nodes
	const double rcst = -1.01;

	int nig = NI_GHOST, njg = NJ_GHOST;
	int ni = IMX, nj = JMX;
	int values[JMX + 2 * NJ_GHOST][IMX + NI_GHOST * 2] = {{0}}, cp_values[JMX + 2 * NJ_GHOST][IMX + NI_GHOST * 2] = {{0}};
	double reals[JMX + 2 * NJ_GHOST][IMX + NI_GHOST * 2] = {{0}}, cp_reals[JMX + 2 * NJ_GHOST][IMX + NI_GHOST * 2] = {{0}};
	int i, j, input;
	int nit, njt;

	/// MPI and parallel data or info
	int dims[DIM], coord[DIM], periodic[DIM];
	int istart, jstart;
	MPI_Comm comm2D;
	periodic[0] = 0;
	periodic[1] = 0;
	dims[0] = 2;
	dims[1] = 2;

	// the environment of the caller must not change the number of IOCs
	unsetenv("H5FD_SUBFILING_IOC_PER_NODE");
	unsetenv("H5FD_SUBFILING_IOC_SELECTION_CRITERIA");

	int provided;
	MPI_Init_thread(&argc, &argv, MPI_THREAD_MULTIPLE, &provided);

	if (provided != MPI_THREAD_MULTIPLE) {
		printf("provided level = %d, required level = %d\n", provided, MPI_THREAD_MULTIPLE);
		return -1;
	}
	PC_tree_t conf = PC_parse_string(CONFIG_YAML);
	MPI_Comm world = MPI_COMM_WORLD;
	PDI_init(conf);
	int rank;
	MPI_Comm_rank(world, &rank);

	int size;
	MPI_Comm_size(world, &size);
	if (size != 4) {
		printf("Run on 4 procs only.");
		MPI_Abort(MPI_COMM_WORLD, -1);
	}
	PDI_expose("nproc", &size, PDI_OUT);

	// count the nodes as HDF5 does, for ONE_PER_NODE and N_PER_NODE
	MPI_Comm node_comm;
	MPI_Comm_split_type(world, MPI_COMM_TYPE_SHARED, 0, MPI_INFO_NULL, &node_comm);
	int node_rank;
	MPI_Comm_rank(node_comm, &node_rank);
	MPI_Comm_free(&node_comm);
	int is_node_leader = (node_rank == 0);
	int nodes;
	MPI_Allreduce(&is_node_leader, &nodes, 1, MPI_INT, MPI_SUM, world);

	MPI_Cart_create(world, DIM, dims, periodic, 0, &comm2D);
	MPI_Cart_coords(comm2D, rank, DIM, coord);

	istart = coord[1] * ni;
	jstart = coord[0] * nj;

	nit = 2 * ni;
	njt = 2 * nj;

	PDI_expose("nig", &nig, PDI_OUT); /// Ghost cells
	PDI_expose("njg", &njg, PDI_OUT);

	PDI_expose("ni", &ni, PDI_OUT); /// Size of the portion of the array for a given MPI task
	PDI_expose("nj", &nj, PDI_OUT);

	PDI_expose("nit", &nit, PDI_OUT); ///  size of the distributed array
	PDI_expose("njt", &njt, PDI_OUT);

	PDI_expose("istart", &istart, PDI_OUT); /// offset
	PDI_expose("jstart", &jstart, PDI_OUT);

	// Fill arrays
	for (j = 0; j < nj + 2 * njg; ++j) {
		for (i = 0; i < ni + 2 * nig; ++i) {
			cp_values[j][i] = icst;
			cp_reals[j][i] = rcst; /// array initialized with const values
		}
	}
	/// Values and reals == 0 in the ghost.
	double cst = -rcst;
	for (j = njg; j < nj + njg; ++j) {
		for (i = nig; i < ni + nig; ++i) {
			values[j][i] = (i + coord[1] * ni - nig) + (j + coord[0] * nj - njg) * 10;
			reals[j][i] = (i + coord[1] * ni - nig) * cst + (j + coord[0] * nj - njg) * 10 * cst;
		}
	}

	PDI_expose("rank", &rank, PDI_OUT);
	PDI_expose("input", &input, PDI_OUT);

	///  Test that export/exchange works
	PDI_multi_expose("", "reals", &reals, PDI_OUT, "values", &values, PDI_INOUT, NULL);

	PDI_finalize();
	PC_tree_destroy(&conf);
	MPI_Finalize();

	if (std::system("grep -qw \"subfile_count=4\" subfiling_reals.h5.subfile_*.config")) {
		return EXIT_FAILURE;
	}
	if (std::system("grep -qw \"aggregator_count=2\" subfiling_reals.h5.subfile_*.config")) {
		return EXIT_FAILURE;
	}
	if (std::system("grep -qw \"subfile_count=2\" subfiling_values.h5.subfile_*.config")) {
		return EXIT_FAILURE;
	}
	if (std::system("grep -qw \"aggregator_count=2\" subfiling_values.h5.subfile_*.config")) {
		return EXIT_FAILURE;
	}
	if (std::system("grep -qw \"subfile_count=4\" subfiling_one_per_node.h5.subfile_*.config")) {
		return EXIT_FAILURE;
	}
	// the number of IOCs is limited by the number of subfiles
	if (std::system(("grep -qw \"aggregator_count=" + std::to_string(std::min(nodes, 4)) + "\" subfiling_one_per_node.h5.subfile_*.config").c_str()))
	{
		return EXIT_FAILURE;
	}
	if (std::system("grep -qw \"subfile_count=4\" subfiling_n_per_node.h5.subfile_*.config")) {
		return EXIT_FAILURE;
	}
	if (std::system(("grep -qw \"aggregator_count=" + std::to_string(std::min(2 * nodes, 4)) + "\" subfiling_n_per_node.h5.subfile_*.config").c_str()
	    ))
	{
		return EXIT_FAILURE;
	}
	if (std::system("grep -qw \"subfile_count=4\" subfiling_n_per_node_env.h5.subfile_*.config")) {
		return EXIT_FAILURE;
	}
	// without H5FD_SUBFILING_IOC_PER_NODE, HDF5 uses one IOC per node
	if (std::system(("grep -qw \"aggregator_count=" + std::to_string(std::min(nodes, 4)) + "\" subfiling_n_per_node_env.h5.subfile_*.config").c_str()
	    ))
	{
		return EXIT_FAILURE;
	}
	if (std::system("grep -qw \"subfile_count=2\" subfiling_short_form.h5.subfile_*.config")) {
		return EXIT_FAILURE;
	}
	// without ioc_selection, HDF5 uses ONE_PER_NODE
	if (std::system(("grep -qw \"aggregator_count=" + std::to_string(std::min(nodes, 2)) + "\" subfiling_short_form.h5.subfile_*.config").c_str())) {
		return EXIT_FAILURE;
	}
}
