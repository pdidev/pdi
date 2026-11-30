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
#include <cstdio>
#include <cstdlib>
#include <pdi.h>

// MPI is initialized without MPI_THREAD_MULTIPLE, so that subfiling can not be used whether HDF5 has the subfiling driver or not:
// the STOP policy must report an error and the CONTINUE one write a standard HDF5 file.
constexpr char CONFIG_YAML[] = R"(
logging: trace
metadata:
  rank: int
data:
  values: {type: array, subtype: int, size: 4}
plugins:
  mpi:
  decl_hdf5:
    - file: subfiling_stop.h5
      on_event: stop
      communicator: $MPI_COMM_WORLD
      subfiling: {count: 2, policy: STOP}
      datasets:
        values: {type: array, subtype: int, size: [2, 4]}
      write:
        values:
          dataset_selection: {start: [$rank, 0], size: [1, 4]}
    - file: subfiling_continue.h5
      on_event: continue
      communicator: $MPI_COMM_WORLD
      subfiling: {count: 2, policy: CONTINUE}
      datasets:
        values: {type: array, subtype: int, size: [2, 4]}
      write:
        values:
          dataset_selection: {start: [$rank, 0], size: [1, 4]}
)";

int main(int argc, char* argv[])
{
	MPI_Init(&argc, &argv);
	int provided;
	MPI_Query_thread(&provided);
	if (provided >= MPI_THREAD_MULTIPLE) {
		printf("MPI provides MPI_THREAD_MULTIPLE without being asked to, the policies can not be tested\n");
		MPI_Abort(MPI_COMM_WORLD, EXIT_FAILURE);
	}

	PC_tree_t conf = PC_parse_string(CONFIG_YAML);
	PDI_init(conf);
	PDI_errhandler(PDI_NULL_HANDLER);

	int rank;
	MPI_Comm_rank(MPI_COMM_WORLD, &rank);
	PDI_expose("rank", &rank, PDI_OUT);

	int values[4] = {rank, rank, rank, rank};
	PDI_share("values", values, PDI_OUT);
	PDI_status_t stop_status = PDI_event("stop");
	PDI_status_t continue_status = PDI_event("continue");
	PDI_reclaim("values");

	PDI_finalize();
	PC_tree_destroy(&conf);
	MPI_Finalize();

	if (stop_status == PDI_OK) {
		printf("the STOP policy did not report that subfiling can not be used\n");
		return EXIT_FAILURE;
	}
	if (continue_status != PDI_OK) {
		printf("the CONTINUE policy reported an error\n");
		return EXIT_FAILURE;
	}
	if (std::system("test -f subfiling_continue.h5")) {
		printf("the CONTINUE policy did not write subfiling_continue.h5\n");
		return EXIT_FAILURE;
	}
	if (!std::system("ls subfiling_continue.h5.subfile_* > /dev/null 2>&1")) {
		printf("the CONTINUE policy used subfiling\n");
		return EXIT_FAILURE;
	}
	return EXIT_SUCCESS;
}
