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

/* In these tests, Kokkos views are written to and read from HDF5 files by the Decl'HDF5 plugin.
 *
 * - BlocksWithGhostCells is the sequential version of decl_hdf5_mpi_test_08: the blocks that the ranks of an MPI
 *   application would write are written one after the other in the same global dataset. Each block is a view with
 *   ghost cells, only its interior is written (memory_selection).
 * - PaddedView checks that the padding of a view does not end up in the file.
 *
 * (The Kokkos plugin provides the `kokkos_view` datatype.)
 *
 * The views are in the default memory space: in device memory with a GPU backend, where they go through a host mirror.
 */

#include <cstddef>
#include <filesystem>
#include <string>
#include <utility>
#include <vector>

#include <hdf5.h>

#include <gtest/gtest.h>

#include <Kokkos_Core.hpp>

#include <pdi.h>
#include <pdi/kokkos.h>
#include <pdi/testing.h>

namespace {

using Field = Kokkos::View<double**, Kokkos::LayoutRight>;

constexpr int NI = 5;  // block size, fastest dimension
constexpr int NJ = 4;  // block size
constexpr int HALO = 1; // ghost cells on each side
constexpr double GHOST = -1.;

/// The value of an element of a block
KOKKOS_INLINE_FUNCTION double block_value(int iteration, int block, int j, int i)
{
	return 1000. * iteration + 100. * block + 10. * j + i;
}

/// Fills the interior of a block with its values and the ghost cells with GHOST
struct Fill_block {
	Field view;

	int iteration;

	int block;

	KOKKOS_INLINE_FUNCTION void operator() (const int j, const int i) const
	{
		const bool interior = j >= HALO && j < HALO + NJ && i >= HALO && i < HALO + NI;
		view(j, i) = interior ? block_value(iteration, block, j - HALO, i - HALO) : GHOST;
	}
};

/// Fills a view with a constant
struct Fill_constant {
	Field view;

	double value;

	KOKKOS_INLINE_FUNCTION void operator() (const int j, const int i) const { view(j, i) = value; }
};

/// Fills a view with 10 * j + i
struct Fill_index {
	Field view;

	KOKKOS_INLINE_FUNCTION void operator() (const int j, const int i) const { view(j, i) = 10. * j + i; }
};

template <class Functor>
void fill(const Field& view, const Functor& functor)
{
	Kokkos::parallel_for(
		"fill",
		Kokkos::MDRangePolicy<Kokkos::Rank<2>>({0, 0}, {static_cast<int>(view.extent(0)), static_cast<int>(view.extent(1))}),
		functor
	);
}

/// A copy of a view in host memory, through a dense view as the view may be padded
Kokkos::View<double**, Kokkos::LayoutRight, Kokkos::HostSpace> host_copy(const Field& view)
{
	Field dense("dense", view.extent(0), view.extent(1));
	Kokkos::deep_copy(dense, view);
	return Kokkos::create_mirror_view_and_copy(Kokkos::HostSpace{}, dense);
}

/// A dataset of a file, as it is in the file: its dimensions and its content
struct Dataset {
	std::vector<hsize_t> dims;

	std::vector<double> values;
};

/// Reads a dataset of doubles with the HDF5 library only (no PDI)
Dataset read_dataset(const std::string& filename, const std::string& name)
{
	Dataset result;
	hid_t file = H5Fopen(filename.c_str(), H5F_ACC_RDONLY, H5P_DEFAULT);
	EXPECT_LE(0, file) << "unable to open " << filename;
	hid_t dataset = H5Dopen2(file, name.c_str(), H5P_DEFAULT);
	EXPECT_LE(0, dataset) << "unable to open dataset " << name;
	if (0 <= dataset) {
		hid_t space = H5Dget_space(dataset);
		result.dims.resize(H5Sget_simple_extent_ndims(space));
		H5Sget_simple_extent_dims(space, result.dims.data(), nullptr);
		result.values.resize(H5Sget_simple_extent_npoints(space));
		EXPECT_LE(0, H5Dread(dataset, H5T_NATIVE_DOUBLE, H5S_ALL, H5S_ALL, H5P_DEFAULT, result.values.data()));
		H5Sclose(space);
		H5Dclose(dataset);
	}
	if (0 <= file) H5Fclose(file);
	return result;
}

} // namespace

class DeclHdf5Kokkos: public ::PDI::PdiTest
{};

/// Blocks of a global array, each in a view with ghost cells, written and read in a same file
TEST_F(DeclHdf5Kokkos, BlocksWithGhostCells)
{
	InitPdi(PC_parse_string(R"==(
logging: trace
metadata:
  ni: int
  nj: int
  nit: int
  njt: int
  istart: int
  jstart: int
  iter_saved: int
data:
  field: { type: kokkos_view, subtype: double, rank: 2 }
plugins:
  kokkos:
  decl_hdf5:
    - file: decl_hdf5_kokkos_blocks.h5
      collision_policy: write_into
      on_event: write
      datasets:
        timestep.*/field: { type: array, subtype: double, size: [$njt, $nit] }
      write:
        field:
          memory_selection: { start: [1, 1], size: [$nj, $ni] }
          dataset_selection: { start: [$jstart, $istart] }
          dataset: timestep${iter_saved:05}/field
    - file: decl_hdf5_kokkos_blocks.h5
      on_event: read
      read:
        field:
          memory_selection: { start: [1, 1], size: [$nj, $ni] }
          dataset_selection: { start: [$jstart, $istart] }
          dataset: timestep${iter_saved:05}/field
)=="));

	constexpr int ITERATIONS = 3;
	int ni = NI;
	int nj = NJ;
	int nit = 2 * NI;
	int njt = 2 * NJ;
	PDI_expose("ni", &ni, PDI_OUT);
	PDI_expose("nj", &nj, PDI_OUT);
	PDI_expose("nit", &nit, PDI_OUT);
	PDI_expose("njt", &njt, PDI_OUT);

	Field field("field", NJ + 2 * HALO, NI + 2 * HALO);
	for (int iteration = 0; iteration < ITERATIONS; ++iteration) {
		PDI_expose("iter_saved", &iteration, PDI_OUT);
		for (int block = 0; block < 4; ++block) {
			int jstart = (block / 2) * NJ;
			int istart = (block % 2) * NI;
			PDI_expose("jstart", &jstart, PDI_OUT);
			PDI_expose("istart", &istart, PDI_OUT);

			fill(field, Fill_block{field, iteration, block});
			// as PDI_multi_expose: share the view, trigger the event, give the view back
			auto shared = PDI::kokkos::share("field", field, PDI_OUT);
			ASSERT_EQ(PDI_OK, shared.status());
			ASSERT_EQ(PDI_OK, PDI_event("write"));
			ASSERT_EQ(PDI_OK, shared.reclaim());
		}
	}
	FinalizePdi(); // closes the files: nothing but the file is used below

	// what is in the file, as seen by HDF5 only: the global array without the ghost cells
	ASSERT_TRUE(std::filesystem::exists("decl_hdf5_kokkos_blocks.h5"));
	for (int iteration = 0; iteration < ITERATIONS; ++iteration) {
		char name[32];
		std::snprintf(name, sizeof(name), "timestep%05d/field", iteration);
		Dataset dataset = read_dataset("decl_hdf5_kokkos_blocks.h5", name);
		ASSERT_EQ((std::vector<hsize_t>{2 * NJ, 2 * NI}), dataset.dims);
		for (int jj = 0; jj < 2 * NJ; ++jj) {
			for (int ii = 0; ii < 2 * NI; ++ii) {
				int block = (jj / NJ) * 2 + ii / NI;
				EXPECT_EQ(block_value(iteration, block, jj % NJ, ii % NI), dataset.values[jj * 2 * NI + ii]) << name << " at " << jj << "," << ii;
			}
		}
	}
}

/// Reading blocks back into views with ghost cells leaves the ghost cells alone
TEST_F(DeclHdf5Kokkos, ReadBlocksKeepsGhostCells)
{
	// write the global array with the plugin, from a single view without ghost cells
	InitPdi(PC_parse_string(R"==(
logging: trace
metadata:
  ni: int
  nj: int
  istart: int
  jstart: int
data:
  global: { type: kokkos_view, subtype: double, rank: 2 }
  field: { type: kokkos_view, subtype: double, rank: 2 }
plugins:
  kokkos:
  decl_hdf5:
    - file: decl_hdf5_kokkos_read.h5
      on_event: write
      write: [ global ]
    - file: decl_hdf5_kokkos_read.h5
      on_event: read
      read:
        field:
          dataset: global
          memory_selection: { start: [1, 1], size: [$nj, $ni] }
          dataset_selection: { start: [$jstart, $istart] }
)=="));

	Field global("global", 2 * NJ, 2 * NI);
	fill(global, Fill_index{global});
	{
		auto shared = PDI::kokkos::share("global", global, PDI_OUT);
		ASSERT_EQ(PDI_OK, shared.status());
		ASSERT_EQ(PDI_OK, PDI_event("write"));
	}

	int ni = NI;
	int nj = NJ;
	PDI_expose("ni", &ni, PDI_OUT);
	PDI_expose("nj", &nj, PDI_OUT);

	for (int block = 0; block < 4; ++block) {
		int jstart = (block / 2) * NJ;
		int istart = (block % 2) * NI;
		PDI_expose("jstart", &jstart, PDI_OUT);
		PDI_expose("istart", &istart, PDI_OUT);

		Field field("field", NJ + 2 * HALO, NI + 2 * HALO);
		fill(field, Fill_constant{field, GHOST});
		{
			auto shared = PDI::kokkos::share("field", field, PDI_IN);
			ASSERT_EQ(PDI_OK, shared.status());
			ASSERT_EQ(PDI_OK, PDI_event("read"));
		}

		auto host = host_copy(field);
		for (int j = 0; j < NJ + 2 * HALO; ++j) {
			for (int i = 0; i < NI + 2 * HALO; ++i) {
				const bool interior = j >= HALO && j < HALO + NJ && i >= HALO && i < HALO + NI;
				const double expected = interior ? 10. * (jstart + j - HALO) + (istart + i - HALO) : GHOST;
				EXPECT_EQ(expected, host(j, i)) << "block " << block << " at " << j << "," << i;
			}
		}
	}
}

/// The padding of a view is not written: the dataset has the shape of the view, not of its allocation
TEST_F(DeclHdf5Kokkos, PaddedView)
{
	InitPdi(PC_parse_string(R"==(
logging: trace
data:
  field: { type: kokkos_view, subtype: double, rank: 2 }
plugins:
  kokkos:
  decl_hdf5:
    - file: decl_hdf5_kokkos_padded.h5
      on_event: write
      write: [ field ]
    - file: decl_hdf5_kokkos_padded.h5
      on_event: read
      read: [ field ]
)=="));

	// Kokkos only pads the rows that are longer than half its alignment (8 doubles)
	Field padded(Kokkos::view_alloc("padded", Kokkos::AllowPadding), 3, 10);
	RecordProperty("row_stride", static_cast<int>(padded.stride(0)));
	if (padded.stride(0) == 10) GTEST_SKIP() << "This Kokkos backend does not pad the views";
	fill(padded, Fill_index{padded});
	{
		auto shared = PDI::kokkos::share("field", padded, PDI_OUT);
		ASSERT_EQ(PDI_OK, shared.status());
		ASSERT_EQ(PDI_OK, PDI_event("write"));
	}

	// the file has the 3x10 elements of the view, not the padding
	{
		Dataset dataset = read_dataset("decl_hdf5_kokkos_padded.h5", "field");
		ASSERT_EQ((std::vector<hsize_t>{3, 10}), dataset.dims);
		for (int j = 0; j < 3; ++j) {
			for (int i = 0; i < 10; ++i) {
				EXPECT_EQ(10. * j + i, dataset.values[j * 10 + i]);
			}
		}
	}

	// and it is read back in a padded view
	Field read_back(Kokkos::view_alloc("read_back", Kokkos::AllowPadding), 3, 10);
	fill(read_back, Fill_constant{read_back, GHOST});
	{
		auto shared = PDI::kokkos::share("field", read_back, PDI_IN);
		ASSERT_EQ(PDI_OK, shared.status());
		ASSERT_EQ(PDI_OK, PDI_event("read"));
	}
	auto host = host_copy(read_back);
	for (int j = 0; j < 3; ++j) {
		for (int i = 0; i < 10; ++i) {
			EXPECT_EQ(10. * j + i, host(j, i));
		}
	}
}

/// The same, through the path of views that the host can not access (forced here, so it also runs without a GPU):
/// a padded view is made dense in its memory space, copied to a host mirror, and copied back after a read
TEST_F(DeclHdf5Kokkos, PaddedViewThroughMirror)
{
	InitPdi(PC_parse_string(R"==(
logging: trace
data:
  field: { type: kokkos_view, subtype: double, rank: 2 }
plugins:
  kokkos:
  decl_hdf5:
    - file: decl_hdf5_kokkos_mirror.h5
      on_event: write
      write: [ field ]
    - file: decl_hdf5_kokkos_mirror.h5
      on_event: read
      read: [ field ]
)=="));

	Field padded(Kokkos::view_alloc("padded", Kokkos::AllowPadding), 3, 10);
	if (padded.stride(0) == 10) GTEST_SKIP() << "This Kokkos backend does not pad the views";
	fill(padded, Fill_index{padded});
	{
		PDI::kokkos::Shared_view<Field, true> shared("field", padded, PDI_OUT);
		ASSERT_EQ(PDI_OK, shared.status());
		ASSERT_EQ(PDI_OK, PDI_event("write"));
	}
	Dataset dataset = read_dataset("decl_hdf5_kokkos_mirror.h5", "field");
	ASSERT_EQ((std::vector<hsize_t>{3, 10}), dataset.dims);
	for (int j = 0; j < 3; ++j) {
		for (int i = 0; i < 10; ++i) {
			EXPECT_EQ(10. * j + i, dataset.values[j * 10 + i]);
		}
	}

	Field read_back(Kokkos::view_alloc("read_back", Kokkos::AllowPadding), 3, 10);
	fill(read_back, Fill_constant{read_back, GHOST});
	{
		PDI::kokkos::Shared_view<Field, true> shared("field", read_back, PDI_IN);
		ASSERT_EQ(PDI_OK, shared.status());
		ASSERT_EQ(PDI_OK, PDI_event("read"));
	}
	auto host = host_copy(read_back);
	for (int j = 0; j < 3; ++j) {
		for (int i = 0; i < 10; ++i) {
			EXPECT_EQ(10. * j + i, host(j, i));
		}
	}
}

/// PDI must be finalized before Kokkos: the views held by PDI would outlive it otherwise
int main(int argc, char** argv)
{
	::testing::InitGoogleTest(&argc, argv);
	Kokkos::ScopeGuard kokkos(argc, argv);
	return RUN_ALL_TESTS();
}
