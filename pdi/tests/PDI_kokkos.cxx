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

#include <algorithm>
#include <cstdint>
#include <cstdlib>
#include <iostream>
#include <numeric>
#include <string>
#include <utility>
#include <vector>

#include <gmock/gmock.h>
#include <gtest/gtest.h>

#include <Kokkos_Core.hpp>

#include <paraconf.h>

#include <pdi.h>
#include <pdi/array_datatype.h>
#include <pdi/context.h>
#include <pdi/data_descriptor.h>
#include <pdi/error.h>
#include <pdi/kokkos.h>
#include <pdi/logger.h>
#include <pdi/plugin.h>
#include <pdi/ref_any.h>
#include <pdi/scalar_datatype.h>
#include <pdi/testing.h>

using testing::HasSubstr;

namespace {

/// What the probe plugin saw of a shared data
struct Seen {
	std::string name;

	/// Address of the data
	const void* address = nullptr;

	/// Whether write access was available
	bool writable = false;

	/// size and subsize of each dimension of the array, outermost first
	std::vector<size_t> sizes;
	std::vector<size_t> subsizes;

	/// Kind and size of the elements
	PDI::Scalar_kind kind = PDI::Scalar_kind::UNKNOWN;
	size_t element_size = 0;

	/// The values of the used elements (in C order) if they are doubles
	std::vector<double> values;
};

/// What the probe saw, in sharing order
std::vector<Seen> g_seen;

/// The value that the probe writes in writable data
constexpr double PROBE_VALUE = 7.;

/// A plugin that records the typed data it is notified of, and fills writable data with PROBE_VALUE
struct kokkos_probe_plugin: PDI::Plugin {
	static const char* pretty_name() { return "kokkos_probe"; }

	kokkos_probe_plugin(PDI::Logger& logger, PDI::Context& ctx, PC_tree_t)
		: PDI::Plugin{logger, ctx}
	{
		ctx.on_data([](const std::string& name, PDI::Ref ref) { probe(name, ref); });
	}

	static void probe(const std::string& name, PDI::Ref ref)
	{
		Seen seen;
		seen.name = name;
		PDI::Datatype_sptr type = ref.type();
		while (auto&& array = std::dynamic_pointer_cast<const PDI::Array_datatype>(type)) {
			seen.sizes.emplace_back(array->size());
			seen.subsizes.emplace_back(array->subsize());
			type = array->subtype();
		}
		auto&& scalar = std::dynamic_pointer_cast<const PDI::Scalar_datatype>(type);
		if (!scalar) throw PDI::Type_error{"The probe expects arrays of scalars, got {}", ref.type()->debug_string()};
		seen.kind = scalar->kind();
		seen.element_size = scalar->datasize();

		// visits the used elements in C order
		auto visit = [&](auto&& func) {
			std::vector<size_t> index(seen.sizes.size(), 0);
			const size_t total = std::accumulate(seen.subsizes.begin(), seen.subsizes.end(), size_t{1}, std::multiplies<>{});
			for (size_t n = 0; n < total; ++n) {
				size_t offset = 0;
				for (size_t d = 0; d < index.size(); ++d) {
					offset = offset * seen.sizes[d] + index[d];
				}
				func(offset);
				for (size_t d = index.size(); d-- > 0;) {
					if (++index[d] < seen.subsizes[d]) break;
					index[d] = 0;
				}
			}
		};

		if (PDI::Ref_r readable{ref}) {
			seen.address = readable.get();
			if (seen.kind == PDI::Scalar_kind::FLOAT && seen.element_size == sizeof(double)) {
				visit([&](size_t offset) { seen.values.emplace_back(static_cast<const double*>(readable.get())[offset]); });
			}
		}
		if (PDI::Ref_w writable{ref}) {
			seen.address = writable.get();
			seen.writable = true;
			if (seen.kind == PDI::Scalar_kind::FLOAT && seen.element_size == sizeof(double)) {
				visit([&](size_t offset) { static_cast<double*>(writable.get())[offset] = PROBE_VALUE; });
			}
		}
		g_seen.emplace_back(std::move(seen));
	}
};

} // namespace

PDI_PLUGIN(kokkos_probe)

/// A view in the default memory space: device memory with a GPU backend, host memory otherwise
using DefaultView = Kokkos::View<double**, Kokkos::LayoutRight>;

constexpr bool DEFAULT_IS_HOST = Kokkos::SpaceAccessibility<Kokkos::HostSpace, DefaultView::memory_space>::accessible;

/// Fills a view from the default execution space (functors, as lambdas are not allowed in test bodies with CUDA)
struct Fill_default {
	DefaultView view;

	double base;

	KOKKOS_INLINE_FUNCTION void operator() (const int i, const int j) const { view(i, j) = base + 10. * i + j; }
};

void fill_default(const DefaultView& view, double base)
{
	Kokkos::parallel_for(
		"fill",
		Kokkos::MDRangePolicy<Kokkos::Rank<2>>({0, 0}, {static_cast<int>(view.extent(0)), static_cast<int>(view.extent(1))}),
		Fill_default{view, base}
	);
}

/// A copy of a view of the default memory space in host memory (through a dense view: the view may be padded)
Kokkos::View<double**, Kokkos::LayoutRight, Kokkos::HostSpace> host_copy(const DefaultView& view)
{
	DefaultView dense("dense", view.extent(0), view.extent(1));
	Kokkos::deep_copy(dense, view);
	return Kokkos::create_mirror_view_and_copy(Kokkos::HostSpace{}, dense);
}

class KokkosView: public ::PDI::PdiTest
{
protected:
	using Host = Kokkos::HostSpace;
	using View2 = Kokkos::View<double**, Kokkos::LayoutRight, Host>;

	void SetUp() override
	{
		g_seen.clear();
		InitPdi(PC_parse_string(R"==(
logging: trace
metadata:
  meta_view: { type: kokkos_view, subtype: double, rank: 2 }
data:
  field: { type: kokkos_view, subtype: double, rank: 2 }
  row: { type: kokkos_view, subtype: double, rank: 1 }
  cube: kokkos_view
  ints: { type: kokkos_view, subtype: int32_t, rank: 1 }
  wrong_rank: { type: kokkos_view, subtype: double, rank: 3 }
  wrong_type: { type: kokkos_view, subtype: float, rank: 2 }
plugins:
  kokkos_probe:
)=="));
	}

	static View2 make_field(size_t rows = 3, size_t cols = 4)
	{
		View2 field("field", rows, cols);
		for (size_t i = 0; i < rows; ++i) {
			for (size_t j = 0; j < cols; ++j) {
				field(i, j) = static_cast<double>(10 * i + j);
			}
		}
		return field;
	}
};

/// A shared view is seen by plugins as an array in the very memory of the view: nothing is copied
TEST_F(KokkosView, ZeroCopy)
{
	View2 field = make_field();
	ASSERT_EQ(PDI_OK, PDI::kokkos::expose("field", field, PDI_OUT));

	ASSERT_EQ(1, g_seen.size());
	auto&& seen = g_seen[0];
	EXPECT_EQ(field.data(), seen.address);
	EXPECT_EQ((std::vector<size_t>{3, 4}), seen.sizes);
	EXPECT_EQ((std::vector<size_t>{3, 4}), seen.subsizes);
	EXPECT_EQ(PDI::Scalar_kind::FLOAT, seen.kind);
	std::vector<double> expected(field.data(), field.data() + 12);
	EXPECT_EQ(expected, seen.values);
	EXPECT_FALSE(seen.writable);
	// PDI no longer holds the view
	EXPECT_EQ(1, field.use_count());
}

/// The view stays alive between share and reclaim, even if the application drops its own
TEST_F(KokkosView, SharingHoldsTheView)
{
	double* address = nullptr;
	{
		View2 field = make_field();
		address = field.data();
		auto shared = PDI::kokkos::share("field", field, PDI_OUT);
		ASSERT_EQ(PDI_OK, shared.status());
		EXPECT_GT(field.use_count(), 1);
		ASSERT_EQ(1, g_seen.size());
		EXPECT_EQ(address, g_seen[0].address);
		EXPECT_EQ(PDI_OK, shared.reclaim());
		EXPECT_EQ(1, field.use_count());
	}
}

/// Write access (PDI_IN) modifies the view
TEST_F(KokkosView, WriteAccess)
{
	View2 field = make_field();
	ASSERT_EQ(PDI_OK, PDI::kokkos::expose("field", field, PDI_IN));

	ASSERT_EQ(1, g_seen.size());
	EXPECT_TRUE(g_seen[0].writable);
	EXPECT_EQ(field.data(), g_seen[0].address);
	for (size_t i = 0; i < 3; ++i) {
		for (size_t j = 0; j < 4; ++j) {
			EXPECT_EQ(PROBE_VALUE, field(i, j));
		}
	}
}

/// Padded views are arrays with unused elements, still in the same memory
TEST_F(KokkosView, PaddedView)
{
	// Kokkos only pads the rows that are longer than half its alignment (8 doubles)
	View2 field(Kokkos::view_alloc("padded", Kokkos::AllowPadding), 3, 10);
	if (field.stride(0) == 10) GTEST_SKIP() << "This Kokkos backend does not pad the views";
	for (size_t i = 0; i < 3; ++i) {
		for (size_t j = 0; j < 10; ++j) {
			field(i, j) = static_cast<double>(100 * i + j);
		}
	}
	ASSERT_EQ(PDI_OK, PDI::kokkos::expose("field", field, PDI_OUT));

	ASSERT_EQ(1, g_seen.size());
	auto&& seen = g_seen[0];
	EXPECT_EQ(field.data(), seen.address);
	EXPECT_EQ((std::vector<size_t>{3, field.stride(0)}), seen.sizes);
	EXPECT_LT(10, seen.sizes[1]);
	EXPECT_EQ((std::vector<size_t>{3, 10}), seen.subsizes);
	ASSERT_EQ(30, seen.values.size());
	for (size_t i = 0; i < 3; ++i) {
		for (size_t j = 0; j < 10; ++j) {
			EXPECT_EQ(field(i, j), seen.values[i * 10 + j]);
		}
	}
}

/// Subviews are shared in place, with an offset address
TEST_F(KokkosView, Subviews)
{
	View2 field = make_field(4, 4);

	// a range of rows
	auto rows = Kokkos::subview(field, std::make_pair(1, 3), Kokkos::ALL);
	ASSERT_EQ(PDI_OK, PDI::kokkos::expose("field", rows, PDI_OUT));
	ASSERT_EQ(1, g_seen.size());
	EXPECT_EQ(&field(1, 0), g_seen[0].address);
	EXPECT_EQ((std::vector<size_t>{2, 4}), g_seen[0].subsizes);
	EXPECT_EQ(10., g_seen[0].values[0]);
	EXPECT_EQ(23., g_seen[0].values[7]);

	// a single row is a view of rank 1
	auto row = Kokkos::subview(field, 2, Kokkos::ALL);
	ASSERT_EQ(PDI_OK, PDI::kokkos::expose("row", row, PDI_OUT));
	ASSERT_EQ(2, g_seen.size());
	EXPECT_EQ(&field(2, 0), g_seen[1].address);
	EXPECT_EQ((std::vector<size_t>{4}), g_seen[1].subsizes);
	EXPECT_EQ((std::vector<double>{20, 21, 22, 23}), g_seen[1].values);
}

/// Other ranks and element types, with or without declared subtype and rank
TEST_F(KokkosView, RanksAndTypes)
{
	Kokkos::View<double***, Kokkos::LayoutRight, Host> cube("cube", 2, 3, 4);
	for (size_t i = 0; i < 24; ++i) {
		cube.data()[i] = static_cast<double>(i);
	}
	ASSERT_EQ(PDI_OK, PDI::kokkos::expose("cube", cube, PDI_OUT));
	ASSERT_EQ(1, g_seen.size());
	EXPECT_EQ((std::vector<size_t>{2, 3, 4}), g_seen[0].sizes);
	EXPECT_EQ(cube.data(), g_seen[0].address);
	std::vector<double> expected(24);
	std::iota(expected.begin(), expected.end(), 0.);
	EXPECT_EQ(expected, g_seen[0].values);

	Kokkos::View<int32_t*, Kokkos::LayoutRight, Host> ints("ints", 5);
	ASSERT_EQ(PDI_OK, PDI::kokkos::expose("ints", ints, PDI_OUT));
	ASSERT_EQ(2, g_seen.size());
	EXPECT_EQ(PDI::Scalar_kind::SIGNED, g_seen[1].kind);
	EXPECT_EQ(sizeof(int32_t), g_seen[1].element_size);
	EXPECT_EQ(ints.data(), g_seen[1].address);
}

/// Views of const elements can be read but not written
TEST_F(KokkosView, ConstView)
{
	View2 field = make_field();
	Kokkos::View<const double**, Kokkos::LayoutRight, Host> const_field = field;
	EXPECT_EQ(PDI_OK, PDI::kokkos::expose("field", const_field, PDI_OUT));
	ASSERT_EQ(1, g_seen.size());
	EXPECT_EQ(field.data(), g_seen[0].address);

	EXPECT_THROW(PDI::kokkos::expose("field", const_field, PDI_IN), PDI::Permission_error);
	EXPECT_THROW(PDI::kokkos::expose("field", const_field, PDI_INOUT), PDI::Permission_error);
	EXPECT_EQ(1, field.use_count() - 1) << "the failed shares must not leak a reference to the view";
}

/// What does not match the declaration is an error that leaves the view untouched
TEST_F(KokkosView, DeclarationMismatch)
{
	View2 field = make_field();

	EXPECT_CALL(*this, PdiError(testing::_, HasSubstr("Rank of the shared view"))).Times(1);
	EXPECT_NE(PDI_OK, PDI::kokkos::expose("wrong_rank", field, PDI_OUT));

	EXPECT_CALL(*this, PdiError(testing::_, HasSubstr("differ from the declared subtype"))).Times(1);
	EXPECT_NE(PDI_OK, PDI::kokkos::expose("wrong_type", field, PDI_OUT));

	EXPECT_TRUE(g_seen.empty());
	EXPECT_EQ(1, field.use_count());
}

/// Metadata are snapshots: the content of the view is copied when it is reclaimed
TEST_F(KokkosView, MetadataSnapshot)
{
	View2 field = make_field();
	ASSERT_EQ(PDI_OK, PDI::kokkos::expose("meta_view", field, PDI_OUT));
	// PDI has copied the content, it holds no reference to the view
	EXPECT_EQ(1, field.use_count());

	field(0, 0) = -1;
	void* snapshot = nullptr;
	ASSERT_EQ(PDI_OK, PDI_access("meta_view", &snapshot, PDI_IN));
	EXPECT_NE(field.data(), snapshot);
	EXPECT_EQ(0., static_cast<double*>(snapshot)[0]);
	EXPECT_EQ(23., static_cast<double*>(snapshot)[11]);
	ASSERT_EQ(PDI_OK, PDI_release("meta_view"));
}

/// Views in the default memory space (device memory with a GPU backend) are read from a host copy.
/// No fence is needed in the application: PDI waits for the work on the view.
TEST_F(KokkosView, DefaultSpaceRead)
{
	DefaultView field("field", 3, 4);
	fill_default(field, 0.);
	ASSERT_EQ(PDI_OK, PDI::kokkos::expose("field", field, PDI_OUT));

	ASSERT_EQ(1, g_seen.size());
	auto&& seen = g_seen[0];
	if constexpr (DEFAULT_IS_HOST) {
		EXPECT_EQ(field.data(), seen.address);
	} else {
		EXPECT_NE(field.data(), seen.address);
	}
	EXPECT_EQ((std::vector<size_t>{3, 4}), seen.sizes);
	std::vector<double> expected(12);
	std::iota(expected.begin(), expected.end(), 0.);
	for (size_t i = 0; i < 12; ++i) {
		expected[i] = static_cast<double>(10 * (i / 4) + i % 4);
	}
	EXPECT_EQ(expected, seen.values);
	EXPECT_FALSE(seen.writable);
	EXPECT_EQ(1, field.use_count());
}

/// What plugins write in a view in the default memory space ends up in the view
TEST_F(KokkosView, DefaultSpaceWrite)
{
	DefaultView field("field", 3, 4);
	fill_default(field, 100.);
	ASSERT_EQ(PDI_OK, PDI::kokkos::expose("field", field, PDI_INOUT));

	ASSERT_EQ(1, g_seen.size());
	EXPECT_TRUE(g_seen[0].writable);
	// the probe saw the content of the view before it overwrote it
	EXPECT_EQ(100., g_seen[0].values[0]);
	EXPECT_EQ(123., g_seen[0].values[11]);

	EXPECT_EQ(1, field.use_count());

	// (on a host backend this "copy" is the view itself)
	auto host = host_copy(field);
	for (size_t i = 0; i < 3; ++i) {
		for (size_t j = 0; j < 4; ++j) {
			EXPECT_EQ(PROBE_VALUE, host(i, j));
		}
	}
}

/// The path for views the host can not access, forced on a host view: same results, no copy to make
TEST_F(KokkosView, ForcedMirror)
{
	View2 field = make_field();
	{
		PDI::kokkos::Shared_view<View2, true> shared("field", field, PDI_INOUT);
		ASSERT_EQ(PDI_OK, shared.status());
		ASSERT_EQ(1, g_seen.size());
		EXPECT_TRUE(g_seen[0].writable);
		EXPECT_EQ(field.data(), g_seen[0].address); // a mirror of a host view is the view itself
		EXPECT_EQ(PDI_OK, shared.reclaim());
		EXPECT_EQ(PDI_OK, shared.reclaim()); // reclaiming twice is harmless
	}
	for (size_t i = 0; i < 3; ++i) {
		for (size_t j = 0; j < 4; ++j) {
			EXPECT_EQ(PROBE_VALUE, field(i, j));
		}
	}
	EXPECT_EQ(1, field.use_count());
}

/// The path for views the host can not access, forced on a padded host view: the host copy is dense, and written back
TEST_F(KokkosView, ForcedMirrorOfPaddedView)
{
	View2 field(Kokkos::view_alloc("padded", Kokkos::AllowPadding), 3, 10);
	if (field.stride(0) == 10) GTEST_SKIP() << "This Kokkos backend does not pad the views";
	for (size_t i = 0; i < 3; ++i) {
		for (size_t j = 0; j < 10; ++j) {
			field(i, j) = static_cast<double>(100 * i + j);
		}
	}
	{
		PDI::kokkos::Shared_view<View2, true> shared("field", field, PDI_INOUT);
		ASSERT_EQ(PDI_OK, shared.status());
		ASSERT_EQ(1, g_seen.size());
		auto&& seen = g_seen[0];
		// what is shared is a dense copy of the view, not the view itself
		EXPECT_NE(field.data(), seen.address);
		EXPECT_EQ((std::vector<size_t>{3, 10}), seen.sizes);
		EXPECT_EQ((std::vector<size_t>{3, 10}), seen.subsizes);
		ASSERT_EQ(30, seen.values.size());
		for (size_t i = 0; i < 3; ++i) {
			for (size_t j = 0; j < 10; ++j) {
				EXPECT_EQ(field(i, j), seen.values[i * 10 + j]);
			}
		}
		EXPECT_TRUE(seen.writable);
		EXPECT_EQ(PDI_OK, shared.reclaim());
	}
	// what the probe wrote is in the padded view
	for (size_t i = 0; i < 3; ++i) {
		for (size_t j = 0; j < 10; ++j) {
			EXPECT_EQ(PROBE_VALUE, field(i, j));
		}
	}
	EXPECT_EQ(1, field.use_count());
}

/// Reports the backend the tests run on and, if PDI_KOKKOS_TEST_EXPECT is "device" or "host", checks it:
/// the other tests pass on any backend, this one tells whether the GPU is really the one in use.
TEST(KokkosBackend, Report)
{
	std::string execution_space = Kokkos::DefaultExecutionSpace::name();
	std::string memory_space = DefaultView::memory_space::name();
	std::cout << "[ BACKEND  ] default execution space: " << execution_space << ", default memory space: " << memory_space
	          << (DEFAULT_IS_HOST ? " (host accessible)" : " (not host accessible: views are mirrored)") << std::endl;
	RecordProperty("execution_space", execution_space);
	RecordProperty("memory_space", memory_space);
	if (const char* expected = std::getenv("PDI_KOKKOS_TEST_EXPECT")) {
		const std::string expectation = expected;
		ASSERT_TRUE(expectation == "host" || expectation == "device") << "PDI_KOKKOS_TEST_EXPECT must be `host' or `device'";
		EXPECT_EQ(expectation == "host", DEFAULT_IS_HOST) << "the default memory space is " << memory_space;
	}
}

/// Kokkos requires views to be gone at finalization: the application must finalize PDI first
int main(int argc, char** argv)
{
	::testing::InitGoogleMock(&argc, argv);
	Kokkos::ScopeGuard kokkos(argc, argv);
	return RUN_ALL_TESTS();
}
