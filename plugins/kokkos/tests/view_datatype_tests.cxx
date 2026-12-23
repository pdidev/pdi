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

/* Tests of the `kokkos_view` datatype with a fake view: no Kokkos is needed.
 *
 * What the plugins see is checked with a probe plugin. The Kokkos plugin is compiled in the test executable.
 */

#include <cstdint>
#include <string>
#include <vector>

#include <gmock/gmock.h>
#include <gtest/gtest.h>

#include <pdi.h>
#include <pdi/array_datatype.h>
#include <pdi/error.h>
#include <pdi/scalar_datatype.h>
#include <pdi/testing.h>

#include <pdi/kokkos/view_handle.h>

#include "probe_plugin.h"
#include "view_datatype.h"

using PDI::kokkos::View_accessor;
using PDI::kokkos::View_datatype;
using PDI::kokkos::View_handle;
using testing::HasSubstr;

namespace {

/// A fake view: a strided window on an array owned by the test
struct Fake_view {
	double* data;
	std::vector<size_t> extents;
	std::vector<size_t> strides;
};

/// Counts the live Fake_view to detect leaks
int g_live_views = 0;

class Fake_accessor: public View_accessor
{
	bool m_host;

	size_t m_element_size;

public:
	Fake_accessor(bool host = true, size_t element_size = sizeof(double))
		: m_host{host}
		, m_element_size{element_size}
	{}

	std::string name() const override { return "Fake_view"; }

	size_t rank() const override { return m_rank; }

	PDI::Datatype_sptr element_type() const override { return PDI::Scalar_datatype::make(PDI::Scalar_kind::FLOAT, m_element_size); }

	bool host_accessible() const override { return m_host; }

	void* data(const void* object) const override { return static_cast<const Fake_view*>(object)->data; }

	size_t extent(const void* object, size_t dim) const override { return static_cast<const Fake_view*>(object)->extents.at(dim); }

	size_t stride(const void* object, size_t dim) const override { return static_cast<const Fake_view*>(object)->strides.at(dim); }

	void* clone(const void* object) const override
	{
		++g_live_views;
		return new Fake_view(*static_cast<const Fake_view*>(object));
	}

	void destroy(void* object) const override
	{
		--g_live_views;
		delete static_cast<Fake_view*>(object);
	}

	size_t m_rank = 2;
};

Fake_view* make_view(double* data, std::vector<size_t> extents, std::vector<size_t> strides)
{
	++g_live_views;
	return new Fake_view{data, std::move(extents), std::move(strides)};
}

} // namespace

class ViewDatatype: public ::PDI::PdiTest
{
protected:
	/// storage of 2 rows of 4 doubles
	double storage[8] = {0, 1, 2, 3, 10, 11, 12, 13};

	Fake_accessor accessor;

	void SetUp() override
	{
		g_live_views = 0;
		g_seen.clear();
		InitPdi(PC_parse_string(R"==(
logging: trace
metadata:
  meta_view: { type: kokkos_view, subtype: double, rank: 2 }
data:
  typed_view: { type: kokkos_view, subtype: double, rank: 2 }
  untyped_view: kokkos_view
  rank3_view: { type: kokkos_view, subtype: double, rank: 3 }
  int_view: { type: kokkos_view, subtype: int, rank: 2 }
plugins:
  kokkos:
  kokkos_probe:
)=="));
	}

	void TearDown() override
	{
		FinalizePdi();
		EXPECT_EQ(0, g_live_views) << "leaked views";
	}

	/// the handle for a padded 2x3 view on `storage`
	View_handle padded_handle() { return View_handle{accessor, make_view(storage, {2, 3}, {4, 1})}; }

	static void destroy(View_handle& handle) { handle.accessor->destroy(handle.object); }
};

/// The shared data is the array behind the view, at the same address, and nothing is copied
TEST_F(ViewDatatype, ShareUnwrapsToArray)
{
	View_handle handle = padded_handle();
	ASSERT_EQ(PDI_OK, PDI_share("typed_view", &handle, PDI_OUT));

	ASSERT_EQ(1, g_seen.size());
	auto&& seen = g_seen[0];
	EXPECT_EQ(storage, seen.address);
	EXPECT_EQ((std::vector<size_t>{2, 4}), seen.sizes);
	EXPECT_EQ((std::vector<size_t>{2, 3}), seen.subsizes);
	EXPECT_EQ(PDI::Scalar_kind::FLOAT, seen.kind);
	EXPECT_EQ((std::vector<double>{0, 1, 2, 10, 11, 12}), seen.values);
	EXPECT_EQ(1, g_live_views);

	// accessing the data gives the address of the content, not the one of the handle
	void* accessed = nullptr;
	ASSERT_EQ(PDI_OK, PDI_access("typed_view", &accessed, PDI_IN));
	EXPECT_EQ(storage, accessed);
	ASSERT_EQ(PDI_OK, PDI_release("typed_view"));

	ASSERT_EQ(PDI_OK, PDI_reclaim("typed_view"));
	// the handle is still ours: reclaiming does not destroy it
	EXPECT_EQ(1, g_live_views);
	destroy(handle);
}

/// A write only share (PDI_IN) works: the access rights are on the content, not on the handle
TEST_F(ViewDatatype, WriteOnlyShare)
{
	View_handle handle = padded_handle();
	ASSERT_EQ(PDI_OK, PDI_share("typed_view", &handle, PDI_IN));

	ASSERT_EQ(1, g_seen.size());
	EXPECT_TRUE(g_seen[0].writable);
	EXPECT_EQ(storage, g_seen[0].address);
	ASSERT_EQ(PDI_OK, PDI_reclaim("typed_view"));
	// the probe wrote in the used elements, and only in them
	EXPECT_EQ(PROBE_VALUE, storage[0]);
	EXPECT_EQ(PROBE_VALUE, storage[2]);
	EXPECT_EQ(3., storage[3]);
	EXPECT_EQ(PROBE_VALUE, storage[6]);
	destroy(handle);
}

/// The declaration may omit the subtype and the rank
TEST_F(ViewDatatype, UndeclaredSubtypeAndRank)
{
	View_handle handle = padded_handle();
	ASSERT_EQ(PDI_OK, PDI_share("untyped_view", &handle, PDI_OUT));
	ASSERT_EQ(1, g_seen.size());
	EXPECT_EQ(storage, g_seen[0].address);
	ASSERT_EQ(PDI_OK, PDI_reclaim("untyped_view"));
	destroy(handle);
}

/// Contiguous views are plain (non padded) arrays
TEST_F(ViewDatatype, ContiguousView)
{
	View_handle handle{accessor, make_view(storage, {2, 4}, {4, 1})};
	ASSERT_EQ(PDI_OK, PDI_share("typed_view", &handle, PDI_OUT));
	ASSERT_EQ(1, g_seen.size());
	EXPECT_EQ((std::vector<size_t>{2, 4}), g_seen[0].sizes);
	EXPECT_EQ((std::vector<size_t>{2, 4}), g_seen[0].subsizes);
	ASSERT_EQ(PDI_OK, PDI_reclaim("typed_view"));
	destroy(handle);
}

/// Mismatches with the declaration are errors, and nothing is shared
TEST_F(ViewDatatype, DeclarationMismatch)
{
	View_handle handle = padded_handle();
	EXPECT_CALL(*this, PdiError(testing::_, HasSubstr("Rank of the shared view"))).Times(1);
	EXPECT_NE(PDI_OK, PDI_share("rank3_view", &handle, PDI_OUT));
	EXPECT_CALL(*this, PdiError(testing::_, HasSubstr("differ from the declared subtype"))).Times(1);
	EXPECT_NE(PDI_OK, PDI_share("int_view", &handle, PDI_OUT));
	EXPECT_TRUE(g_seen.empty());
	destroy(handle);
}

/// Views that the host can not access are rejected with an explicit error
TEST_F(ViewDatatype, DeviceViewRejected)
{
	Fake_accessor device_accessor{false};
	View_handle handle{device_accessor, make_view(storage, {2, 3}, {4, 1})};
	EXPECT_CALL(*this, PdiError(testing::_, HasSubstr("not accessible from the host"))).Times(1);
	EXPECT_NE(PDI_OK, PDI_share("typed_view", &handle, PDI_OUT));
	EXPECT_TRUE(g_seen.empty());
	destroy(handle);
}

/// Layouts that are not C arrays are rejected
TEST_F(ViewDatatype, UnsupportedStrides)
{
	EXPECT_CALL(*this, PdiError(testing::_, testing::_)).Times(4);
	// last dimension not contiguous
	View_handle strided{accessor, make_view(storage, {2, 2}, {4, 2})};
	EXPECT_NE(PDI_OK, PDI_share("typed_view", &strided, PDI_OUT));
	destroy(strided);
	// column major
	View_handle left{accessor, make_view(storage, {2, 3}, {1, 2})};
	EXPECT_NE(PDI_OK, PDI_share("typed_view", &left, PDI_OUT));
	destroy(left);
	// stride not a multiple of the inner one
	View_handle odd{accessor, make_view(storage, {2, 2}, {3, 2})};
	EXPECT_NE(PDI_OK, PDI_share("typed_view", &odd, PDI_OUT));
	destroy(odd);
	// degenerate strides do not divide by zero
	View_handle zero{accessor, make_view(storage, {2, 2}, {0, 1})};
	EXPECT_NE(PDI_OK, PDI_share("typed_view", &zero, PDI_OUT));
	destroy(zero);
	EXPECT_TRUE(g_seen.empty());
}

/// A null stride in the middle of the dimensions is an error, not a division by zero
TEST_F(ViewDatatype, NullStride)
{
	Fake_accessor rank3_accessor;
	rank3_accessor.m_rank = 3;
	// the dimensions are checked from the last one, an empty last dimension lets the check of the middle one happen
	View_handle handle{rank3_accessor, make_view(storage, {2, 2, 0}, {4, 0, 1})};
	EXPECT_CALL(*this, PdiError(testing::_, HasSubstr("null stride"))).Times(1);
	EXPECT_NE(PDI_OK, PDI_share("untyped_view", &handle, PDI_OUT));
	destroy(handle);
}

/// Empty views and buffers that are not view handles are errors
TEST_F(ViewDatatype, InvalidHandles)
{
	View_handle empty{accessor, make_view(nullptr, {0, 0}, {0, 1})};
	EXPECT_CALL(*this, PdiError(testing::_, HasSubstr("empty view"))).Times(1);
	EXPECT_NE(PDI_OK, PDI_share("typed_view", &empty, PDI_OUT));
	destroy(empty);

	double not_a_handle[sizeof(View_handle) / sizeof(double) + 1] = {};
	EXPECT_CALL(*this, PdiError(testing::_, HasSubstr("Invalid view handle"))).Times(1);
	EXPECT_NE(PDI_OK, PDI_share("typed_view", not_a_handle, PDI_OUT));
	EXPECT_TRUE(g_seen.empty());
}

/// Metadata are snapshots: reclaiming copies the content of the view
TEST_F(ViewDatatype, MetadataIsASnapshot)
{
	View_handle handle = padded_handle();
	ASSERT_EQ(PDI_OK, PDI_share("meta_view", &handle, PDI_OUT));
	ASSERT_EQ(PDI_OK, PDI_reclaim("meta_view"));

	// the view is modified after the reclaim, the metadata keeps the old value
	storage[0] = -1;
	storage[6] = -2;
	void* snapshot = nullptr;
	ASSERT_EQ(PDI_OK, PDI_access("meta_view", &snapshot, PDI_IN));
	EXPECT_NE(storage, snapshot);
	// the copy is dense: 2 rows of the 3 used elements
	EXPECT_EQ((std::vector<double>{0, 1, 2, 10, 11, 12}), std::vector<double>(static_cast<double*>(snapshot), static_cast<double*>(snapshot) + 6));
	ASSERT_EQ(PDI_OK, PDI_release("meta_view"));
	destroy(handle);
}

/// The datatype of the handle itself
TEST(ViewDatatypeClass, HandleDatatype)
{
	auto&& type = View_datatype::make(PDI::Scalar_datatype::make(PDI::Scalar_kind::FLOAT, sizeof(double)), 2);
	EXPECT_EQ(2, *type->rank());
	EXPECT_FALSE(type->simple());
	EXPECT_TRUE(type->unwrap_on_share());
	EXPECT_EQ(sizeof(View_handle), type->buffersize());
	EXPECT_EQ(alignof(View_handle), type->alignment());
	EXPECT_EQ(*type, *View_datatype::make(PDI::Scalar_datatype::make(PDI::Scalar_kind::FLOAT, sizeof(double)), 2));
	EXPECT_NE(*type, *View_datatype::make(PDI::Scalar_datatype::make(PDI::Scalar_kind::FLOAT, sizeof(double)), 3));
	EXPECT_NE(*type, *PDI::Scalar_datatype::make(PDI::Scalar_kind::FLOAT, sizeof(double)));
}

/// Copying a handle shares the view (refcount like), destroying it releases it
TEST(ViewDatatypeClass, HandleCopy)
{
	g_live_views = 0;
	double storage[8] = {};
	Fake_accessor accessor;
	auto&& type = View_datatype::make();
	View_handle handle{accessor, make_view(storage, {2, 3}, {4, 1})};
	alignas(View_handle) unsigned char buffer[sizeof(View_handle)];
	type->data_to_dense_copy(buffer, &handle);
	EXPECT_EQ(2, g_live_views);
	auto&& copy = *reinterpret_cast<View_handle*>(buffer);
	EXPECT_NE(handle.object, copy.object);
	EXPECT_EQ(storage, copy.accessor->data(copy.object));
	type->destroy_data(buffer);
	EXPECT_EQ(1, g_live_views);
	accessor.destroy(handle.object);
	EXPECT_EQ(0, g_live_views);
}
