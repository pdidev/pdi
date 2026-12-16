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

#include <memory>
#include <vector>

#include <gtest/gtest.h>

#include <pdi/array_datatype.h>
#include <pdi/data_descriptor.h>
#include <pdi/error.h>
#include <pdi/paraconf_wrapper.h>
#include <pdi/scalar_datatype.h>
#include <pdi/view_datatype.h>

#include "data_store.h"

using namespace PDI;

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

	Datatype_sptr element_type() const override { return Scalar_datatype::make(Scalar_kind::FLOAT, m_element_size); }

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

struct ViewDatatypeTest: public ::testing::Test {
	/// storage of 2 rows of 4 doubles
	double storage[8] = {0, 1, 2, 3, 10, 11, 12, 13};

	/// a view of the first 3 columns of each row
	Fake_accessor accessor;

	PDI::Paraconf_wrapper fw;

	Data_store data_store{PC_parse_string(R"==(
metadata:
  meta_view: { type: kokkos_view, subtype: double, rank: 2 }
data:
  typed_view: { type: kokkos_view, subtype: double, rank: 2 }
  untyped_view: kokkos_view
  rank3_view: { type: kokkos_view, subtype: double, rank: 3 }
  int_view: { type: kokkos_view, subtype: int, rank: 2 }
)==")};

	void SetUp() override { g_live_views = 0; }

	void TearDown() override { EXPECT_EQ(0, g_live_views) << "leaked views"; }

	/// the handle for a padded 2x3 view on `storage`
	View_handle padded_handle() { return View_handle{accessor, make_view(storage, {2, 3}, {4, 1})}; }

	static void destroy(View_handle& handle) { handle.accessor->destroy(handle.object); }
};

/// The shared data is the array behind the view, at the same address, and nothing is copied
TEST_F(ViewDatatypeTest, ShareUnwrapsToArray)
{
	View_handle handle = padded_handle();
	data_store["typed_view"].share(&handle, true, false);

	Ref_r ref = data_store["typed_view"].ref();
	EXPECT_EQ(storage, ref.get());
	EXPECT_EQ(1, g_live_views);

	auto&& outer = std::dynamic_pointer_cast<const Array_datatype>(ref.type());
	ASSERT_TRUE(outer);
	EXPECT_EQ(2, outer->size());
	EXPECT_EQ(2, outer->subsize());
	auto&& inner = std::dynamic_pointer_cast<const Array_datatype>(outer->subtype());
	ASSERT_TRUE(inner);
	EXPECT_EQ(4, inner->size());
	EXPECT_EQ(3, inner->subsize());
	EXPECT_EQ(0, inner->start());
	EXPECT_EQ(Scalar_kind::FLOAT, std::dynamic_pointer_cast<const Scalar_datatype>(inner->subtype())->kind());

	// subaccess goes through the unwrapped array
	EXPECT_EQ(12., *static_cast<const double*>(Ref_r{ref[1][2]}.get()));

	data_store["typed_view"].reclaim();
	// the handle is still ours: reclaiming does not destroy it
	EXPECT_EQ(1, g_live_views);
	destroy(handle);
}

/// A write only share (PDI_IN) works: the access rights are on the content, not on the handle
TEST_F(ViewDatatypeTest, WriteOnlyShare)
{
	View_handle handle = padded_handle();
	data_store["typed_view"].share(&handle, false, true);

	Ref_w ref = data_store["typed_view"].ref();
	ASSERT_TRUE(ref);
	EXPECT_EQ(storage, ref.get());
	static_cast<double*>(ref.get())[5] = 42;
	EXPECT_FALSE(Ref_r{data_store["typed_view"].ref()});

	data_store["typed_view"].reclaim();
	EXPECT_EQ(42., storage[5]);
	destroy(handle);
}

/// The declaration may omit the subtype and the rank
TEST_F(ViewDatatypeTest, UndeclaredSubtypeAndRank)
{
	View_handle handle = padded_handle();
	data_store["untyped_view"].share(&handle, true, false);
	EXPECT_EQ(storage, Ref_r{data_store["untyped_view"].ref()}.get());
	data_store["untyped_view"].reclaim();
	destroy(handle);
}

/// Contiguous views are plain (non padded) arrays
TEST_F(ViewDatatypeTest, ContiguousView)
{
	View_handle handle{accessor, make_view(storage, {2, 4}, {4, 1})};
	data_store["typed_view"].share(&handle, true, false);
	Ref_r ref = data_store["typed_view"].ref();
	EXPECT_TRUE(ref.type()->dense());
	EXPECT_EQ(8 * sizeof(double), ref.type()->buffersize());
	data_store["typed_view"].reclaim();
	destroy(handle);
}

/// Mismatches with the declaration are errors, and leave the descriptor empty
TEST_F(ViewDatatypeTest, DeclarationMismatch)
{
	View_handle handle = padded_handle();
	EXPECT_THROW(data_store["rank3_view"].share(&handle, true, false), Type_error);
	EXPECT_TRUE(data_store["rank3_view"].empty());
	EXPECT_THROW(data_store["int_view"].share(&handle, true, false), Type_error);
	EXPECT_TRUE(data_store["int_view"].empty());
	destroy(handle);
}

/// Views that the host can not access are rejected with an explicit error
TEST_F(ViewDatatypeTest, DeviceViewRejected)
{
	Fake_accessor device_accessor{false};
	View_handle handle{device_accessor, make_view(storage, {2, 3}, {4, 1})};
	EXPECT_THROW(data_store["typed_view"].share(&handle, true, false), Type_error);
	EXPECT_TRUE(data_store["typed_view"].empty());
	destroy(handle);
}

/// Layouts that are not C arrays are rejected
TEST_F(ViewDatatypeTest, UnsupportedStrides)
{
	// last dimension not contiguous
	View_handle strided{accessor, make_view(storage, {2, 2}, {4, 2})};
	EXPECT_THROW(data_store["typed_view"].share(&strided, true, false), Type_error);
	destroy(strided);
	// column major
	View_handle left{accessor, make_view(storage, {2, 3}, {1, 2})};
	EXPECT_THROW(data_store["typed_view"].share(&left, true, false), Type_error);
	destroy(left);
	// stride not a multiple of the inner one
	View_handle odd{accessor, make_view(storage, {2, 2}, {3, 2})};
	EXPECT_THROW(data_store["typed_view"].share(&odd, true, false), Type_error);
	destroy(odd);
	// degenerate strides do not divide by zero
	View_handle zero{accessor, make_view(storage, {2, 2}, {0, 1})};
	EXPECT_THROW(data_store["typed_view"].share(&zero, true, false), Type_error);
	destroy(zero);
}

/// A null stride in the middle of the dimensions is an error, not a division by zero
TEST_F(ViewDatatypeTest, NullStride)
{
	Fake_accessor rank3_accessor;
	rank3_accessor.m_rank = 3;
	View_handle handle{rank3_accessor, make_view(storage, {2, 2, 2}, {4, 0, 1})};
	EXPECT_THROW(data_store["untyped_view"].share(&handle, true, false), Type_error);
	destroy(handle);
}

/// Empty views and buffers that are not view handles are errors
TEST_F(ViewDatatypeTest, InvalidHandles)
{
	View_handle empty{accessor, make_view(nullptr, {0, 0}, {0, 1})};
	EXPECT_THROW(data_store["typed_view"].share(&empty, true, false), Error);
	destroy(empty);

	double not_a_handle[sizeof(View_handle) / sizeof(double) + 1] = {};
	EXPECT_THROW(data_store["typed_view"].share(not_a_handle, true, false), Type_error);
	EXPECT_TRUE(data_store["typed_view"].empty());
}

/// Metadata are snapshots: reclaiming copies the content of the view
TEST_F(ViewDatatypeTest, MetadataIsASnapshot)
{
	View_handle handle = padded_handle();
	data_store["meta_view"].share(&handle, true, false);
	EXPECT_EQ(storage, Ref_r{data_store["meta_view"].ref()}.get());
	data_store["meta_view"].reclaim();

	// the view is modified after the reclaim, the metadata keeps the old value
	storage[0] = -1;
	storage[6] = -2;
	Ref_r snapshot = data_store["meta_view"].ref();
	EXPECT_NE(storage, snapshot.get());
	auto&& outer = std::dynamic_pointer_cast<const Array_datatype>(snapshot.type());
	ASSERT_TRUE(outer);
	EXPECT_EQ(2, outer->size());
	EXPECT_EQ(3, std::dynamic_pointer_cast<const Array_datatype>(outer->subtype())->size());
	EXPECT_EQ(0., *static_cast<const double*>(Ref_r{snapshot[0][0]}.get()));
	EXPECT_EQ(12., *static_cast<const double*>(Ref_r{snapshot[1][2]}.get()));
	destroy(handle);
}

/// The datatype of the handle itself, as built from the specification tree
TEST_F(ViewDatatypeTest, HandleDatatype)
{
	auto&& type = std::dynamic_pointer_cast<const View_datatype>(data_store["typed_view"].default_type()->evaluate(data_store));
	ASSERT_TRUE(type);
	EXPECT_EQ(2, *type->rank());
	EXPECT_FALSE(type->simple());
	EXPECT_EQ(sizeof(View_handle), type->buffersize());
	EXPECT_EQ(alignof(View_handle), type->alignment());
	EXPECT_EQ(*type, *View_datatype::make(Scalar_datatype::make(Scalar_kind::FLOAT, sizeof(double)), 2));
	EXPECT_NE(*type, *View_datatype::make(Scalar_datatype::make(Scalar_kind::FLOAT, sizeof(double)), 3));
	EXPECT_NE(*type, *Scalar_datatype::make(Scalar_kind::FLOAT, sizeof(double)));
}

/// Copying a handle shares the view (refcount like), destroying it releases it
TEST_F(ViewDatatypeTest, HandleCopy)
{
	auto&& type = View_datatype::make();
	View_handle handle = padded_handle();
	alignas(View_handle) unsigned char buffer[sizeof(View_handle)];
	type->data_to_dense_copy(buffer, &handle);
	EXPECT_EQ(2, g_live_views);
	auto&& copy = *reinterpret_cast<View_handle*>(buffer);
	EXPECT_NE(handle.object, copy.object);
	EXPECT_EQ(storage, copy.accessor->data(copy.object));
	type->destroy_data(buffer);
	EXPECT_EQ(1, g_live_views);
	destroy(handle);
}
