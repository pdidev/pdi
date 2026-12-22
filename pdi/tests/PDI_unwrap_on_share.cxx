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

#include <cstring>
#include <memory>

#include <gtest/gtest.h>

#include <pdi/array_datatype.h>
#include <pdi/data_descriptor.h>
#include <pdi/error.h>
#include <pdi/paraconf_wrapper.h>
#include <pdi/pointer_datatype.h>
#include <pdi/scalar_datatype.h>

#include "data_store.h"

using namespace PDI;

namespace {

/// A handle type for the tests: the buffer holds the address of an array of `n` ints
class Array_handle_datatype: public Datatype
{
	size_t m_n;

	bool m_unwrap;

	struct Shared_enabler;

	Array_handle_datatype(size_t n, bool unwrap)
		: Datatype()
		, m_n{n}
		, m_unwrap{unwrap}
	{}

public:
	static std::shared_ptr<Array_handle_datatype> make(size_t n, bool unwrap);

	Datatype_sptr densify() const override { return std::static_pointer_cast<const Datatype>(shared_from_this()); }

	Datatype_sptr evaluate(Context&) const override { return std::static_pointer_cast<const Datatype>(shared_from_this()); }

	bool dense() const override { return true; }

	size_t datasize() const override { return sizeof(int*); }

	size_t buffersize() const override { return sizeof(int*); }

	size_t alignment() const override { return alignof(int*); }

	bool simple() const override { return true; }

	void* data_to_dense_copy(void* to, const void* from) const override
	{
		memcpy(to, from, sizeof(int*));
		return static_cast<uint8_t*>(to) + sizeof(int*);
	}

	void* data_from_dense_copy(void* to, const void* from) const override { return data_to_dense_copy(to, from); }

	void destroy_data(void*) const override {}

	std::string debug_string() const override { return "type: array_handle"; }

	bool operator== (const Datatype& other) const override
	{
		auto&& rhs = dynamic_cast<const Array_handle_datatype*>(&other);
		return rhs && rhs->m_n == m_n && rhs->m_unwrap == m_unwrap;
	}

	std::pair<void*, Datatype_sptr> dereference(void* data) const override
	{
		return {*static_cast<int**>(data), Array_datatype::make(Scalar_datatype::make(Scalar_kind::SIGNED, sizeof(int)), m_n)};
	}

	bool unwrap_on_share() const override { return m_unwrap; }
};

struct Array_handle_datatype::Shared_enabler: public Array_handle_datatype {
	Shared_enabler(size_t n, bool unwrap)
		: Array_handle_datatype(n, unwrap)
	{}
};

std::shared_ptr<Array_handle_datatype> Array_handle_datatype::make(size_t n, bool unwrap)
{
	return std::make_shared<Shared_enabler>(n, unwrap);
}

} // namespace

struct UnwrapOnShareTest: public ::testing::Test {
	int array[4] = {1, 2, 3, 4};

	int* handle = array;

	PDI::Paraconf_wrapper fw;

	Data_store data_store{PC_parse_string("")};

	Data_descriptor& desc = data_store["handle"];
};

/// A type that asks for it is replaced by what it gives access to, in the same memory
TEST_F(UnwrapOnShareTest, ContentIsSharedInsteadOfTheHandle)
{
	desc.default_type(Array_handle_datatype::make(4, true));
	desc.share(&handle, true, false);

	Ref_r ref = desc.ref();
	EXPECT_EQ(array, ref.get());
	auto&& type = std::dynamic_pointer_cast<const Array_datatype>(ref.type());
	ASSERT_TRUE(type);
	EXPECT_EQ(4, type->size());
	EXPECT_EQ(3, static_cast<const int*>(ref.get())[2]);

	desc.reclaim();
	EXPECT_EQ(array, handle) << "reclaiming must not touch the handle";
}

/// Write only shares are unwrapped too: finding the content does not require to read it
TEST_F(UnwrapOnShareTest, WriteOnlyShare)
{
	desc.default_type(Array_handle_datatype::make(4, true));
	desc.share(&handle, false, true);

	Ref_w ref = desc.ref();
	ASSERT_TRUE(ref);
	EXPECT_EQ(array, ref.get());
	EXPECT_FALSE(Ref_r{desc.ref()});
	static_cast<int*>(ref.get())[0] = 42;

	desc.reclaim();
	EXPECT_EQ(42, array[0]);
}

/// The reference on the content shares the buffer of the handle: when reclaimed, nobody can access the content anymore
TEST_F(UnwrapOnShareTest, ReclaimNullifiesTheContent)
{
	desc.default_type(Array_handle_datatype::make(4, true));
	desc.share(&handle, true, false);
	Ref content = desc.ref();
	ASSERT_TRUE(content);
	desc.reclaim();
	EXPECT_FALSE(content);
}

/// Types do not unwrap unless they ask to
TEST_F(UnwrapOnShareTest, NoUnwrapByDefault)
{
	desc.default_type(Array_handle_datatype::make(4, false));
	desc.share(&handle, true, false);
	Ref_r ref = desc.ref();
	EXPECT_EQ(&handle, ref.get());
	EXPECT_TRUE(std::dynamic_pointer_cast<const Array_handle_datatype>(ref.type()));
	desc.reclaim();
}

/// Pointers are shared as pointers
TEST_F(UnwrapOnShareTest, PointersAreNotUnwrapped)
{
	desc.default_type(Pointer_datatype::make(Array_datatype::make(Scalar_datatype::make(Scalar_kind::SIGNED, sizeof(int)), 4)));
	desc.share(&handle, true, false);
	Ref_r ref = desc.ref();
	EXPECT_EQ(&handle, ref.get());
	EXPECT_TRUE(std::dynamic_pointer_cast<const Pointer_datatype>(ref.type()));
	desc.reclaim();
}

/// A pointer can be dereferenced even if the access to what it points to is write only
TEST_F(UnwrapOnShareTest, DereferenceWithoutReadAccess)
{
	desc.default_type(Pointer_datatype::make(Array_datatype::make(Scalar_datatype::make(Scalar_kind::SIGNED, sizeof(int)), 4)));
	desc.share(&handle, false, true);
	Ref content = desc.ref().dereference();
	ASSERT_TRUE(content);
	EXPECT_TRUE(std::dynamic_pointer_cast<const Array_datatype>(content.type()));
	desc.reclaim();
}

/// Only types that can be dereferenced can be
TEST_F(UnwrapOnShareTest, DereferenceOfOtherTypesFails)
{
	desc.default_type(Scalar_datatype::make(Scalar_kind::SIGNED, sizeof(int)));
	desc.share(array, true, false);
	EXPECT_THROW(desc.ref().dereference(), Type_error);
	desc.reclaim();
}
