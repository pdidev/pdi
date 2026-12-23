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
#include <new>
#include <sstream>
#include <string>

#include "pdi/array_datatype.h"
#include "pdi/error.h"

#include "view_datatype.h"

namespace PDI::kokkos {

using std::endl;
using std::make_shared;
using std::pair;
using std::shared_ptr;
using std::static_pointer_cast;
using std::string;
using std::stringstream;

namespace {

const View_handle& as_handle(const void* data)
{
	auto&& handle = *static_cast<const View_handle*>(data);
	if (handle.magic != View_handle::MAGIC || !handle.accessor || !handle.object) {
		throw Type_error{"Invalid view handle: data typed `kokkos_view' must be shared as a view handle (see pdi/kokkos.h)"};
	}
	return handle;
}

} // namespace

View_datatype::View_datatype(Datatype_sptr subtype, std::optional<size_t> rank, const Attributes_map& attributes)
	: Datatype(attributes)
	, m_subtype{std::move(subtype)}
	, m_rank{rank}
{}

Datatype_sptr View_datatype::subtype() const
{
	return m_subtype;
}

std::optional<size_t> View_datatype::rank() const
{
	return m_rank;
}

Datatype_sptr View_datatype::densify() const
{
	return static_pointer_cast<const Datatype>(this->shared_from_this());
}

Datatype_sptr View_datatype::evaluate(Context&) const
{
	return static_pointer_cast<const Datatype>(this->shared_from_this());
}

bool View_datatype::dense() const
{
	return true;
}

size_t View_datatype::datasize() const
{
	return sizeof(View_handle);
}

size_t View_datatype::buffersize() const
{
	return sizeof(View_handle);
}

size_t View_datatype::alignment() const
{
	return alignof(View_handle);
}

bool View_datatype::unwrap_on_share() const
{
	return true;
}

bool View_datatype::simple() const
{
	// copying the handle requires to copy the view it holds
	return false;
}

void* View_datatype::data_to_dense_copy(void* to, const void* from) const
{
	auto&& source = as_handle(from);
	// a shallow copy: the new handle shares the content of the view
	::new (to) View_handle{*source.accessor, source.accessor->clone(source.object)};
	return static_cast<uint8_t*>(to) + sizeof(View_handle);
}

void* View_datatype::data_from_dense_copy(void* to, const void* from) const
{
	return data_to_dense_copy(to, from);
}

void View_datatype::destroy_data(void* ptr) const
{
	auto&& handle = *static_cast<View_handle*>(ptr);
	if (handle.magic != View_handle::MAGIC || !handle.accessor || !handle.object) return;
	handle.accessor->destroy(handle.object);
	handle.object = nullptr;
}

pair<void*, Datatype_sptr> View_datatype::dereference(void* data) const
{
	auto&& handle = as_handle(data);
	const View_accessor& accessor = *handle.accessor;
	const void* view = handle.object;
	const size_t rank = accessor.rank();

	if (m_rank && *m_rank != rank) {
		throw Type_error{"Rank of the shared view `{}' ({}) differs from the declared one ({})", accessor.name(), rank, *m_rank};
	}
	Datatype_sptr element_type = accessor.element_type();
	if (m_subtype && *m_subtype != *element_type) {
		throw Type_error{
			"Elements of the shared view `{}' differ from the declared subtype\nshared:\n{}\ndeclared:\n{}",
			accessor.name(),
			element_type->debug_string(),
			m_subtype->debug_string()
		};
	}
	if (!accessor.host_accessible()) {
		throw Type_error{"The shared view `{}' is not accessible from the host, share a host mirror instead", accessor.name()};
	}
	void* first = accessor.data(view);
	if (!first) {
		throw Value_error{"Unable to share the empty view `{}'", accessor.name()};
	}

	// Build the nested arrays from the last (contiguous) dimension out. A level of the nest
	// holds `stride(d-1)/stride(d)` elements of the level below and uses `extent(d)` of them,
	// this expresses padding and subviews without any copy.
	Datatype_sptr type = std::move(element_type);
	for (size_t dim = rank; dim-- > 0;) {
		const size_t extent = accessor.extent(view, dim);
		const size_t stride = accessor.stride(view, dim);
		if (stride == 0) {
			throw Type_error{"The shared view `{}' has a null stride in dimension {}", accessor.name(), dim};
		}
		if (dim + 1 == rank && stride != 1) {
			throw Type_error{"The shared view `{}' is not contiguous in its last dimension (stride: {})", accessor.name(), stride};
		}
		size_t size = extent;
		if (dim > 0) {
			const size_t outer_stride = accessor.stride(view, dim - 1);
			if (outer_stride % stride || outer_stride / stride < extent) {
				throw Type_error{
					"The strides of the shared view `{}' can not be expressed as a C array (dimension {}: stride {}, outer stride {}, extent {})",
					accessor.name(),
					dim,
					stride,
					outer_stride,
					extent
				};
			}
			size = outer_stride / stride;
		}
		// the attributes of the view datatype are those of the outermost array
		type = Array_datatype::make(std::move(type), size, 0, extent, dim == 0 ? m_attributes : Attributes_map{});
	}
	return {first, std::move(type)};
}

string View_datatype::debug_string() const
{
	stringstream ss;
	ss << "type: view" << endl
	   << "dense: true" << endl
	   << "buffersize: " << buffersize() << endl
	   << "datasize: " << datasize() << endl
	   << "alignment: " << alignment() << endl
	   << "rank: ";
	if (m_rank) {
		ss << *m_rank;
	} else {
		ss << "any";
	}
	ss << endl << "subtype: ";
	if (m_subtype) {
		ss << endl << m_subtype->debug_string();
	} else {
		ss << "any";
	}
	if (!m_attributes.empty()) {
		ss << endl << "attributes: " << endl;
		auto it = m_attributes.begin();
		for (; next(it) != m_attributes.end(); it++) {
			ss << "\t" << it->first << ", ";
		}
		ss << "\t" << it->first;
	}
	return ss.str();
}

bool View_datatype::operator== (const Datatype& other) const
{
	auto&& rhs = dynamic_cast<const View_datatype*>(&other);
	if (!rhs || m_rank != rhs->m_rank) return false;
	if (static_cast<bool>(m_subtype) != static_cast<bool>(rhs->m_subtype)) return false;
	return !m_subtype || *m_subtype == *rhs->m_subtype;
}

struct View_datatype::Shared_enabler: public View_datatype {
	Shared_enabler(Datatype_sptr subtype, std::optional<size_t> rank, const Attributes_map& attributes)
		: View_datatype(std::move(subtype), rank, attributes)
	{}
};

shared_ptr<View_datatype> View_datatype::make(Datatype_sptr subtype, std::optional<size_t> rank, const Attributes_map& attributes)
{
	return make_shared<Shared_enabler>(std::move(subtype), rank, attributes);
}

} // namespace PDI::kokkos
