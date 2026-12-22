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

#ifndef PDI_KOKKOS_VIEW_DATATYPE_H_
#define PDI_KOKKOS_VIEW_DATATYPE_H_

#include <cstddef>
#include <memory>
#include <optional>
#include <string>
#include <utility>

#include <pdi/pdi_fwd.h>
#include <pdi/datatype.h>

#include <pdi/kokkos/view_handle.h>

namespace PDI::kokkos {

/** A Datatype for a handle to a view (a View_handle).
 *
 * Like a Pointer_datatype, the buffer it describes only holds a reference to the
 * actual array. The shape of this array is only known once the data is
 * available, it is built by dereference(void*) as nested Array_datatype with
 * the strides of the view, no data is copied.
 *
 * When data is shared with this type, PDI replaces it by the dereferenced array
 * (see Datatype::unwrap_on_share) so that plugins never have to know about views.
 */
class View_datatype: public Datatype
{
	// Required to make_shared due to private ctor
	struct Shared_enabler;

	/// Declared type of the elements, or null if not declared
	Datatype_sptr m_subtype;

	/// Declared rank, if any
	std::optional<size_t> m_rank;

	View_datatype(Datatype_sptr subtype, std::optional<size_t> rank, const Attributes_map& attributes);

public:
	/** Declared type of the elements
	 *
	 * \return the declared type of the elements, null if not declared
	 */
	Datatype_sptr subtype() const;

	/** Declared rank
	 *
	 * \return the declared rank, if any
	 */
	std::optional<size_t> rank() const;

	Datatype_sptr densify() const override;

	Datatype_sptr evaluate(Context&) const override;

	bool dense() const override;

	size_t datasize() const override;

	size_t buffersize() const override;

	size_t alignment() const override;

	bool simple() const override;

	void* data_to_dense_copy(void* to, const void* from) const override;

	void* data_from_dense_copy(void* to, const void* from) const override;

	/** Access the content of the viewed array
	 *
	 * Checks the viewed array against the declared subtype and rank.
	 * Only views that are laid out like C arrays (the last index is contiguous)
	 * are supported.
	 *
	 * \param data the address of a View_handle
	 * \return the address of the first element and the (array) type of the viewed content
	 */
	std::pair<void*, Datatype_sptr> dereference(void* data) const override;

	bool unwrap_on_share() const override;

	void destroy_data(void* ptr) const override;

	std::string debug_string() const override;

	bool operator== (const Datatype&) const override;

	/** Creates a new view datatype
	 *
	 * \param subtype the type of the elements, null to accept any
	 * \param rank the number of dimensions, nothing to accept any
	 * \param attributes attributes of the datatype, they are attached to the array it dereferences to
	 */
	static std::shared_ptr<View_datatype>
	make(Datatype_sptr subtype = nullptr, std::optional<size_t> rank = std::nullopt, const Attributes_map& attributes = {});
};

} // namespace PDI::kokkos

#endif // PDI_KOKKOS_VIEW_DATATYPE_H_
