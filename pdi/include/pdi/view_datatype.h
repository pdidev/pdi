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

#ifndef PDI_VIEW_DATATYPE_H_
#define PDI_VIEW_DATATYPE_H_

#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <utility>

#include <pdi/pdi_fwd.h>
#include <pdi/datatype.h>

namespace PDI {

/** Type-erased operations on a "view": a handle to a multi-dimensional array
 * that is owned and described by the application (typically a Kokkos::View).
 *
 * PDI core knows nothing of the actual view type, the implementation is a
 * static object living in the application (see pdi/kokkos.h).
 */
class PDI_EXPORT View_accessor
{
public:
	virtual ~View_accessor();

	/** A human readable name of the handled view type, for error messages
	 */
	virtual std::string name() const = 0;

	/** Number of dimensions of the view
	 */
	virtual size_t rank() const = 0;

	/** Type of the elements of the view
	 */
	virtual Datatype_sptr element_type() const = 0;

	/** Whether the content of the view can be accessed from the host
	 */
	virtual bool host_accessible() const = 0;

	/** Address of the first element of the view
	 * \param object the view
	 */
	virtual void* data(const void* object) const = 0;

	/** Number of elements of the view in a dimension
	 * \param object the view
	 * \param dim the dimension, must be lower than rank()
	 */
	virtual size_t extent(const void* object, size_t dim) const = 0;

	/** Distance in elements (not in bytes) between two consecutive indices in a dimension
	 * \param object the view
	 * \param dim the dimension, must be lower than rank()
	 */
	virtual size_t stride(const void* object, size_t dim) const = 0;

	/** Creates a new view handle on the same content (a shallow copy, no data is copied)
	 * \param object the view to copy
	 * \return a heap-allocated copy, to be destroyed with destroy()
	 */
	virtual void* clone(const void* object) const = 0;

	/** Destroys a view handle created by clone() or by the code sharing the view
	 * \param object the heap-allocated view to destroy
	 */
	virtual void destroy(void* object) const = 0;
};

/** The content of a buffer typed as a View_datatype.
 *
 * It is a handle: sharing it with PDI shares the view (and hence its content),
 * the data it points to is never copied.
 */
struct PDI_EXPORT View_handle {
	/// A tag used to detect buffers that are not view handles
	static constexpr std::uint64_t MAGIC = 0x5744495f50444956ULL;

	/// Always equal to MAGIC in a valid handle
	std::uint64_t magic;

	/// The operations on `object`, must outlive the handle
	const View_accessor* accessor;

	/// A heap-allocated view, owned by the handle (see View_accessor::destroy)
	void* object;

	/** Builds a handle
	 * \param accessor the operations on the view
	 * \param object a heap-allocated view whose ownership is taken
	 */
	View_handle(const View_accessor& accessor, void* object)
		: magic{MAGIC}
		, accessor{&accessor}
		, object{object}
	{}
};

/** A Datatype for a handle to a view.
 *
 * Like a Pointer_datatype, the buffer it describes only holds a reference to the
 * actual array. The shape of this array is only known once the data is
 * available, it is built by dereference(void*) as nested Array_datatype with
 * the strides of the view, no data is copied.
 *
 * When data is shared with this type, PDI replaces it by the dereferenced array
 * so that plugins never have to know about views.
 */
class PDI_EXPORT View_datatype: public Datatype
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

} // namespace PDI

#endif // PDI_VIEW_DATATYPE_H_
