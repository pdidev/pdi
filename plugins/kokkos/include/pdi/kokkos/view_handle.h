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

#ifndef PDI_KOKKOS_VIEW_HANDLE_H_
#define PDI_KOKKOS_VIEW_HANDLE_H_

/** \file pdi/kokkos/view_handle.h
 * The interface between an application sharing a view (see pdi/kokkos.h) and the Kokkos plugin.
 *
 * It is header-only: the application provides the operations on its views, the plugin uses them
 * to give plugins access to the content of the view, without knowing the type of the view.
 */

#include <cstddef>
#include <cstdint>
#include <string>

#include <pdi/pdi_fwd.h>

namespace PDI::kokkos {

/** Type-erased operations on a "view": a handle to a multi-dimensional array that is owned and
 * described by the application (typically a Kokkos::View).
 *
 * The implementation is a static object living in the application (see pdi/kokkos.h).
 */
class View_accessor
{
public:
	virtual ~View_accessor() = default;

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

/** The content of a buffer typed as `kokkos_view`.
 *
 * It is a handle: sharing it with PDI shares the view (and hence its content),
 * the data it points to is never copied.
 */
struct View_handle {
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

} // namespace PDI::kokkos

#endif // PDI_KOKKOS_VIEW_HANDLE_H_
