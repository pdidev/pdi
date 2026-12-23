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

#ifndef PDI_KOKKOS_H_
#define PDI_KOKKOS_H_

/** \file pdi/kokkos.h
 * Header-only support to share Kokkos::View with PDI.
 *
 * Share a view with `PDI::kokkos::share` (or `expose`) and declare it in the specification tree,
 * with the `kokkos` plugin that provides the `kokkos_view` datatype:
 * \code{.yaml}
 * data:
 *   temperature: { type: kokkos_view, subtype: double, rank: 2 } # subtype and rank are optional
 * plugins:
 *   kokkos:
 * \endcode
 *
 * PDI then holds a reference to the view, not a copy of its content: plugins access the memory of the
 * view as a plain array.
 *
 * - This requires the Kokkos headers (and C++20, as Kokkos 5 does), PDI and its Kokkos plugin do not depend on Kokkos.
 * - Only views laid out as C arrays are supported for now: LayoutRight (or any layout for rank 0 and 1).
 * - Views in memory that the host can not access are copied to (`PDI_OUT`) and from (`PDI_IN`) a host mirror.
 * - Views must be destroyed before `Kokkos::finalize()`: call `PDI_finalize()` first, PDI may hold references
 *   to views (typically with metadata).
 */

#include <cstddef>
#include <cstdint>
#include <memory>
#include <string>
#include <type_traits>
#include <typeinfo>
#include <utility>

#include <Kokkos_Core.hpp>

#include <pdi.h>
#include <pdi/error.h>
#include <pdi/kokkos/view_handle.h>
#include <pdi/scalar_datatype.h>

namespace PDI::kokkos {

namespace detail {

/// Whether the content of views of a type can be accessed from the host
template <class ViewT>
inline constexpr bool host_accessible_v = Kokkos::SpaceAccessibility<Kokkos::HostSpace, typename ViewT::memory_space>::accessible;

/// Whether the elements of a view can not be modified
template <class ViewT>
inline constexpr bool const_elements_v = std::is_const_v<typename ViewT::value_type>;

/// The operations of PDI on a type of views
template <class ViewT>
class Accessor final: public View_accessor
{
	using value_type = typename ViewT::non_const_value_type;

	static_assert(
		std::is_same_v<value_type, std::uint8_t> || std::is_same_v<value_type, std::uint16_t> || std::is_same_v<value_type, std::uint32_t>
			|| std::is_same_v<value_type, std::uint64_t> || std::is_same_v<value_type, std::int8_t> || std::is_same_v<value_type, std::int16_t>
			|| std::is_same_v<value_type, std::int32_t> || std::is_same_v<value_type, std::int64_t> || std::is_same_v<value_type, bool>
			|| std::is_same_v<value_type, float> || std::is_same_v<value_type, double>,
		"Only views of fixed size integers, bool, float and double are supported"
	);

	static_assert(
		std::is_same_v<typename ViewT::array_layout, Kokkos::LayoutRight> || ViewT::rank() <= 1,
		"Only LayoutRight views are supported for now (LayoutLeft and LayoutStride are not)"
	);

	static const ViewT& view(const void* object) { return *static_cast<const ViewT*>(object); }

public:
	std::string name() const override { return typeid(ViewT).name(); }

	size_t rank() const override { return static_cast<size_t>(ViewT::rank()); }

	Datatype_sptr element_type() const override { return Scalar_datatype::type_for_v<value_type>; }

	bool host_accessible() const override { return host_accessible_v<ViewT>; }

	void* data(const void* object) const override { return const_cast<void*>(static_cast<const void*>(view(object).data())); }

	size_t extent(const void* object, size_t dim) const override { return view(object).extent(dim); }

	size_t stride(const void* object, size_t dim) const override { return view(object).stride(dim); }

	void* clone(const void* object) const override { return new ViewT(view(object)); }

	void destroy(void* object) const override { delete static_cast<ViewT*>(object); }
};

/// The (unique) accessor of a type of views
template <class ViewT>
const Accessor<ViewT>& accessor()
{
	static const Accessor<ViewT> instance;
	return instance;
}

/** A new dense (not padded) view in the memory space of a view, with its extents.
 *
 * It is built from the extents: Kokkos::create_mirror and the layout of a padded view keep the padding.
 */
template <class ViewT, std::size_t... Dims>
auto make_dense(const ViewT& view, std::index_sequence<Dims...>)
{
	using Dense = Kokkos::View<typename ViewT::non_const_data_type, Kokkos::LayoutRight, typename ViewT::memory_space>;
	return Dense(Kokkos::view_alloc(std::string{view.label()} + "_dense", Kokkos::WithoutInitializing), Kokkos::LayoutRight{view.extent(Dims)...});
}

template <class ViewT>
auto make_dense(const ViewT& view)
{
	return make_dense(view, std::make_index_sequence<ViewT::rank()>{});
}

/// The type of the view actually shared with PDI: the view itself or, if mirrored, a host mirror
template <class ViewT, bool Mirror>
using shared_view_t
	= std::conditional_t<Mirror, decltype(Kokkos::create_mirror_view_and_copy(Kokkos::HostSpace{}, std::declval<const ViewT&>())), ViewT>;

} // namespace detail

/** The sharing of a Kokkos::View with PDI, between share and reclaim.
 *
 * It is not copiable: it is destroyed (or `reclaim`ed) to give the view back to the application.
 */
template <class ViewT, bool Mirror = !detail::host_accessible_v<ViewT>>
class Shared_view
{
	static_assert(Kokkos::is_view<ViewT>::value, "Only Kokkos::View can be shared");

	using shared_view_type = detail::shared_view_t<ViewT, Mirror>;

	/// The name of the PDI data
	std::string m_name;

	/// The access granted to PDI
	PDI_inout_t m_access;

	/// The view of the application
	ViewT m_view;

	/// The view shared with PDI, same as m_view if the host can access it, a host mirror otherwise
	shared_view_type m_shared_view;

	/// The handle given to PDI
	View_handle m_handle;

	/// Whether the view is currently shared
	bool m_shared = false;

	static shared_view_type make_shared_view(const ViewT& view)
	{
		if constexpr (Mirror) {
			// copy to the host, even when only writing as the plugins might only overwrite a part
			// (this is no copy at all, and returns the view itself, if the view is already in host space)
			if (view.span_is_contiguous()) {
				return Kokkos::create_mirror_view_and_copy(Kokkos::HostSpace{}, view);
			}
			// A padded view can not be copied as it is to another memory space (Kokkos requires contiguous views):
			// make it dense in its own memory space first, then copy the dense view to the host.
			auto dense = detail::make_dense(view);
			Kokkos::deep_copy(dense, view);
			return Kokkos::create_mirror_view_and_copy(Kokkos::HostSpace{}, dense);
		} else {
			// the work on the view must be finished before PDI accesses it, nothing is copied
			Kokkos::fence("PDI: before sharing a view");
			return view;
		}
	}

public:
	/** Shares a view with PDI
	 *
	 * \param name the name of the PDI data
	 * \param view the view to share
	 * \param access what PDI can do with the view, `PDI_IN` is not allowed for views of const elements
	 * \throws Permission_error if write access is requested on a view of const elements
	 */
	Shared_view(const char* name, const ViewT& view, PDI_inout_t access)
		: m_name{name}
		, m_access{access}
		, m_view{view}
		, m_shared_view{make_shared_view(view)}
		, m_handle{detail::accessor<shared_view_type>(), new shared_view_type(m_shared_view)}
	{
		if constexpr (detail::const_elements_v<ViewT>) {
			if (access & PDI_IN) {
				m_handle.accessor->destroy(m_handle.object);
				throw Permission_error{"Unable to share the view of const elements `{}' with write access", name};
			}
		}
		m_status = PDI_share(name, &m_handle, access);
		m_shared = (PDI_OK == m_status);
		if (!m_shared) m_handle.accessor->destroy(m_handle.object);
	}

	Shared_view(const Shared_view&) = delete;

	Shared_view& operator= (const Shared_view&) = delete;

	~Shared_view() { reclaim(); }

	/** The status of the sharing
	 *
	 * \return PDI_OK if the view is shared (or has been), the status of PDI_share otherwise
	 */
	PDI_status_t status() const { return m_status; }

	/** Gives the view back, copying a host mirror to the original view if required
	 *
	 * \return the status of PDI_reclaim, PDI_OK if the view is not shared
	 */
	PDI_status_t reclaim()
	{
		if (!m_shared) return PDI_OK;
		m_shared = false;
		PDI_status_t status = PDI_reclaim(m_name.c_str());
		m_handle.accessor->destroy(m_handle.object);
		if constexpr (Mirror && !detail::const_elements_v<ViewT>) {
			// Kokkos does not accept to copy a view onto itself
			if ((m_access & PDI_IN) && m_view.data() != m_shared_view.data()) {
				if (m_view.span_is_contiguous()) {
					Kokkos::deep_copy(m_view, m_shared_view);
				} else {
					// the reverse of what is done to share a padded view: through a dense view in its memory space
					auto dense = detail::make_dense(m_view);
					Kokkos::deep_copy(dense, m_shared_view);
					Kokkos::deep_copy(m_view, dense);
				}
			}
		}
		// do not keep the view (or its mirror) alive any longer than the sharing
		m_shared_view = shared_view_type();
		m_view = ViewT();
		return status;
	}

private:
	PDI_status_t m_status = PDI_OK;
};

/** Shares a view with PDI, as PDI_share
 *
 * \param name the name of the PDI data, declared in the specification tree as `kokkos_view`
 * \param view the view to share
 * \param access what PDI can do with the view
 * \return the sharing, to be destroyed (or reclaimed) when PDI should not access the view anymore
 */
template <class ViewT>
[[nodiscard]] Shared_view<ViewT> share(const char* name, const ViewT& view, PDI_inout_t access)
{
	return Shared_view<ViewT>{name, view, access};
}

/** Shares a view with PDI and gives it back immediately, as PDI_expose
 *
 * \param name the name of the PDI data, declared in the specification tree as `kokkos_view`
 * \param view the view to share
 * \param access what PDI can do with the view
 * \return PDI_OK or the first error status
 */
template <class ViewT>
PDI_status_t expose(const char* name, const ViewT& view, PDI_inout_t access)
{
	Shared_view<ViewT> shared{name, view, access};
	if (PDI_status_t status = shared.status()) return status;
	return shared.reclaim();
}

} // namespace PDI::kokkos

#endif // PDI_KOKKOS_H_
