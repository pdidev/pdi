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

#ifndef PDI_KOKKOS_TESTS_PROBE_PLUGIN_H_
#define PDI_KOKKOS_TESTS_PROBE_PLUGIN_H_

/* A plugin for the tests of the Kokkos plugin: it records the typed data it is notified of, and fills
 * writable data with PROBE_VALUE. It stands for the plugins that use data (Decl'HDF5...).
 *
 * To be included once in an executable (it defines the plugin `kokkos_probe`).
 */

#include <cstddef>
#include <numeric>
#include <string>
#include <vector>

#include <paraconf.h>

#include <pdi/array_datatype.h>
#include <pdi/context.h>
#include <pdi/error.h>
#include <pdi/logger.h>
#include <pdi/plugin.h>
#include <pdi/ref_any.h>
#include <pdi/scalar_datatype.h>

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

#endif // PDI_KOKKOS_TESTS_PROBE_PLUGIN_H_
