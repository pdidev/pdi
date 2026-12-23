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
#include <optional>
#include <string>

#include <paraconf.h>

#include <pdi/context.h>
#include <pdi/datatype_template.h>
#include <pdi/error.h>
#include <pdi/logger.h>
#include <pdi/paraconf_wrapper.h>
#include <pdi/plugin.h>

#include "view_datatype.h"

namespace {

using PDI::Context;
using PDI::Datatype_sptr;
using PDI::Datatype_template;
using PDI::Datatype_template_sptr;
using PDI::Logger;
using PDI::Plugin;
using PDI::Spectree_error;
using PDI::kokkos::View_datatype;

/// The template of `kokkos_view` datatypes
class View_template: public Datatype_template
{
	/// Declared type of the elements, null if not declared
	Datatype_template_sptr m_subtype;

	/// Declared rank, if any
	std::optional<size_t> m_rank;

public:
	View_template(Datatype_template_sptr subtype, std::optional<size_t> rank, PC_tree_t datatype_tree)
		: Datatype_template(datatype_tree)
		, m_subtype{std::move(subtype)}
		, m_rank{rank}
	{}

	Datatype_sptr evaluate(Context& ctx) const override
	{
		return View_datatype::make(m_subtype ? m_subtype->evaluate(ctx) : nullptr, m_rank, m_attributes);
	}
};

Datatype_template_sptr to_view_datatype_template(Context& ctx, PC_tree_t node)
{
	Datatype_template_sptr subtype;
	PC_tree_t subtype_conf = PC_get(node, ".subtype");
	if (!PC_status(subtype_conf)) {
		subtype = ctx.datatype(subtype_conf);
	}
	std::optional<size_t> rank;
	PC_tree_t rank_conf = PC_get(node, ".rank");
	if (!PC_status(rank_conf)) {
		long rank_value = PDI::to_long(rank_conf);
		if (rank_value < 0) {
			throw Spectree_error{rank_conf, "View `rank' can not be negative: {}", rank_value};
		}
		rank = static_cast<size_t>(rank_value);
	}
	return std::unique_ptr<View_template>{new View_template{std::move(subtype), rank, node}};
}

/** The Kokkos plugin: adds the `kokkos_view` datatype
 *
 * Data of this type is shared from the application with `PDI::kokkos::share` (see pdi/kokkos.h).
 * Plugins get the content of the view as an array.
 */
class kokkos_plugin: public Plugin
{
public:
	kokkos_plugin(Logger& logger, Context& ctx, PC_tree_t)
		: Plugin{logger, ctx}
	{
		ctx.add_datatype("kokkos_view", to_view_datatype_template);
		logger.info("Plugin loaded successfully");
	}

	/** Pretty name for the plugin that will be shown in the logger
	 *
	 * \return pretty name of the plugin
	 */
	static std::string pretty_name() { return "Kokkos"; }
};

} // namespace

PDI_PLUGIN(kokkos)
