/*
# SPDX-FileCopyrightText: Copyright (c) 2024-2025 Kitware SAS
# SPDX-FileCopyrightText: Copyright (c) 2025-2026 Commissariat a l'energie atomique et aux energies alternatives (CEA)
# SPDX-License-Identifier: Apache 2.0
*/

#ifdef CATALYST_IS_PARALLEL
#include <mpi.h>
#endif

#include "catalyst.hpp"

#include <cstdint>
#include <cstdlib> // need to retrive the environement variable
#include <stack>
#include <unordered_map>
#include <vector>

#include <pdi/context.h>
#include <pdi/error.h>
#include <pdi/logger.h>
#include <pdi/plugin.h>

#include "catalyst_plugin_structured_ghost.h"
#include "pdi_catalyst_plugin.h"

// return the comment defined in catalyst_api.h for each catalyst_status
const char* status_to_string(catalyst_status& status)
{
	switch (status) {
	case catalyst_status_ok:
		return "OK";
	case catalyst_status_error_no_implementation:
		return "An implementation has not been loaded.";
	case catalyst_status_error_already_loaded:
		return "An implementation has already been loaded";
	case catalyst_status_error_not_found:
		return "The implementation library was not found";
	case catalyst_status_error_not_catalyst:
		return "The library did not contain a Catalyst API structure";
	case catalyst_status_error_incomplete:
		return "The library did not provide all of the required API functions";
	case catalyst_status_error_unsupported_version:
		return "The library did not provide a supported version of the API.";
	case catalyst_status_error_conduit_mismatch:
		return "The Conduit state for the implementation does not match Catalyst's Conduit state";
	default:
		return "[Unknown catalyst_status]";
	}
}

catalyst_plugin::catalyst_plugin(PDI::Logger& logger, PDI::Context& ctx, PC_tree_t spec_tree)
	: Plugin{logger, ctx}
	, m_spec_tree(spec_tree)
	, catalyst_is_initialized{false}
	, m_proc_in_communicator{true}
	, m_communicator_is_exposed{false}
{
	auto communicator_spec = PC_get(m_spec_tree, ".communicator");

	if (!PC_status(communicator_spec)) {
#ifdef CATALYST_IS_PARALLEL
		m_communicator = PDI::to_string(communicator_spec);
		ctx.on_data([this](const std::string& data_name, PDI::Ref ref) { this->init_communicator(data_name, ref); }, m_communicator);
#else
		// m_communicator is not defined in this case
		logger().warn("Catalyst is compiled with no mpi support and a communicator is defined.");
#endif
	} else {
		ctx.on_init([this]() { this->run_catalyst_initialize(); });
	}

	// get when condition
	auto when_spec = PC_get(m_spec_tree, ".when");
	if (!PC_status(when_spec)) {
		m_when = PDI::to_string(when_spec);
	} else {
		m_when = PDI::Expression{1L};
	}

	// get event for catalyst_execute
	std::string pdi_execute_event_name = read_pdi_execute_event_name();
	ctx.on_event(
		[this](const std::string& event_name) {
			if (m_when.to_long(context())) {
				this->process_event(event_name);
			}
		},
		pdi_execute_event_name
	);
}

catalyst_plugin::~catalyst_plugin() noexcept
{
	try {
		run_catalyst_finalize();
	} catch (const std::exception& e) {
		try {
			logger().error("When closing catalyst plugin `{}'", e.what());
			logger().info("Closing plugin");
		} catch (...) {
		}
	} catch (...) {
		try {
			logger().error("When closing catalyst plugin");
			logger().info("Closing plugin");
		} catch (...) {
		}
	}
}

#ifdef CATALYST_IS_PARALLEL
void catalyst_plugin::init_communicator(std::string data_name, PDI::Ref ref)
{
	if (!m_communicator_is_exposed) {
		if (PDI::Ref_r read_ref = ref) {
			logger().trace("call init communicator for data `{}'...", data_name);
			run_catalyst_initialize(read_ref);
			m_communicator_is_exposed = true;
		}
		// TODO: define the behavior when the communicator don't given read access
	}
	// TODO: define the behavior when the communicator is exposed before
}
#endif

void catalyst_plugin::process_event(const std::string& event_name)
{
	if (catalyst_is_initialized) {
		logger().trace("call catalyst_execute in event `{}'...", event_name);
		run_catalyst_execute();
	} else {
#ifdef CATALYST_IS_PARALLEL
		// "catalyst_execute" is a collective call between process defined in "m_communicator" or MPI_COMM_WORLD (if "m_communicator" is not defined).
		// If a process is not in this set, we don't have an error.
		if (!m_communicator.empty()) {
			if (m_proc_in_communicator) {
				// process inside m_communicator
				logger().error("Try to execute catalyst_execute before catalyst_initialize.");
				throw PDI::System_error("Try to execute catalyst_execute before catalyst_initialize.");
			} else {
				// process outside m_communicator
				logger().debug("catalyst_execute is not called for this process.");
			}
		} else {
			throw PDI::System_error("Try to execute catalyst_execute before catalyst_initialize.");
		}
#else
		throw PDI::System_error("Try to execute catalyst_execute before catalyst_initialize.");
#endif
	}
}

void catalyst_plugin::run_catalyst_initialize(std::optional<PDI::Ref_r> ref_comm)
{
	// Refactoring (???): catalyst check implementation with a function for each backend supported: stub, paraview
	conduit_cpp::Node node;

	std::string implementation_name; // Remark: implementation_name.empty() correspond to stub implementation
	bool is_path_implementation = false;

	const char* env_data_dump = std::getenv("CATALYST_DATA_DUMP_DIRECTORY"); // env for stub implementation
	const char* env_catalyst_impl_preference = std::getenv("CATALYST_IMPLEMENTATION_PREFER_ENV"); // env to only consider env variables
	if (!(env_catalyst_impl_preference == nullptr)) {
		logger().warn("The environnment variables CATALYST_IMPLEMENTATION_* will be used instead of the value in the specification tree.");
		const char* env_name_to_check = std::getenv("CATALYST_IMPLEMENTATION_NAME");
		if (env_name_to_check == nullptr) {
			logger().warn("No CATALYST_IMPLEMENTATION_NAME environement variable is not defined.");
		} else {
			implementation_name = env_name_to_check;
		}
		const char* env_paths_to_check = std::getenv("CATALYST_IMPLEMENTATION_PATHS");
		if (env_paths_to_check == nullptr) {
			logger().warn("No CATALYST_IMPLEMENTATION_PATHS environement variable is not defined.");
		} else {
			is_path_implementation = true;
		}
	} else {
		logger().trace("Read information for implementation");
		auto implementation_spec = PC_get(this->m_spec_tree, ".implementation");
		if (!PC_status(implementation_spec)) {
			implementation_name = PDI::to_string(implementation_spec);
			node["catalyst_load/implementation"].set(implementation_name.c_str());
		} else {
			logger().trace("No catalyst implementation is given in specification tree.");
			const char* env_catalyst_to_check = std::getenv("CATALYST_IMPLEMENTATION_NAME");
			if (env_catalyst_to_check == nullptr) {
				logger().warn("No CATALYST_IMPLEMENTATION_NAME environement variable is not defined.");
			} else {
				implementation_name = env_catalyst_to_check;
			}
		}

		logger().trace("Read information for implementation paths");
		auto impl_paths_spec = PC_get(this->m_spec_tree, ".implementation_paths");
		if (!PC_status(impl_paths_spec)) {
			int number_paths = 0;
			PC_len(impl_paths_spec, &number_paths);
			auto paths_node = node["catalyst_load/search_paths"];
			for (int index = 0; index < number_paths; ++index) {
				auto key = PC_get(impl_paths_spec, "{%d}", index);
				auto value = PC_get(impl_paths_spec, "<%d>", index);
				paths_node[PDI::to_string(key)] = PDI::to_string(value);
				is_path_implementation = true;
			}
		} else {
			logger().trace("No catalyst implementation paths is given in specification tree.");
			const char* env_catalyst_to_check = std::getenv("CATALYST_IMPLEMENTATION_PATHS");
			if (env_catalyst_to_check == nullptr) {
				logger().warn("No CATALYST_IMPLEMENTATION_PATHS environement variable is not defined.");
			} else {
				is_path_implementation = true;
			}
		}
	}

	if (implementation_name == "paraview" && !is_path_implementation) {
		throw PDI::System_error("Try to execute catalyst with paraview backend but no implementation path is defined.");
	}

	if ((implementation_name.empty() || implementation_name == "stub") && env_data_dump == nullptr) {
		logger().warn("Try to execute catalyst with stub backend but the environnement variable CATALYST_DATA_DUMP_DIRECTORY is not defined.");
		logger().warn("No stub output will be generated.");
	}

	logger().trace("Read information for script.");
	auto scripts_spec = PC_get(this->m_spec_tree, ".scripts");
	if (PC_status(scripts_spec)) {
		throw PDI::Spectree_error(m_spec_tree, "No python script is defined for catalyst plugin.");
	}

	// An object to define the script?
	int script_number = 0;
	PC_len(scripts_spec, &script_number);
	if (script_number == 0) {
		// no script is not an error for stub
		if ((implementation_name.empty() || implementation_name == "stub")) {
			throw PDI::Spectree_error(scripts_spec, "No python script is defined for catalyst plugin.");
		}
	} else {
		logger().debug("The number of python script is `{}'", script_number);
		// Remark: the name of the script(s) mustn't depend on $expression.
		auto scripts_node = node["catalyst/scripts"];

		// Remark: script can be defined as
		//
		// script is defined :
		//   - as a string
		//      scripts:
		//        name_of_script1: filename1
		//        name_of_script2: filename2
		//    i.e.
		//       create node["catalyst/scripts/[name_of_the_script]"] = filename)
		//
		//   - as an object
		//      scripts:
		//        name_of_script1:
		//          filename1
		//          args
		//        name_of_script2:
		//          filename2
		//          args2
		//     i.e
		//        create node["catalyst/scripts/[name_of_the_script]/filename"] = string
		//        create node["catalyst/scripts/[name_of_the_script]/args"].append = string
		//

		for (int index = 0; index < script_number; ++index) {
			auto key = PC_get(scripts_spec, "{%d}", index);
			auto value = PC_get(scripts_spec, "<%d>", index);
			if (PDI::is_scalar(value)) {
				scripts_node[PDI::to_string(key)] = PDI::to_string(value);
			} else if (PDI::is_map(value)) {
				throw PDI::Spectree_error(scripts_spec, "The script is not defined in the correct way see README.md of catalyst plugin.");
				// TODO: uncomment these lines when a test is provided
				// PDI::each(value, [&](PC_tree_t key_tree, PC_tree_t value_script) {
				// 	std::string key_str = PDI::to_string(key_tree);
				// 	if (key_str == "filename")	 {
				// 		scripts_node[PDI::to_string(key)+"/"+key_str] =  PDI::to_string(value_script);
				// 	} else if (key_str == "args") {
				// 		scripts_node[PDI::to_string(key)+"/"+key_str].append().set_string(PDI::to_string(value_script));
				// 	} else {
				// 		throw PDI::Spectree_error{key_tree, "Invalid configuration key in description of an object script: `{}'", key_str};
				// 	}
				// });
			}
			else {
				throw PDI::Spectree_error(scripts_spec, "The script is not defined in the correct way see README.md of catalyst plugin.");
			}
		}
	}

#ifdef CATALYST_IS_PARALLEL
	if (implementation_name == "paraview") {
		// define the communicator if it exists
		if (!m_communicator.empty()) {
			logger().trace("Read communicator");
			MPI_Comm tmp_comm = *(static_cast<const MPI_Comm*>(ref_comm->get()));

			// create communicator node
			auto communicator_node = node["catalyst/mpi_comm"];

			// set the fortran MPI_COMMUNICATOR
			communicator_node.set_int64(static_cast<int64_t>(MPI_Comm_c2f(tmp_comm)));

			logger().debug("Value of the communicator is {}:", static_cast<int64_t>(MPI_Comm_c2f(tmp_comm)));
			logger().debug("Value of the implementation is {}:", implementation_name);

			if (tmp_comm == MPI_COMM_NULL) {
				m_proc_in_communicator = false;
			}
		} else {
			logger().warn("No communicator is given by default the communicator is considering to be MPI_COMM_WORLD.");
		}
	} else if ((implementation_name.empty() || implementation_name == "stub")) {
		if (env_data_dump == nullptr) {
			logger().warn("The communicator is considered to be MPI_COMM_WORLD.");
		} else {
			// need to be checked before if it is works
		}
	} else {
		throw PDI::Impl_error("The implemented name is not recognized:`{}'.", implementation_name);
	}
#endif
	// TODO: The following node is supported in the latest version of Paraview.
	// These nodes are not defined yet because we need to invetigate a use case or a test
	// node["catalyst/pipelines"]
	// node["catalyst/python_path"]

	// Error message for entry that is not supported
	if (!PC_status(PC_get(this->m_spec_tree, ".pipelines"))) {
		throw PDI::Impl_error("The key pipelines is not supported yet.");
	}
	if (!PC_status(PC_get(this->m_spec_tree, ".python_path"))) {
		throw PDI::Impl_error("The key python_path is not yet supported yet.");
	}
	if (!PC_status(PC_get(this->m_spec_tree, ".catalyst_load"))) {
		throw PDI::Impl_error("The implementation for paraview catalyst is defined in the key implemenation (see the README.md of this plugin).");
	}

	if (m_proc_in_communicator) {
		logger().debug("catalyst_initialize call...");
		auto result = catalyst_initialize(conduit_cpp::c_node(&node));
		if (result != catalyst_status_ok) {
			throw PDI::System_error("catalyst_initialize fails with error message `{}`", status_to_string(result));
		}
		logger().debug("end catalyst_initialize call...");
		catalyst_is_initialized = true;
	} else {
		logger().debug("the proc is outside.");
	}
}

void catalyst_plugin::build_vtk_ghost_type(
	conduit_node* execute_node,
	PC_tree_t& execute_spec,
	std::vector<Catalyst_plugin_structured_ghost>& list_vtkGhostType_to_create
)
{
	// walk the spec tree and create corresponding catalyst nodes.
	struct Spec_tree_node {
		PC_tree_t tree;
		std::string name;
		conduit_node* parent_node;
	};

	const std::list<std::string> name_to_skip{"coordsets", "topologies", "fields", "matsets", "adjsets", "state"};

	// value to keep the parent tree of the current.tree
	PC_tree_t current_parent_tree;

	std::stack<Spec_tree_node> remaining_tree_and_parent_node;
	remaining_tree_and_parent_node.push({execute_spec, "catalyst", execute_node});
	current_parent_tree = execute_spec; // initialize parent tree as execute_spec

	while (!remaining_tree_and_parent_node.empty()) {
		auto current = remaining_tree_and_parent_node.top();
		remaining_tree_and_parent_node.pop();

		logger().debug("Read node of name`{}'", current.name);
		if (current.name == "ghost_layers") {
			logger().debug("Ghost layer node: `{}'", current.name);

			if (current.tree.node->type == YAML_MAPPING_NODE) {
				int data_tree_size = PDI::len(current.tree);
				if (data_tree_size == 0) {
					throw PDI::Spectree_error(current.tree, "Ghost_layers node defined with a mapping node of size 0.");
				} else {
					logger().debug("Number of topologies to consider for ghost layers= `{}'", data_tree_size);
				}

				// loop over the meshes in the ghost layers tree
				for (int index = data_tree_size - 1; index >= 0; --index) {
					list_vtkGhostType_to_create.emplace_back(logger(), context(), current.parent_node, current.tree, current_parent_tree, index);
				}
			} else {
				throw PDI::Spectree_error(current.tree, "Ghost_layers node only support yaml mapping node.");
			}
		} else {
			if (current.tree.node->type == YAML_MAPPING_NODE) {
				int data_tree_size = PDI::len(current.tree);

				// reverse order to get the correct order when popping the stack.
				for (int index = data_tree_size - 1; index >= 0; --index) {
					auto key = PC_get(current.tree, "{%d}", index);
					std::string keyname = PDI::to_string(key);

					bool skip_key = false;
					for (auto&& elem: name_to_skip) {
						if (elem == keyname) {
							skip_key = true;
							break;
						}
					}
					if (!skip_key) {
						auto value = PC_get(current.tree, "<%d>", index);
						if (conduit_cpp::cpp_node(current.parent_node).has_path(current.name)) {
							auto current_node
								= conduit_cpp::cpp_node(current.parent_node)[current.name]; // Attention: creation of the node if doesn't exit
							remaining_tree_and_parent_node.push({value, PDI::to_string(key), conduit_cpp::c_node(&current_node)});

							current_parent_tree = current.tree;

						} else {
							throw PDI::System_error("Error in creating vtkGhostType: a Conduit Node doesn't exist !!");
						}
					}
				}
			}
		}
	}

	auto current_node = conduit_cpp::cpp_node(execute_node);
	// create vtkGhostType vector
	for (auto&& vtk_ghost_type: list_vtkGhostType_to_create) {
		std::string tmp_path = vtk_ghost_type.get_node_path();
		std::string meshname = vtk_ghost_type.get_topology_name();
		vtk_ghost_type.create_vtk_ghost_type();

		// create the node corresponding to the different vtkGhostType
		current_node[tmp_path + "/fields/vtkGhostType/association"].set("element");
		current_node[tmp_path + "/fields/vtkGhostType/topology"].set(meshname);
		current_node[tmp_path + "/fields/vtkGhostType/volume_dependent"].set("false");
		current_node[tmp_path + "/fields/vtkGhostType/values"]
			.set_external(vtk_ghost_type.get_vector(), vtk_ghost_type.get_size(), 0, 1, sizeof(uint8_t));
	}
}

void catalyst_plugin::create_catalyst_execute_conduit_node(conduit_node* execute_node, PC_tree_t& execute_spec)
{
	// walk the spec tree and create corresponding catalyst nodes.
	struct Spec_tree_node {
		PC_tree_t tree;
		std::string name;
		conduit_node* parent_node;
	};

	std::stack<Spec_tree_node> remaining_tree_and_parent_node;
	remaining_tree_and_parent_node.push({execute_spec, "catalyst", execute_node});
	while (!remaining_tree_and_parent_node.empty()) {
		auto current = remaining_tree_and_parent_node.top();
		remaining_tree_and_parent_node.pop();
		logger().debug("Read node of name `{}'", current.name);
		if (current.name == "ghost_layers") {
			logger().debug(" ghost_layers keys will be read after");
		} else {
			auto current_node = conduit_cpp::cpp_node(current.parent_node)[current.name];
			switch (current.tree.node->type) {
			case YAML_NO_NODE:
				throw PDI::Spectree_error{current.tree, "Unsupported Empty YAML Node for variable `{}'", current.name};
				// logger().error("Unsupported Empty YAML Node for variable `{}'", current.name);
				break;
			case YAML_SCALAR_NODE:
				switch (current.tree.node->data.scalar.style) {
				case YAML_PLAIN_SCALAR_STYLE:
				case YAML_SINGLE_QUOTED_SCALAR_STYLE:
				case YAML_DOUBLE_QUOTED_SCALAR_STYLE: {
					// handle integer or float/double type that depend perhaps on scalar PDI data
					std::string data_name{PDI::to_string(current.tree)};
					logger().debug("Read value of an integer or float or string for data=`{}'", data_name);
					PDI::Expression data_expression{PDI::to_string(current.tree)};

					PDI::Ref_r spec_ref = data_expression.to_ref(context());
					if (!spec_ref) {
						logger().debug("problem !spec_ref");
						throw PDI::Value_error{"Error of right access for: `{}'", data_name};
					}
					auto data_type = spec_ref.type()->evaluate(context());
					if (!data_type) {
						logger().debug("problem !data_type");
						throw PDI::Spectree_error{current.tree, "Error of right access for: `{}'", data_name};
					}
					if (auto&& scalar_datatype = std::dynamic_pointer_cast<const PDI::Scalar_datatype>(data_type)) {
						logger().debug("case scalar type `{}'", data_name);
						set_value_for_pdi_scalar_datatype(conduit_cpp::c_node(&current_node), current.tree, data_name, *scalar_datatype, spec_ref);
					} else if (auto&& array_datatype = std::dynamic_pointer_cast<const PDI::Array_datatype>(data_type)) {
						logger().debug("case array type `{}'", data_name);

						// check the array_datatype is a string
						PDI::Datatype_sptr type = array_datatype->subtype();
						// case multi dimensional array ??
						while (auto&& array_type = std::dynamic_pointer_cast<const PDI::Array_datatype>(type)) {
							type = array_type->subtype();
						}
						auto array_scalar_datatype = std::dynamic_pointer_cast<const PDI::Scalar_datatype>(type);
						if (!array_scalar_datatype) {
							// logger().error("Array subtype of variable {} should be scalar type.", name);
							throw PDI::Spectree_error{current.tree, "Array subtype of variable `{}' should be scalar type.", current.name};
						}
						PDI::Scalar_kind scalar_kind = array_scalar_datatype->kind();
						if (scalar_kind == PDI::Scalar_kind::SIGNED && array_scalar_datatype->buffersize() == sizeof(char)) {
							logger().debug("scalar kind of the array is signed");
							current_node.set_string(PDI::to_string(current.tree));
						} else if (scalar_kind == PDI::Scalar_kind::UNSIGNED && array_scalar_datatype->buffersize() == sizeof(unsigned char)) {
							logger().debug("scalar_kind of the array is unsigned");
							current_node.set_string(PDI::to_string(current.tree));
						} else {
							throw PDI::Spectree_error{current.tree, "The scalar type must be a string for `{}'.", current.name};
						}
					} else {
						throw PDI::Spectree_error{current.tree, "The scalar type must be a string for `{}'.", current.name};
					}
				} break;
				case YAML_LITERAL_SCALAR_STYLE:
				case YAML_FOLDED_SCALAR_STYLE:
				case YAML_ANY_SCALAR_STYLE:
					throw PDI::Spectree_error{current.tree, "Unsupported YAML scalar style for variable `{}'", current.name};
					break;
				}
				break;
			case YAML_SEQUENCE_NODE:
				throw PDI::Spectree_error{current.tree, "Unsupported Sequence YAML Node for variable `{}'", current.name};
				break;
			case YAML_MAPPING_NODE:
				int data_tree_size = PDI::len(current.tree);
				// Check for dynamic PDI Data array
				bool pdi_data_array = false;
				for (int index = data_tree_size - 1; index >= 0; --index) {
					auto key = PC_get(current.tree, "{%d}", index);
					if (PDI::to_string(key) == "PDI_data_array") {
						this->fill_node_with_pdi_data_array(conduit_cpp::c_node(&current_node), current.tree);
						pdi_data_array = true;
						break; // break the loop
					}
				}
				if (pdi_data_array) {
					break; // break the case
				}
				// reverse order to get the correct order when popping the stack.
				for (int index = data_tree_size - 1; index >= 0; --index) {
					auto key = PC_get(current.tree, "{%d}", index);
					auto value = PC_get(current.tree, "<%d>", index);
					remaining_tree_and_parent_node.push({value, PDI::to_string(key), conduit_cpp::c_node(&current_node)});
				}
			}
		}
	}
}

void catalyst_plugin::run_catalyst_execute()
{
	assert(catalyst_is_initialized);

	logger().trace("Run catalyst_execute()");
	conduit_cpp::Node node;
	std::vector<Catalyst_plugin_structured_ghost> list_vtkGhostType_to_create; // the object used to construct and to store the vtkGhostType field(s)
	auto execute_spec = PC_get(this->m_spec_tree, ".execute");

	logger().debug("Read m_spec_tree execute");
	conduit_node* node_pointer = conduit_cpp::c_node(&node);
	// create the Conduit Node for catalyst_execute;
	create_catalyst_execute_conduit_node(node_pointer, execute_spec);

	logger().debug("Read Ghost layers for creating vtk_ghost_type");
	// read information to create the vtkGhostType for paraview (read "ghost_layers" node in the yaml file)
	build_vtk_ghost_type(node_pointer, execute_spec, list_vtkGhostType_to_create);

	if (logger().level() == spdlog::level::debug || logger().level() == spdlog::level::trace) {
		logger().info("Print Conduit Node including vtk ghost type created ...");
		node.print();
	}

	logger().debug("catalyst_execute call...");
	auto result = catalyst_execute(node_pointer);
	if (result != catalyst_status_ok) {
		throw PDI::System_error("catalyst_execute fails with error message `{}`", status_to_string(result));
	}
	logger().debug("end catalyst_execute call...");
}

void catalyst_plugin::run_catalyst_finalize()
{
	if (catalyst_is_initialized) {
		logger().debug("catalyst_finalize call...");
		conduit_cpp::Node node;
		auto result = catalyst_finalize(conduit_cpp::c_node(&node));
		if (result != catalyst_status_ok) {
			throw PDI::System_error("catalyst_finalize fails with error message `{}`", status_to_string(result));
		}
		logger().debug("end catalyst_finalize call...");
	}
}

void catalyst_plugin::fill_node_with_pdi_data_array(conduit_node* node, PC_tree_t& tree)
{
	// check PDI_data_array is present in tree
	auto name_spec = PC_get(tree, ".PDI_data_array");
	if (PC_status(name_spec)) {
		throw PDI::Spectree_error{tree, "No \"name\" child in PDI_data_array spec."};
	}

	std::string name = PDI::to_string(name_spec);
	PDI::Ref_r ref_r = context()[name].ref();
	// check the data can be read from PDI
	if (!ref_r) {
		logger().warn("Cannot read `{}' this data is not available", name);
		// Remark: This error can happen outside PDI_init. This implies this is not a real config error.
		throw PDI::System_error{"No \"name\" child in PDI_data_array spec `{}'.", name};
	}

	auto data_type = ref_r.type();
	if (auto array_datatype = std::dynamic_pointer_cast<const PDI::Array_datatype>(data_type)) {
		set_value_for_pdi_array_datatype(node, name, tree, *array_datatype, ref_r);
	} else {
		// Remark: This error can happen outside PDI_init. This implies this is not a real config error.
		throw PDI::System_error{"Unsupported datatype for variable: `{}'. The type should be array type.", name};
	}
}

void catalyst_plugin::set_value_for_pdi_scalar_datatype(
	conduit_node* node,
	PC_tree_t& tree,
	const std::string& name,
	const PDI::Scalar_datatype& scalar_datatype,
	PDI::Ref_r& ref_r
)
{
	// remark: the different type of Conduit integer and float is defined in the configuration step of cmake.
	PDI::Scalar_kind scalar_kind = scalar_datatype.kind();
	if (scalar_kind == PDI::Scalar_kind::SIGNED) {
		auto buffer_size = scalar_datatype.buffersize();
		if (buffer_size == sizeof(conduit_int8)) {
			catalyst_conduit_node_set_int8(node, *static_cast<const conduit_int8*>(ref_r.get()));
		} else if (buffer_size == sizeof(conduit_int16)) {
			catalyst_conduit_node_set_int16(node, *static_cast<const conduit_int16*>(ref_r.get()));
		} else if (buffer_size == sizeof(conduit_int32)) {
			catalyst_conduit_node_set_int32(node, *static_cast<const conduit_int32*>(ref_r.get()));
		} else if (buffer_size == sizeof(conduit_int64)) {
			catalyst_conduit_node_set_int64(node, *static_cast<const conduit_int64*>(ref_r.get()));
		} else {
			throw PDI::Spectree_error{tree, "Unknown SIGNED buffer size of `{}' for variable `{}'", buffer_size, name};
		}
	} else if (scalar_kind == PDI::Scalar_kind::UNSIGNED) {
		auto buffer_size = scalar_datatype.buffersize();
		if (buffer_size == sizeof(conduit_uint8)) {
			catalyst_conduit_node_set_uint8(node, *static_cast<const conduit_uint8*>(ref_r.get()));
		} else if (buffer_size == sizeof(conduit_uint16)) {
			catalyst_conduit_node_set_uint16(node, *static_cast<const conduit_uint16*>(ref_r.get()));
		} else if (buffer_size == sizeof(conduit_uint32)) {
			catalyst_conduit_node_set_uint32(node, *static_cast<const conduit_uint32*>(ref_r.get()));
		} else if (buffer_size == sizeof(conduit_uint64)) {
			catalyst_conduit_node_set_uint64(node, *static_cast<const conduit_uint64*>(ref_r.get()));
		} else {
			throw PDI::Spectree_error{tree, "Unknown UNSIGNED buffer size of `{}' for variable `{}'", buffer_size, name};
		}
	} else if (scalar_kind == PDI::Scalar_kind::FLOAT) {
		auto buffer_size = scalar_datatype.buffersize();
		if (buffer_size == sizeof(conduit_float32)) {
			catalyst_conduit_node_set_float32(node, *static_cast<const conduit_float32*>(ref_r.get()));
		} else if (buffer_size == sizeof(conduit_float64)) {
			catalyst_conduit_node_set_float64(node, *static_cast<const conduit_float64*>(ref_r.get()));
		} else {
			throw PDI::Spectree_error{tree, "Unknown FLOAT buffer size of `{}' for variable `{}'", buffer_size, name};
		}
	} else {
		throw PDI::Spectree_error{tree, "Unknown Scalar Type for variable `{}'", name};
	}
}

void catalyst_plugin::get_conduit_index_t_value(PC_tree_t& spec, const std::string& name, conduit_index_t& value)
{
	if (!PC_status(spec)) {
		long tmp_value;
		if (spec.node->type == YAML_SCALAR_NODE) {
			PDI::Expression data_expression{PDI::to_string(spec)};
			PDI::Ref_r spec_ref = data_expression.to_ref(context());
			if (!spec_ref) {
				throw PDI::System_error("The PDI data named \"{}\" is not readable.", name);
			}
			auto data_type = spec_ref.type()->evaluate(context());
			if (auto scalar_datatype = std::dynamic_pointer_cast<const PDI::Scalar_datatype>(data_type)) {
				PDI::Scalar_kind scalar_kind = (*scalar_datatype).kind();
				if (scalar_kind == PDI::Scalar_kind::SIGNED || scalar_kind == PDI::Scalar_kind::UNSIGNED) {
					tmp_value = data_expression.to_long(context());
				} else {
					throw PDI::Spectree_error{
						spec,
						"Unknown Scalar Type for variable `{}'. The type must be an integer signed or unsigned)",
						PDI::to_string(spec)
					};
				}
			} else {
				throw PDI::Spectree_error{spec, "The datatype must be a scalar datatype for variable: `{}'", PDI::to_string(spec)};
			}
		} else {
			throw PDI::Spectree_error{spec, "Supported only YAML_SCALAR_NODE for variable `{}'", name};
		}

		if (sizeof(conduit_index_t) == sizeof(long)) {
			// case long = int32 = conduit_index_t (sizeof = 4)
			// case long = int64 = conduit_index_t (sizeof = 8)
			value = tmp_value;
		} else {
			// case int64=long > conduit_index_t=int32
			// case int32=long < conduit_index_t=int64
			value = static_cast<conduit_index_t>(tmp_value);
			if (value != tmp_value) {
				throw PDI::System_error{"Error in cast of a type conduit_index_t in long. `{}' != `{}'", value, tmp_value};
			}
		}
	}
}

void catalyst_plugin::set_value_for_pdi_array_datatype(
	conduit_node* node,
	const std::string& name,
	PC_tree_t& tree,
	const PDI::Array_datatype& array_datatype,
	PDI::Ref_r& ref_r
)
{
	PDI::Datatype_sptr type = array_datatype.subtype();
	while (auto&& array_type = std::dynamic_pointer_cast<const PDI::Array_datatype>(type)) {
		type = array_type->subtype();
	}
	auto scalar_datatype = std::dynamic_pointer_cast<const PDI::Scalar_datatype>(type);
	if (!scalar_datatype) {
		throw PDI::Spectree_error{tree, "Array subtype of variable `{}' should be scalar type.", name};
		return;
	}

	conduit_index_t num_elements = 0;
	auto size_spec = PC_get(tree, ".size");
	get_conduit_index_t_value(size_spec, name, num_elements);

	if (num_elements == 0) {
		throw PDI::System_error("Missing the size of an array of name `{}' passed to catalyst.", name);
	}

	conduit_index_t offset = 0;
	auto offset_spec = PC_get(tree, ".offset");
	get_conduit_index_t_value(offset_spec, name, offset);

	conduit_index_t stride = 1;
	auto stride_spec = PC_get(tree, ".stride");
	get_conduit_index_t_value(stride_spec, name, stride);

	// computer endianness is used
	conduit_index_t endianness = CONDUIT_ENDIANNESS_DEFAULT_ID;

	PDI::Scalar_kind scalar_kind = scalar_datatype->kind();
	if (scalar_kind == PDI::Scalar_kind::SIGNED) {
		auto buffer_size = scalar_datatype->buffersize();
		if (buffer_size == sizeof(conduit_int8)) {
			conduit_index_t element_bytes = 1;
			auto pointer = const_cast<conduit_int8*>(static_cast<const conduit_int8*>(ref_r.get()));
			catalyst_conduit_node_set_external_int8_ptr_detailed(
				node,
				pointer,
				num_elements,
				offset * element_bytes,
				stride * element_bytes,
				element_bytes,
				endianness
			);
		} else if (buffer_size == sizeof(conduit_int16)) {
			conduit_index_t element_bytes = 2;
			auto pointer = const_cast<conduit_int16*>(static_cast<const conduit_int16*>(ref_r.get()));
			catalyst_conduit_node_set_external_int16_ptr_detailed(
				node,
				pointer,
				num_elements,
				offset * element_bytes,
				stride * element_bytes,
				element_bytes,
				endianness
			);
		} else if (buffer_size == sizeof(conduit_int32)) {
			conduit_index_t element_bytes = 4;
			auto pointer = const_cast<conduit_int32*>(static_cast<const conduit_int32*>(ref_r.get()));
			catalyst_conduit_node_set_external_int32_ptr_detailed(
				node,
				pointer,
				num_elements,
				offset * element_bytes,
				stride * element_bytes,
				element_bytes,
				endianness
			);
		} else if (buffer_size == sizeof(conduit_int64)) {
			conduit_index_t element_bytes = 8;
			auto pointer = const_cast<conduit_int64*>(static_cast<const conduit_int64*>(ref_r.get()));
			catalyst_conduit_node_set_external_int64_ptr_detailed(
				node,
				pointer,
				num_elements,
				offset * element_bytes,
				stride * element_bytes,
				element_bytes,
				endianness
			);
		} else {
			throw PDI::System_error{"Unknown SIGNED buffer size of `{}' for variable `{}'", buffer_size, name};
		}
	} else if (scalar_kind == PDI::Scalar_kind::UNSIGNED) {
		auto buffer_size = scalar_datatype->buffersize();
		if (buffer_size == sizeof(conduit_uint8)) {
			conduit_index_t element_bytes = 1;
			auto pointer = const_cast<conduit_uint8*>(static_cast<const conduit_uint8*>(ref_r.get()));
			catalyst_conduit_node_set_external_uint8_ptr_detailed(
				node,
				pointer,
				num_elements,
				offset * element_bytes,
				stride * element_bytes,
				element_bytes,
				endianness
			);
		} else if (buffer_size == sizeof(conduit_uint16)) {
			conduit_index_t element_bytes = 2;
			auto pointer = const_cast<conduit_uint16*>(static_cast<const conduit_uint16*>(ref_r.get()));
			catalyst_conduit_node_set_external_uint16_ptr_detailed(
				node,
				pointer,
				num_elements,
				offset * element_bytes,
				stride * element_bytes,
				element_bytes,
				endianness
			);
		} else if (buffer_size == sizeof(conduit_uint32)) {
			conduit_index_t element_bytes = 4;
			auto pointer = const_cast<conduit_uint32*>(static_cast<const conduit_uint32*>(ref_r.get()));
			catalyst_conduit_node_set_external_uint32_ptr_detailed(
				node,
				pointer,
				num_elements,
				offset * element_bytes,
				stride * element_bytes,
				element_bytes,
				endianness
			);
		} else if (buffer_size == sizeof(conduit_uint64)) {
			conduit_index_t element_bytes = 8;
			auto pointer = const_cast<conduit_uint64*>(static_cast<const conduit_uint64*>(ref_r.get()));
			catalyst_conduit_node_set_external_uint64_ptr_detailed(
				node,
				pointer,
				num_elements,
				offset * element_bytes,
				stride * element_bytes,
				element_bytes,
				endianness
			);
		} else {
			throw PDI::System_error{"Unknown UNSIGNED buffer size of `{}' for variable `{}'", buffer_size, name};
		}
	} else if (scalar_kind == PDI::Scalar_kind::FLOAT) {
		auto buffer_size = scalar_datatype->buffersize();
		if (buffer_size == sizeof(conduit_float32)) {
			conduit_index_t element_bytes = 4;
			auto pointer = const_cast<conduit_float32*>(static_cast<const conduit_float32*>(ref_r.get()));
			catalyst_conduit_node_set_external_float32_ptr_detailed(
				node,
				pointer,
				num_elements,
				offset * element_bytes,
				stride * element_bytes,
				element_bytes,
				endianness
			);
		} else if (buffer_size == sizeof(conduit_float64)) {
			conduit_index_t element_bytes = 8;
			auto pointer = const_cast<conduit_float64*>(static_cast<const conduit_float64*>(ref_r.get()));
			catalyst_conduit_node_set_external_float64_ptr_detailed(
				node,
				pointer,
				num_elements,
				offset * element_bytes,
				stride * element_bytes,
				element_bytes,
				endianness
			);
		} else {
			throw PDI::System_error{"Unknown FLOAT buffer size of `{}' for variable `{}'", buffer_size, name};
		}
	} else {
		throw PDI::System_error{"Unknown Scalar Type for variable `{}'", name};
	}
}

std::string catalyst_plugin::read_pdi_execute_event_name()
{
	std::string event_name;
	auto execute_spec = PC_get(this->m_spec_tree, ".on_event");
	if (PC_status(execute_spec) == PC_OK) {
		event_name = PDI::to_string(execute_spec);
	} else {
		throw PDI::Spectree_error{execute_spec, "No event name for catalyst plugin is given `{}'.", event_name};
	}
	logger().trace("catalyst_execute will be call in event `{}'.", event_name);
	return event_name;
}
