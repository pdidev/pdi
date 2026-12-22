#=============================================================================
# Copyright (C) 2026 Commissariat a l'energie atomique et aux energies alternatives (CEA)
# All rights reserved.
#
# Redistribution and use in source and binary forms, with or without
# modification, are permitted provided that the following conditions are met:
# * Redistributions of source code must retain the above copyright
#   notice, this list of conditions and the following disclaimer.
# * Redistributions in binary form must reproduce the above copyright
#   notice, this list of conditions and the following disclaimer in the
#   documentation and/or other materials provided with the distribution.
# * Neither the name of CEA nor the names of its contributors may be used to
#   endorse or promote products derived from this software without specific
#   prior written permission.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
# IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
# FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
# AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
# LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
# OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
# THE SOFTWARE.
#=============================================================================

cmake_minimum_required(VERSION 3.22...4.2)

if(NOT TARGET GTest::gtest)
	option(INSTALL_GTEST "Enable installation of googletest. (Projects embedding googletest may want to turn this OFF.)" OFF)
	add_subdirectory("../../../vendor/googletest-56efe39/" "googletest" EXCLUDE_FROM_ALL)
endif()
include(GoogleTest)

# Add the plugin path to PDI_PLUGIN_PATH
set_property(DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}" PROPERTY TEST_INCLUDE_FILE "${CMAKE_CURRENT_BINARY_DIR}/TestPath.cmake")
file(GENERATE OUTPUT "${CMAKE_CURRENT_BINARY_DIR}/TestPath.cmake"
     CONTENT "
set(PDI_PLUGIN_PATH \"\$ENV{PDI_PLUGIN_PATH}\")\n
if(\"x\${PDI_PLUGIN_PATH}x\" STREQUAL xx)\n
set(ENV{PDI_PLUGIN_PATH} \"\$<TARGET_FILE_DIR:pdi_kokkos_plugin>\")\n
else()\n
set(ENV{PDI_PLUGIN_PATH} \"\$<TARGET_FILE_DIR:pdi_kokkos_plugin>:\${PDI_PLUGIN_PATH}\")\n
endif()
"
)

# The datatype, with a fake view: the plugin is built in the test, nothing needs Kokkos
add_executable(kokkos_view_datatype_tests view_datatype_tests.cxx ../src/kokkos.cxx ../src/view_datatype.cxx)
# export the symbols of the plugins, that PDI looks up in the executable before searching for a plugin library
set_target_properties(kokkos_view_datatype_tests PROPERTIES ENABLE_EXPORTS TRUE)
target_include_directories(kokkos_view_datatype_tests PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}/../include" "${CMAKE_CURRENT_SOURCE_DIR}/../src" "${CMAKE_CURRENT_SOURCE_DIR}")
target_compile_features(kokkos_view_datatype_tests PRIVATE cxx_std_20)
target_link_libraries(kokkos_view_datatype_tests PDI::PDI_plugins GTest::gmock GTest::gtest GTest::gmock_main)
gtest_discover_tests(kokkos_view_datatype_tests)

# Kokkos views, with the plugin library
if(TARGET PDI::PDI_kokkos)
	# its own main initializes Kokkos, PDI must be finalized before Kokkos (views are held by PDI)
	add_executable(kokkos_tests kokkos_tests.cxx)
	# export the symbols of the probe plugin, that PDI looks up in the executable
	set_target_properties(kokkos_tests PROPERTIES ENABLE_EXPORTS TRUE)
	target_include_directories(kokkos_tests PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}")
	target_link_libraries(kokkos_tests PDI::PDI_kokkos GTest::gmock GTest::gtest)
	# list the tests when running them: the executable initializes Kokkos (thus the GPU, if any)
	# and needs the runtime environment of PDI (env.sh)
	gtest_discover_tests(kokkos_tests DISCOVERY_MODE PRE_TEST)
endif()
