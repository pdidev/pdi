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
project(pdi_kokkos_plugin LANGUAGES C CXX)

include(CTest)
include(GNUInstallDirs)

set(INSTALL_PDIDATADIR "${CMAKE_INSTALL_DATADIR}/pdi" CACHE PATH "PDI data directory (DATADIR/pdi)")
set(INSTALL_PDICMAKEDIR "${INSTALL_PDIDATADIR}/cmake" CACHE PATH "PDI cmake modules (PDIDATADIR/cmake)")

find_package(PDI REQUIRED COMPONENTS plugins)


# The plugin: it adds the `kokkos_view` datatype, it does not need Kokkos

add_library(pdi_kokkos_plugin MODULE src/kokkos.cxx src/view_datatype.cxx)
target_link_libraries(pdi_kokkos_plugin PUBLIC PDI::PDI_plugins)
target_include_directories(pdi_kokkos_plugin PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}/include" "${CMAKE_CURRENT_SOURCE_DIR}/src")
set_target_properties(pdi_kokkos_plugin PROPERTIES CXX_VISIBILITY_PRESET hidden)

set(INSTALL_PDIPLUGINDIR "${PDI_DEFAULT_PLUGINDIR}" CACHE PATH "PDI plugins (${PDI_DEFAULT_PLUGINDIR})")
install(TARGETS pdi_kokkos_plugin
		LIBRARY DESTINATION "${INSTALL_PDIPLUGINDIR}"
)


# The header-only support for applications (pdi/kokkos.h), it needs Kokkos 5 or later
# It is available as the `kokkos` component of PDI: find_package(PDI COMPONENTS C kokkos)

install(DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}/include/pdi"
		DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
		FILES_MATCHING PATTERN *.h
)

set(PDI_REQUIRED_KOKKOS_VERSION 5.0) # tested with 5.2 and 5.3
find_package(Kokkos "${PDI_REQUIRED_KOKKOS_VERSION}" QUIET)
if("${Kokkos_FOUND}")
	add_library(PDI_kokkos INTERFACE)
	target_link_libraries(PDI_kokkos INTERFACE PDI::PDI_plugins Kokkos::kokkos)
	target_include_directories(PDI_kokkos INTERFACE
			"$<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/include>"
			"$<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}>"
	)
	target_compile_features(PDI_kokkos INTERFACE cxx_std_20)
	add_library(PDI::PDI_kokkos ALIAS PDI_kokkos)
	install(TARGETS PDI_kokkos EXPORT PDI_kokkos_EXPORT
			INCLUDES DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
	)
	# found by the PDI package config when the `kokkos` component is requested
	install(EXPORT PDI_kokkos_EXPORT NAMESPACE "PDI::" DESTINATION "${INSTALL_PDICMAKEDIR}" FILE "PDI_kokkos.cmake")
else()
	message(STATUS "Kokkos ${PDI_REQUIRED_KOKKOS_VERSION} or later not found: the plugin is built, but not the support for applications, nor its tests with Kokkos")
endif()


if("${BUILD_TESTING}")
	add_subdirectory(tests/)
endif()
