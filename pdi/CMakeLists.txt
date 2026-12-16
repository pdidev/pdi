#=============================================================================
# Copyright (C) 2015-2026 Commissariat a l'energie atomique et aux energies alternatives (CEA)
# Copyright (C) 2026 Julien Bigot <julien@julien-bigot.fr>
#
# All rights reserved.
#
# Redistribution and use in source and binary forms, with or without
# modification, are permitted provided that the following conditions are met:
# * Redistributions of source code must retain the above copyright notice,
#   this list of conditions and the following disclaimer.
# * Redistributions in binary form must reproduce the above copyright notice,
#   this list of conditions and the following disclaimer in the documentation
#   and/or other materials provided with the distribution.
# * Neither the names of CEA, nor the names of the contributors may be used to
#   endorse or promote products derived from this software without specific
#   prior written  permission.
#
# THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
# AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
# IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
# ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE
# LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
# CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
# SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
# INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
# CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
# ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
# POSSIBILITY OF SUCH DAMAGE.
#=============================================================================

cmake_minimum_required(VERSION 3.22...4.2)
project(PDI LANGUAGES CXX C)
list(APPEND CMAKE_MODULE_PATH "${PDI_SOURCE_DIR}/cmake")


# Version

file(READ ../VERSION PDI_VERSION)
string(STRIP "${PDI_VERSION}" PDI_VERSION)
string(REGEX MATCH "([0-9A-Za-z]+)\\.([0-9A-Za-z]+)\\.([0-9A-Za-z]+)(-([0-9A-Za-z]+))?" "\\1;\\2;\\3" "${PDI_VERSION}")
set(PDI_VERSION_MAJOR "${CMAKE_MATCH_1}")
set(PDI_VERSION_MINOR "${CMAKE_MATCH_2}")
set(PDI_VERSION_PATCH "${CMAKE_MATCH_3}")
set(PDI_VERSION_MODIF "${CMAKE_MATCH_4}")
set(PDI_PRE_RELEASE "${CMAKE_MATCH_5}")
if("git" STREQUAL "${PDI_PRE_RELEASE}" OR "alpha" STREQUAL "${PDI_PRE_RELEASE}")
	execute_process(COMMAND "${PDI_SOURCE_DIR}/cmake/version-uid" "${PDI_PRE_RELEASE}" WORKING_DIRECTORY "${PDI_SOURCE_DIR}" OUTPUT_VARIABLE PDI_VERSION_MODIF OUTPUT_STRIP_TRAILING_WHITESPACE)
endif()
set(PDI_VERSION "${PDI_VERSION_MAJOR}.${PDI_VERSION_MINOR}.${PDI_VERSION_PATCH}")
set(PDI_VERSION "${PDI_VERSION}${PDI_VERSION_MODIF}")


# Build options

option(BUILD_DOCUMENTATION "Build documentation" ON)
option(BUILD_TESTING       "Build tests" ON)
option(BUILD_FORTRAN       "Enable Fortran support" ON)
option(BUILD_PYTHON        "Enable Python support" "${BUILD_UNSTABLE}")
option(BUILD_KOKKOS        "Enable Kokkos support (share Kokkos::View with the kokkos_view datatype)" OFF)


# Language support

if("${BUILD_FORTRAN}")
	enable_language(Fortran)
endif()


# Includes

include(CTest)
include(CMakePackageConfigHelpers)
if("${BUILD_FORTRAN}")
	include(DefaultKind)
endif()
include(DeprecatedAlias)
include(GenerateExportHeader)
set(_REAL_PROJECT_NAME "${PROJECT_NAME}")
set(PROJECT_NAME pdi)
include(GNUInstallDirs)
set(PROJECT_NAME "${_REAL_PROJECT_NAME}")
set(INSTALL_PDIDATADIR "${CMAKE_INSTALL_DATADIR}/pdi" CACHE PATH "PDI data directory (DATADIR/pdi)")
pdi_deprecated_alias(INSTALL_CMAKEDIR INSTALL_PDICMAKEDIR "PDI cmake modules (PDIDATADIR/cmake)")
set(INSTALL_PDICMAKEDIR "${INSTALL_PDIDATADIR}/cmake"  CACHE PATH "PDI cmake modules (PDIDATADIR/cmake)")
set(INSTALL_PDIPLUGINDIR  "${CMAKE_INSTALL_LIBDIR}/pdi/plugins_${PDI_VERSION}" CACHE PATH "cmake modules (LIBDIR/pdi/plugins_${PDI_VERSION})")


# Dependencies

set(PARACONF_COMPONENTS "C")
if("${BUILD_FORTRAN}")
	list(APPEND PARACONF_COMPONENTS "f90")
endif()
set(PDI_REQUIRED_PARACONF_VERSION 1.0) # used in PDIConfig too
find_package(paraconf "${PDI_REQUIRED_PARACONF_VERSION}" REQUIRED COMPONENTS ${PARACONF_COMPONENTS}) # must match PDIConfig.cmake.in
set(PDI_REQUIRED_SPDLOG_VERSION 1.9) # used in PDIConfig too
find_package(spdlog "${PDI_REQUIRED_SPDLOG_VERSION}" REQUIRED) # must match PDIConfig.cmake.in
if("${BUILD_PYTHON}")
	set(PDI_REQUIRED_PYTHON_VERSION 3.10) # used in PDIConfig too
	find_package(Python3Path "${PDI_REQUIRED_PYTHON_VERSION}" REQUIRED COMPONENTS Interpreter Development)
	set(Python_ADDITIONAL_VERSIONS "${Python3_VERSION}" CACHE STRING "Python version found by FindPython3 for coherency" FORCE)
	set(PYBIND11_PYTHON_VERSION "${Python3_VERSION}" CACHE STRING "Python version to use for compiling modules" FORCE)
	set(PDI_REQUIRED_PYBIND11_VERSION 2.9) # used in PDIConfig too
	find_package(pybind11 "${PDI_REQUIRED_PYBIND11_VERSION}" REQUIRED)
endif()
if("${BUILD_KOKKOS}")
	set(PDI_REQUIRED_KOKKOS_VERSION 5.0) # used in PDIConfig too, tested with 5.2 and 5.3
	find_package(Kokkos "${PDI_REQUIRED_KOKKOS_VERSION}" REQUIRED) # must match PDIConfig.cmake.in
endif()
if("${BUILD_FORTRAN}" OR "${BUILD_DOCUMENTATION}")
	add_subdirectory("../vendor/zpp-1.1.2/" "zpp")
endif()


# Check for some portability stuff and generate config.h

if(IS_ABSOLUTE "${INSTALL_PDIPLUGINDIR}")
	set(PDI_DEFAULT_PLUGIN_PATH "${INSTALL_PDIPLUGINDIR}")
else()
	file(RELATIVE_PATH PDI_DEFAULT_PLUGIN_PATH "/${CMAKE_INSTALL_LIBDIR}" "/${INSTALL_PDIPLUGINDIR}" )
endif()

if("${BUILD_FORTRAN}")
	get_default_kind(INTEGER   PDI_INTEGER_DEFAULT_KIND)
	get_default_kind(CHARACTER PDI_CHARACTER_DEFAULT_KIND)
	get_default_kind(REAL      PDI_REAL_DEFAULT_KIND)
	get_default_kind(LOGICAL   PDI_LOGICAL_DEFAULT_KIND)
endif()
configure_file(src/config.h.in config.h @ONLY)
configure_file(src/version.h.in pdi/version.h @ONLY)


# C API library

set(PDI_C_SRC
		src/array_datatype.cxx
		src/context.cxx
		src/data_descriptor.cxx
		src/data_descriptor_impl.cxx
		src/data_store.cxx
		src/datatype.cxx
		src/datatype_template.cxx
		src/error.cxx
		src/expression.cxx
		src/expression/impl.cxx
		src/expression/impl/float_literal.cxx
		src/expression/impl/int_literal.cxx
		src/expression/impl/mapping.cxx
		src/expression/impl/operation.cxx
		src/expression/impl/reference_expression.cxx
		src/expression/impl/sequence.cxx
		src/expression/impl/string_literal.cxx
		src/logger.cxx
		src/paraconf_wrapper.cxx
		src/pdi.cxx
		src/plugin.cxx
		src/plugin_store.cxx
		src/pointer_datatype.cxx
		src/record_datatype.cxx
		src/ref_any.cxx
		src/scalar_datatype.cxx
		src/string_tools.cxx
		src/tuple_datatype.cxx
		src/view_datatype.cxx
)
add_library(PDI_C SHARED ${PDI_C_SRC})
generate_export_header(PDI_C BASE_NAME pdi EXPORT_FILE_NAME pdi/export.h)
target_include_directories(PDI_C
		PUBLIC "$<BUILD_INTERFACE:${PDI_BINARY_DIR}>"  "$<BUILD_INTERFACE:${PDI_SOURCE_DIR}/include/>"
		PRIVATE "$<BUILD_INTERFACE:${PDI_SOURCE_DIR}/src>")
target_link_libraries(PDI_C
		PUBLIC paraconf::paraconf ${CMAKE_DL_LIBS}
		PRIVATE spdlog::spdlog)
target_compile_features(PDI_C PUBLIC cxx_std_20 c_std_17)
set_property(TARGET PDI_C PROPERTY LIBRARY_OUTPUT_NAME "pdi")
set_property(TARGET PDI_C PROPERTY ENABLE_EXPORTS TRUE)
set_property(TARGET PDI_C PROPERTY C_VISIBILITY_PRESET hidden)
set_property(TARGET PDI_C PROPERTY CXX_VISIBILITY_PRESET hidden)
set_property(TARGET PDI_C PROPERTY POSITION_INDEPENDENT_CODE ON)
set_property(TARGET PDI_C PROPERTY VERSION ${PDI_VERSION})
set_property(TARGET PDI_C PROPERTY SOVERSION ${PDI_VERSION_MAJOR})
set_property(TARGET PDI_C PROPERTY PDI_MAJOR_VERSION ${PDI_VERSION_MAJOR})
set_property(TARGET PDI_C APPEND PROPERTY COMPATIBLE_INTERFACE_STRING PDI_MAJOR_VERSION)
add_library(PDI::pdi   ALIAS PDI_C)
add_library(PDI::PDI_C ALIAS PDI_C)
install(TARGETS PDI_C EXPORT PDI_C_EXPORT
		LIBRARY DESTINATION "${CMAKE_INSTALL_LIBDIR}" COMPONENT Runtime NAMELINK_COMPONENT Development
		ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}" COMPONENT Development
		INCLUDES DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
)
install(FILES
		"${PDI_SOURCE_DIR}/include/pdi.h"
		DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
		COMPONENT Development
)
install(FILES
		"${PDI_BINARY_DIR}/pdi/export.h"
		"${PDI_BINARY_DIR}/pdi/version.h"
		DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}/pdi"
		COMPONENT Development
)
install(EXPORT PDI_C_EXPORT NAMESPACE "PDI::" DESTINATION "${INSTALL_PDICMAKEDIR}" FILE "PDI_C.cmake")


# C++ plugin API library

add_library(PDI_plugins INTERFACE)
target_link_libraries(PDI_plugins INTERFACE PDI::PDI_C spdlog::spdlog)
add_library(PDI::PDI_plugins ALIAS PDI_plugins)
install(TARGETS PDI_plugins EXPORT PDI_plugins_EXPORT
		LIBRARY DESTINATION "${CMAKE_INSTALL_LIBDIR}" COMPONENT Runtime NAMELINK_COMPONENT Development
		ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}" COMPONENT Development
		INCLUDES DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
)
install(DIRECTORY "${PDI_SOURCE_DIR}/include/pdi"
		DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
		COMPONENT Development
		FILES_MATCHING PATTERN *.h PATTERN python/*.h EXCLUDE
)
install(EXPORT PDI_plugins_EXPORT NAMESPACE "PDI::" DESTINATION "${INSTALL_PDICMAKEDIR}" FILE "PDI_plugins.cmake")


# Kokkos support library: header-only, the Kokkos side (pdi/kokkos.h) is compiled in the application, PDI itself does not use Kokkos

if("${BUILD_KOKKOS}")
	add_library(PDI_kokkos INTERFACE)
	target_link_libraries(PDI_kokkos INTERFACE PDI::PDI_plugins Kokkos::kokkos)
	target_compile_features(PDI_kokkos INTERFACE cxx_std_20)
	add_library(PDI::PDI_kokkos ALIAS PDI_kokkos)
	install(TARGETS PDI_kokkos EXPORT PDI_kokkos_EXPORT
			INCLUDES DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
	)
	install(EXPORT PDI_kokkos_EXPORT NAMESPACE "PDI::" DESTINATION "${INSTALL_PDICMAKEDIR}" FILE "PDI_kokkos.cmake")
endif()


# pdirun

file(COPY scripts/pdirun_intree DESTINATION "${CMAKE_BINARY_DIR}/")
add_executable(pdirun IMPORTED)
add_executable(PDI::pdirun IMPORTED)
set_target_properties(pdirun PDI::pdirun PROPERTIES IMPORTED_LOCATION "${CMAKE_BINARY_DIR}/pdirun_intree")
install(PROGRAMS scripts/pdirun
		DESTINATION "${CMAKE_INSTALL_BINDIR}"
		COMPONENT Runtime
)


if("${BUILD_PYTHON}")
	
	# C++ python support library
	add_library(PDI_pysupport SHARED src/python/python_ref_wrapper.cxx src/python/tools.cxx)
	target_include_directories(PDI_pysupport PUBLIC
			"$<BUILD_INTERFACE:${PDI_SOURCE_DIR}/include>"
			PRIVATE "$<BUILD_INTERFACE:${PDI_SOURCE_DIR}/src>"
	)
	target_link_libraries(PDI_pysupport PUBLIC pybind11::pybind11 pybind11::python_link_helper PDI::PDI_plugins)
	set_property(TARGET PDI_pysupport PROPERTY LIBRARY_OUTPUT_NAME "pdi_pysupport")
	set_property(TARGET PDI_pysupport PROPERTY ENABLE_EXPORTS TRUE)
	set_property(TARGET PDI_pysupport PROPERTY C_VISIBILITY_PRESET hidden)
	set_property(TARGET PDI_pysupport PROPERTY CXX_VISIBILITY_PRESET hidden)
	set_property(TARGET PDI_pysupport PROPERTY POSITION_INDEPENDENT_CODE ON)
	set_property(TARGET PDI_pysupport PROPERTY VERSION ${PDI_VERSION})
	set_property(TARGET PDI_pysupport PROPERTY SOVERSION ${PDI_VERSION_MAJOR})
	set_property(TARGET PDI_pysupport PROPERTY PDI_MAJOR_VERSION ${PDI_VERSION_MAJOR})
	set_property(TARGET PDI_pysupport APPEND PROPERTY COMPATIBLE_INTERFACE_STRING PDI_MAJOR_VERSION)
	add_library(PDI::PDI_pysupport ALIAS PDI_pysupport)
	install(TARGETS PDI_pysupport EXPORT PDI_pysupport_EXPORT
			LIBRARY DESTINATION "${CMAKE_INSTALL_LIBDIR}" COMPONENT Runtime NAMELINK_COMPONENT Development
			ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}" COMPONENT Development
			INCLUDES DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
	)
	install(DIRECTORY "${PDI_SOURCE_DIR}/include/pdi/python"
			DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}/pdi"
			COMPONENT Development
	)
	install(EXPORT PDI_pysupport_EXPORT NAMESPACE "PDI::" DESTINATION "${INSTALL_PDICMAKEDIR}" FILE "PDI_pysupport.cmake")
	
	
	# Python API module
	
	pybind11_add_module(PDI_python MODULE src/python/pdi.cxx)
	target_link_libraries(PDI_python PRIVATE PDI::PDI_pysupport)
	target_include_directories(PDI_python PRIVATE
			"${PDI_SOURCE_DIR}/include"
			"${PDI_SOURCE_DIR}/src"
	)
	set_property(TARGET PDI_python PROPERTY LIBRARY_OUTPUT_NAME "_pdi")
	set_property(TARGET PDI_python PROPERTY ENABLE_EXPORTS TRUE)
	set_property(TARGET PDI_python PROPERTY C_VISIBILITY_PRESET hidden)
	set_property(TARGET PDI_python PROPERTY CXX_VISIBILITY_PRESET hidden)
	set_property(TARGET PDI_python PROPERTY POSITION_INDEPENDENT_CODE ON)
	set_property(TARGET PDI_python PROPERTY LIBRARY_OUTPUT_DIRECTORY pdi)
	install(TARGETS PDI_python
			LIBRARY DESTINATION "${Python3Path_INSTALL_SITEARCHDIR}/pdi" COMPONENT Runtime
	)
	install(DIRECTORY src/python/pdi
			DESTINATION "${Python3Path_INSTALL_SITEARCHDIR}"
			COMPONENT Runtime
	)
	configure_file("src/python/pdi/__init__.py" "pdi" COPYONLY)

endif()


# Fortran API library

if("${BUILD_FORTRAN}")
	file(MAKE_DIRECTORY "${PDI_BINARY_DIR}/fmoddir")
	zpp_preprocess(OUTPUT PDIF_H SOURCES src/fortran/pdif.h.zpp)
	add_custom_target(mv_zpp_files # we put in in fmoddir because pdif.h is compiler dependant
			COMMAND "${CMAKE_COMMAND}" -E copy_if_different "${PDIF_H}" "${PDI_BINARY_DIR}/fmoddir/pdif.h"
			DEPENDS "${PDIF_H}"
			VERBATIM
	)
	zpp_preprocess(OUTPUT PDI_F90 SOURCES src/fortran/pdi.f90.zpp)
	add_library(PDI_f90 SHARED ${PDI_F90} src/fortran/pdi_c.f90)
	target_link_libraries(PDI_f90 PUBLIC PDI::PDI_C paraconf::paraconf_f90 PRIVATE PDI::PDI_plugins)
	add_dependencies(PDI_f90 mv_zpp_files)
	target_include_directories(PDI_f90 PUBLIC
			"$<BUILD_INTERFACE:${PDI_BINARY_DIR}/fmoddir>"
			PRIVATE "$<BUILD_INTERFACE:${PDI_SOURCE_DIR}/src>"
	)
	set_property(TARGET PDI_f90 PROPERTY LIBRARY_OUTPUT_NAME "pdi_f90")
	set_property(TARGET PDI_f90 PROPERTY VERSION ${PDI_VERSION})
	set_property(TARGET PDI_f90 PROPERTY SOVERSION ${PDI_VERSION_MAJOR})
	set_property(TARGET PDI_f90 PROPERTY PDI_MAJOR_VERSION ${PDI_VERSION_MAJOR})
	set_property(TARGET PDI_f90 APPEND PROPERTY COMPATIBLE_INTERFACE_STRING PDI_MAJOR_VERSION)
	set_property(TARGET PDI_f90 PROPERTY Fortran_MODULE_DIRECTORY "${PDI_BINARY_DIR}/fmoddir/")
	# Expect compilers to provide compatible modules at the minor release level at least
	string(REGEX REPLACE "^([0-9]*\\.[0-9]*)\\..*$" "\\1" Fortran_COMPILER_MINOR_VERSION "${CMAKE_Fortran_COMPILER_VERSION}")
	set(INSTALL_FMODDIR
		"${CMAKE_INSTALL_LIBDIR}/pdi/finclude/${CMAKE_Fortran_COMPILER_ID}-${Fortran_COMPILER_MINOR_VERSION}"
		CACHE PATH
		"Fortran module directory (LIBDIR/pdi/finclude/${CMAKE_Fortran_COMPILER_ID}-${Fortran_COMPILER_MINOR_VERSION})")
	install(TARGETS PDI_f90 EXPORT pdi_f90_EXPORT
			LIBRARY DESTINATION "${CMAKE_INSTALL_LIBDIR}" COMPONENT Runtime NAMELINK_COMPONENT Development
			ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}" COMPONENT Development
			INCLUDES DESTINATION "${INSTALL_FMODDIR}"
	)
	install(DIRECTORY "${PDI_BINARY_DIR}/fmoddir/"
			DESTINATION "${INSTALL_FMODDIR}"
			COMPONENT Development
	)
	install(EXPORT pdi_f90_EXPORT NAMESPACE "PDI::" DESTINATION "${INSTALL_PDICMAKEDIR}" FILE "PDI_f90.cmake")
	add_library(PDI::pdi_f90     ALIAS PDI_f90)
	add_library(PDI::PDI_f90     ALIAS PDI_f90)
	add_library(PDI::PDI_Fortran ALIAS PDI_f90)
endif()


# Documentation

if("${BUILD_DOCUMENTATION}")
	add_subdirectory(docs docs)
endif()


# Tests

if("${BUILD_TESTING}")
	add_subdirectory(tests tests)
endif()

# Installable config

configure_file(scripts/env.sh.in env.sh @ONLY)
configure_file(scripts/env.xsh env.bash @ONLY)
configure_file(scripts/env.xsh env.zsh @ONLY)
install(FILES
			"${PDI_BINARY_DIR}/env.bash"
			"${PDI_BINARY_DIR}/env.sh"
			"${PDI_BINARY_DIR}/env.zsh"
		DESTINATION "${INSTALL_PDIDATADIR}"
		COMPONENT Runtime
)


configure_file(cmake/PDIConfig.cmake.in PDIConfig.cmake @ONLY)
write_basic_package_version_file("${PDI_BINARY_DIR}/PDIConfigVersion.cmake"
		VERSION "${PDI_VERSION}"
		COMPATIBILITY AnyNewerVersion
)
install(FILES
		"${PDI_BINARY_DIR}/PDIConfig.cmake"
		"${PDI_BINARY_DIR}/PDIConfigVersion.cmake"
		DESTINATION "${INSTALL_PDICMAKEDIR}"
		COMPONENT Development
)
