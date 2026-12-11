# SPDX-FileCopyrightText: Copyright (c) 2026 Commissariat a l'energie atomique et aux energies alternatives (CEA)
# SPDX-License-Identifier: Apache 2.0

cmake_minimum_required(VERSION 3.22...4.2)

if(NOT TARGET GTest::gtest)
	option(INSTALL_GTEST "Enable installation of googletest. (Projects embedding googletest may want to turn this OFF.)" OFF)
	add_subdirectory("../../../../vendor/googletest-56efe39/" "googletest" EXCLUDE_FROM_ALL)
endif()
include(GoogleTest)

set(RUNTEST_DIR "${CMAKE_CURRENT_SOURCE_DIR}/../../cmake/runtest-dir")

# Creation of executable
add_executable(TestPDICatalyst_rectilinear rectilinear_mesh.cpp)

target_link_libraries(TestPDICatalyst_rectilinear
  PRIVATE PDI::PDI_C catalyst::catalyst GTest::gtest_main)

set(CATALYST_SCRIPT_FOLDER ${CMAKE_SOURCE_DIR}/tests/tests_rectilinear)
configure_file(catalyst_serial_rectilinear.yml.in pdi.yml)

add_test(NAME TestPDICatalystRectilinear COMMAND "${RUNTEST_DIR}" "$<TARGET_FILE:TestPDICatalyst_rectilinear>")
set_property(TEST TestPDICatalystRectilinear PROPERTY ENVIRONMENT CATALYST_IMPLEMENTATION_NAME=stub  CATALYST_DATA_DUMP_DIRECTORY=./catalyst_output)