# SPDX-FileCopyrightText: Copyright (c) 2026 Commissariat a l'energie atomique et aux energies alternatives (CEA)
# SPDX-License-Identifier: Apache 2.0

cmake_minimum_required(VERSION 3.22...4.2)

set(RUNTEST_DIR "${CMAKE_CURRENT_SOURCE_DIR}/../../cmake/runtest-dir")

# Creation of executable
add_executable(TestPDICatalystGhost
 example.c)

# MPI
find_package(MPI COMPONENTS C CXX REQUIRED)

target_link_libraries(TestPDICatalystGhost
  PRIVATE PDI::PDI_C MPI::MPI_C)

set(CATALYST_SCRIPT_FOLDER ${CMAKE_SOURCE_DIR}/tests/tests_ghost)
configure_file(catalyst_serial_uniform.yml.in pdi_uniform.yml)

set(CATALYST_SCRIPT_FOLDER ${CMAKE_SOURCE_DIR}/tests/tests_ghost)
configure_file(catalyst_serial_structured.yml.in pdi_structured.yml)

find_package(Python3 COMPONENTS Interpreter)
add_test(NAME TestPDICatalystGhost_uniform COMMAND "${RUNTEST_DIR}" ${Python3_EXECUTABLE} "${CMAKE_SOURCE_DIR}/tests/tests_ghost/run_test.py" "${CMAKE_BINARY_DIR}/tests/tests_ghost/" "${CMAKE_SOURCE_DIR}/tests/tests_ghost/" "uniform")
add_test(NAME TestPDICatalystGhost_structured COMMAND "${RUNTEST_DIR}" ${Python3_EXECUTABLE} "${CMAKE_SOURCE_DIR}/tests/tests_ghost/run_test.py" "${CMAKE_BINARY_DIR}/tests/tests_ghost/" "${CMAKE_SOURCE_DIR}/tests/tests_ghost/" "structured")