/*
# SPDX-FileCopyrightText: Copyright (c) 2026 Commissariat a l'energie atomique et aux energies alternatives (CEA)
# SPDX-License-Identifier: Apache 2.0
*/


cmake_minimum_required(VERSION 3.22...4.2)

if("${CATALYST_USE_MPI}")
  set(RUNTEST_DIR "${CMAKE_CURRENT_SOURCE_DIR}/../../cmake/runtest-dir")
  # MPI
  find_package(MPI COMPONENTS C CXX REQUIRED)

  # Creation of executable
  add_executable(TestPDICatalystComm
  example.c)

  target_link_libraries(TestPDICatalystComm
    PRIVATE PDI::PDI_C MPI::MPI_C MPI::MPI_CXX)

  set(CATALYST_SCRIPT_FOLDER ${CMAKE_SOURCE_DIR}/tests/tests_comm)
  configure_file(catalyst_comm.yml.in pdi.yml)

  # Remark: [ISSUE] This test needs to use the paraview backend of catalyst to see if it works
  #         as we want to test another communicator than MPI_COMM_WORLD.
endif()