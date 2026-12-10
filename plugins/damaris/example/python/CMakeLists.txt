#=============================================================================
# Copyright (C) 2026 Commissariat a l'energie atomique et aux energies alternatives (CEA)
# Copyright (C) 2026 Institut national de recherche en informatique et en automatique (Inria)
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
# # SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
# INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
# CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
# ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
# POSSIBILITY OF SUCH DAMAGE.
#=============================================================================

# Python (and Dask) in situ analytics through the Damaris `pyscript` support.
# Building is always possible; running requires Damaris built with Python support
# (and Dask for 3dmesh_dask.yml and 3dmesh_dask_client.yml), see README.md.
foreach(PY_EXAMPLE_FILE 3dmesh_py.yml 3dmesh_py.py 3dmesh_dask.yml 3dmesh_dask.py
		3dmesh_dask_client.yml 3dmesh_dask_client.py
		heat2d_images.yml heat2d_images.py)
	configure_file(${PY_EXAMPLE_FILE} ${PY_EXAMPLE_FILE} COPYONLY)
endforeach()
# Damaris writes its log files to ./log
file(MAKE_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/log)

add_executable(3dmesh_py 3dmesh_py.c)
target_link_libraries(3dmesh_py PDI::PDI_C MPI::MPI_C)

add_executable(heat2d_images heat2d_images.c)
target_link_libraries(heat2d_images PDI::PDI_C MPI::MPI_C)

# Tests of the heat2d_images example (with -DBUILD_TESTING=ON, see test_heat2d_images.py).
# The Python embedded in the Damaris servers needs damaris4py, mpi4py and matplotlib, and the
# tutorial comparison also needs the `pdi' Python module of PDI (for the pycall plugin): list their
# directories in DAMARIS_EXAMPLE_PYTHONPATH (`;'-separated). It replaces PYTHONPATH in the tests.
file(STRINGS "${Damaris_INCLUDE_DIRS}/Damaris.h" DAMARIS_EXAMPLE_HAVE_PYTHON REGEX "^#define HAVE_PYTHON_ENABLED")
if(BUILD_TESTING AND DAMARIS_EXAMPLE_HAVE_PYTHON)
	find_package(Python3 REQUIRED COMPONENTS Interpreter)
	set(DAMARIS_EXAMPLE_PYTHONPATH "" CACHE STRING
	    "PYTHONPATH of the example tests (`;'-separated): damaris4py, mpi4py, matplotlib, and pdi for the tutorial test")
	string(REPLACE ";" ":" HEAT2D_PYTHONPATH "${DAMARIS_EXAMPLE_PYTHONPATH}")
	set(HEAT2D_TEST_ENV
	    "PDI_PLUGIN_PATH=$<TARGET_FILE_DIR:pdi_damaris_plugin>"
	    "PYTHONPATH=${HEAT2D_PYTHONPATH}")
	set(HEAT2D_TEST_ARGS
	    --mpiexec "${MPIEXEC_EXECUTABLE} ${MPIEXEC_PREFLAGS} --oversubscribe"
	    --exe $<TARGET_FILE:heat2d_images>
	    --yml ${CMAKE_CURRENT_BINARY_DIR}/heat2d_images.yml
	    --script ${CMAKE_CURRENT_BINARY_DIR}/heat2d_images.py)
	set(HEAT2D_TEST_DIR ${CMAKE_CURRENT_BINARY_DIR}/test_heat2d_images)
	file(MAKE_DIRECTORY ${HEAT2D_TEST_DIR}/forms ${HEAT2D_TEST_DIR}/tutorial)

	# 4, 2 and 1 images per iteration with HEAT2D_IMAGES=process, server and global
	add_test(NAME heat2d_images.forms
	         COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_heat2d_images.py forms ${HEAT2D_TEST_ARGS}
	         WORKING_DIRECTORY ${HEAT2D_TEST_DIR}/forms)
	set_tests_properties(heat2d_images.forms PROPERTIES ENVIRONMENT "${HEAT2D_TEST_ENV}" TIMEOUT 300)

	# Same images as the original example, step 02_pycall of the PDI tutorial (PDI pycall plugin).
	# Needs the PDI pycall plugin (DAMARIS_EXAMPLE_PYCALL_PLUGIN_DIR) and the tutorial sources:
	# DAMARIS_EXAMPLE_TUTORIAL_DIR, by default the `tutorial' submodule of the PDI repository if it
	# contains 02_pycall, otherwise pdidev/tutorial is downloaded at the commit below.
	option(DAMARIS_EXAMPLE_TEST_TUTORIAL "Compare the heat2d_images images with the PDI tutorial (02_pycall)" OFF)
	if(DAMARIS_EXAMPLE_TEST_TUTORIAL)
		find_path(DAMARIS_EXAMPLE_PYCALL_PLUGIN_DIR libpdi_pycall_plugin.so
		          HINTS ENV PDI_PLUGIN_PATH PATH_SUFFIXES pdi
		          DOC "Directory of the PDI pycall plugin (libpdi_pycall_plugin.so)" REQUIRED)
		set(PDI_REPO_TUTORIAL_DIR "${CMAKE_CURRENT_SOURCE_DIR}/../../../../tutorial")
		if(EXISTS "${PDI_REPO_TUTORIAL_DIR}/02_pycall/main.c")
			set(DAMARIS_EXAMPLE_TUTORIAL_DIR_DEFAULT "${PDI_REPO_TUTORIAL_DIR}")
		else()
			set(DAMARIS_EXAMPLE_TUTORIAL_DIR_DEFAULT "")
		endif()
		set(DAMARIS_EXAMPLE_TUTORIAL_DIR "${DAMARIS_EXAMPLE_TUTORIAL_DIR_DEFAULT}" CACHE PATH
		    "PDI tutorial sources containing 02_pycall (downloaded if empty)")
		if(NOT DAMARIS_EXAMPLE_TUTORIAL_DIR)
			include(FetchContent)
			# branch `numpex' of pdidev/tutorial, the first one with the matplotlib images (2025-09)
			FetchContent_Declare(pdi_tutorial
			                     GIT_REPOSITORY https://github.com/pdidev/tutorial.git
			                     GIT_TAG d72f8902523c61fa8930dd98e4b18c530381f8e2
			                     SOURCE_SUBDIR do-not-build)   # sources only, nothing to build
			FetchContent_MakeAvailable(pdi_tutorial)
			set(DAMARIS_EXAMPLE_TUTORIAL_DIR "${pdi_tutorial_SOURCE_DIR}")
		endif()
		if(NOT EXISTS "${DAMARIS_EXAMPLE_TUTORIAL_DIR}/02_pycall/main.c")
			message(FATAL_ERROR "No 02_pycall/main.c in DAMARIS_EXAMPLE_TUTORIAL_DIR=${DAMARIS_EXAMPLE_TUTORIAL_DIR}")
		endif()

		# The tutorial main.c is an exercise: the solution configuration also needs `pcoord',
		# which main.c does not expose yet; add it.
		file(READ "${DAMARIS_EXAMPLE_TUTORIAL_DIR}/02_pycall/main.c" TUTORIAL_MAIN)
		if(NOT TUTORIAL_MAIN MATCHES "PDI_expose\\(\"pcoord\"")
			string(REPLACE "MPI_Cart_coords(cart_comm, pcoord_1d, 2, pcoord);"
			               "MPI_Cart_coords(cart_comm, pcoord_1d, 2, pcoord);\n  PDI_expose(\"pcoord\", pcoord, PDI_OUT);"
			               TUTORIAL_MAIN "${TUTORIAL_MAIN}")
		endif()
		file(WRITE ${CMAKE_CURRENT_BINARY_DIR}/tutorial_02_pycall.c "${TUTORIAL_MAIN}")
		add_executable(tutorial_02_pycall ${CMAKE_CURRENT_BINARY_DIR}/tutorial_02_pycall.c)
		set_property(TARGET tutorial_02_pycall PROPERTY C_STANDARD 99)
		target_link_libraries(tutorial_02_pycall PDI::PDI_C MPI::MPI_C m)

		add_test(NAME heat2d_images.same_as_tutorial
		         COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test_heat2d_images.py tutorial ${HEAT2D_TEST_ARGS}
		                 --tutorial-dir ${DAMARIS_EXAMPLE_TUTORIAL_DIR}
		                 --tutorial-exe $<TARGET_FILE:tutorial_02_pycall>
		                 --pycall-plugin-dir ${DAMARIS_EXAMPLE_PYCALL_PLUGIN_DIR}
		         WORKING_DIRECTORY ${HEAT2D_TEST_DIR}/tutorial)
		set_tests_properties(heat2d_images.same_as_tutorial PROPERTIES ENVIRONMENT "${HEAT2D_TEST_ENV}" TIMEOUT 300)
	endif()
endif()
