/*******************************************************************************
 * Copyright (C) 2026 Commissariat a l'energie atomique et aux energies alternatives (CEA)
 * Copyright (C) 2026 Institut National de Recherche en Sciences et Technologies du Numérique (INRIA)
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

/*
 * PyScriptND.*: 2D and 3D datasets passed to a Damaris pyscript, checked cell by cell
 * (test_write_pyscript_nd.c, test_damaris_pyscript_nd.yml, test_pyscript_nd.py).
 */

#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>

#include <pdi/testing.h>

// Must match test_write_pyscript_nd.c
constexpr int NB_ITER = 3;
constexpr int NB_CLIENTS = 2;

/// One line of pyscript_nd_It<it>.txt
struct Nd_result {
	std::string name;
	int nb_blocks = -1;
	int view_ok = -1;
	int data_ok = -1;
};

class PyScriptND: public ::PDI::PdiTest
{
protected:
	/// Runs test_write_pyscript_nd with 2 clients and 1 Damaris server core, returns the exit status.
	static int run_writer()
	{
		std::filesystem::create_directory("log");
		return std::system("mpirun -np 3 ../test_write_pyscript_nd ../test_damaris_pyscript_nd.yml > writer.log 2>&1");
	}

	/// The results written by test_pyscript_nd.py for iteration `it', one per dataset
	static std::vector<Nd_result> read_results(int it)
	{
		std::vector<Nd_result> results;
		std::ifstream file("pyscript_nd_It" + std::to_string(it) + ".txt");
		Nd_result result;
		while (file >> result.name >> result.nb_blocks >> result.view_ok >> result.data_ok) {
			results.push_back(result);
		}
		return results;
	}
};

/// The plugin and Damaris transmit the right values for every cell of 2D and 3D blocks
/// (checked with C-order strides, i.e. independently of the NumPy view built by Damaris)
TEST_F(PyScriptND, CellValues)
{
	ASSERT_EQ(run_writer(), 0) << "Error in the writing step, see writer.log";
	for (int it = 0; it < NB_ITER; ++it) {
		std::vector<Nd_result> results = read_results(it);
		ASSERT_EQ(results.size(), 2) << "The pyscript did not run at iteration " << it;
		for (const Nd_result& result: results) {
			EXPECT_EQ(result.nb_blocks, NB_CLIENTS) << result.name << " at iteration " << it;
			EXPECT_EQ(result.data_ok, 1) << "wrong values in " << result.name << " at iteration " << it;
		}
	}
}

/// The NumPy arrays given by Damaris can be used as they are (correct strides).
///
/// Damaris currently builds them with wrong strides for 2 dimensions and more
/// (PyAction::ReturnNpNdarrayTyped()): until it is fixed, this test checks that the bug is still
/// there. Once Damaris is fixed, it fails: then configure with -DDAMARIS_PLUGIN_NUMPY_STRIDES_FIXED=ON.
TEST_F(PyScriptND, NumpyStrides)
{
	ASSERT_EQ(run_writer(), 0) << "Error in the writing step, see writer.log";
#ifdef DAMARIS_NUMPY_STRIDES_FIXED
	const int expected_view_ok = 1;
	const char* message = "the NumPy view given by Damaris has wrong strides";
#else
	const int expected_view_ok = 0;
	const char* message = "the NumPy view given by Damaris is now right: Damaris seems fixed, "
	                      "configure with -DDAMARIS_PLUGIN_NUMPY_STRIDES_FIXED=ON";
#endif
	for (int it = 0; it < NB_ITER; ++it) {
		std::vector<Nd_result> results = read_results(it);
		ASSERT_EQ(results.size(), 2) << "The pyscript did not run at iteration " << it;
		for (const Nd_result& result: results) {
			EXPECT_EQ(result.view_ok, expected_view_ok) << message << " (" << result.name << ", iteration " << it << ")";
		}
	}
}
