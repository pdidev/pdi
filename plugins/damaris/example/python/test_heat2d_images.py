#!/usr/bin/env python3
"""
Tests of the heat2d_images example (run by ctest, see CMakeLists.txt).

  forms     Runs the example with each image form and checks the number of images:
            4 (process), 2 (server) and 1 (global) per iteration with 4 simulation processes and
            2 Damaris servers, over the 11 iterations (0 to 10). Also checks that the run ends
            normally and that the Python script raised no error (Damaris does not stop on one).

  tutorial  Runs the original example, step 02_pycall of the PDI tutorial (pdidev/tutorial),
            where the PDI pycall plugin draws the images on the simulation processes, then the
            Damaris example, and compares the images pixel by pixel. Both must be identical.

Each test runs in its own directory under the current working directory.
"""
import argparse
import glob
import os
import shutil
import subprocess
import sys

NB_ITER = 11          # iterations 0 to 10, see heat2d_images.c
NB_PROCESSES = 4      # simulation processes (parallelism 2 x 2 in heat2d_images.yml)
NB_SERVERS = 2        # Damaris server cores (dedicated: core: 2)
PYTHON_ERROR = 'Error Running Python Script'   # printed by Damaris when the script fails


def run(command, cwd, env=None):
    """Runs `command` in `cwd`, returns (exit code, output)."""
    print('running in', cwd, ':', ' '.join(command), flush=True)
    result = subprocess.run(command, cwd=cwd, env=env, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                            universal_newlines=True)
    with open(os.path.join(cwd, 'run.log'), 'w') as log:
        log.write(result.stdout)
    return result.returncode, result.stdout


def fresh_dir(path, files=()):
    """Creates an empty directory `path` (with a `log` subdirectory for Damaris), copies `files` into it."""
    shutil.rmtree(path, ignore_errors=True)
    os.makedirs(os.path.join(path, 'log'))
    for f in files:
        shutil.copy(f, path)
    return path


def run_damaris(args, path, forms):
    """Runs the Damaris example in `path` with the image forms `forms`, returns the number of errors."""
    fresh_dir(path, [args.yml, args.script])
    env = dict(os.environ, HEAT2D_IMAGES=forms)
    code, output = run(args.mpiexec + ['-np', str(NB_PROCESSES + NB_SERVERS), args.exe,
                                       os.path.basename(args.yml)], path, env)
    errors = 0
    if code != 0:
        print('FAIL: the Damaris example exited with', code)
        errors += 1
    if PYTHON_ERROR in output:
        print('FAIL: the Python script raised an error, see', os.path.join(path, 'run.log'))
        errors += 1
    return errors


def check_count(path, pattern, expected):
    count = len(glob.glob(os.path.join(path, pattern)))
    if count != expected:
        print('FAIL: {} images {} in {}, expected {}'.format(count, pattern, path, expected))
        return 1
    print('ok: {} images {}'.format(count, pattern))
    return 0


def test_forms(args):
    errors = 0
    expected = {
        'process': ('output_r*x*_iter*.png', NB_PROCESSES),
        'server': ('output_server*_iter*.png', NB_SERVERS),
        'global': ('output_global_domain_iter*.png', 1),
    }
    for form, (pattern, per_iteration) in expected.items():
        path = os.path.abspath('form_' + form)
        errors += run_damaris(args, path, form)
        errors += check_count(path, pattern, per_iteration * NB_ITER)
        # and only these images
        errors += check_count(path, 'output_*.png', per_iteration * NB_ITER)
    return errors


def tutorial_config(solution_config):
    """The pycall configuration of the tutorial solution, with the global image turned on.

    The tutorial solution draws the per-process images in its `exec' block, then calls
    myplot.plot_local_image() and leaves myplot.plot_global_image() commented out. Here the
    per-process drawing is kept as it is, and plot_global_image() replaces the rest, followed by
    plt.close('all') as plot_global_image() leaves its figure open (the next image of rank 0 would
    otherwise be drawn on it).
    """
    with open(solution_config) as f:
        config = f.read()
    marker = '            # import function from a user python file'
    if marker not in config:
        sys.exit('unexpected tutorial configuration: {} not found in {}'.format(marker.strip(), solution_config))
    config = config[:config.index(marker)] + (
        "            import sys\n"
        "            sys.path.append('.')\n"
        "            from myplot import plot_global_image\n"
        "            plot_global_image(source_field, py_pcoord, iter_id)\n"
        "            plt.close('all')\n")
    # no display: draw to files only
    return config.replace("            import matplotlib.pyplot as plt\n",
                          "            import matplotlib\n"
                          "            matplotlib.use('Agg')\n"
                          "            import matplotlib.pyplot as plt\n", 1)


def compare_images(ref_dir, new_dir):
    import matplotlib.image as mpimg
    import numpy as np
    references = sorted(glob.glob(os.path.join(ref_dir, 'output_*.png')))
    if not references:
        print('FAIL: no image produced by the tutorial in', ref_dir)
        return 1
    errors = 0
    for ref in references:
        name = os.path.basename(ref)
        new = os.path.join(new_dir, name)
        if not os.path.exists(new):
            print('FAIL: missing', name)
            errors += 1
            continue
        a, b = mpimg.imread(ref), mpimg.imread(new)
        if a.shape != b.shape or not np.array_equal(a, b):
            print('FAIL: different', name)
            errors += 1
    print('{} images compared, {} different or missing'.format(len(references), errors))
    return errors


def test_tutorial(args):
    errors = 0
    tutorial_dir = os.path.join(args.tutorial_dir, '02_pycall')

    # 1. the original: PDI pycall on the 4 simulation processes. Depending on the tutorial version,
    #    main.c reads `config.yml' or `../config.yml': both are written.
    path = fresh_dir(os.path.abspath('tutorial'), [os.path.join(tutorial_dir, 'solution', 'myplot.py')])
    config = tutorial_config(os.path.join(tutorial_dir, 'solution', 'config.yml'))
    for config_path in (os.path.join(path, 'config.yml'), os.path.abspath('config.yml')):
        with open(config_path, 'w') as f:
            f.write(config)
    env = dict(os.environ, PDI_PLUGIN_PATH=args.pycall_plugin_dir)
    code, _ = run(args.mpiexec + ['-np', str(NB_PROCESSES), args.tutorial_exe], path, env)
    if code != 0:
        print('FAIL: the tutorial example exited with', code)
        errors += 1

    # 2. the Damaris version, with the same images (default forms: process,global)
    damaris_path = os.path.abspath('damaris')
    errors += run_damaris(args, damaris_path, 'process,global')

    # 3. same images
    errors += compare_images(path, damaris_path)
    return errors


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('test', choices=['forms', 'tutorial'])
    parser.add_argument('--mpiexec', required=True, help='MPI launcher, with its options (one string)')
    parser.add_argument('--exe', required=True, help='heat2d_images executable')
    parser.add_argument('--yml', required=True, help='heat2d_images.yml')
    parser.add_argument('--script', required=True, help='heat2d_images.py')
    parser.add_argument('--tutorial-dir', help='PDI tutorial sources (containing 02_pycall)')
    parser.add_argument('--tutorial-exe', help='the 02_pycall simulation, built from the tutorial')
    parser.add_argument('--pycall-plugin-dir', help='directory of the PDI pycall plugin')
    args = parser.parse_args()
    args.mpiexec = args.mpiexec.split()

    errors = test_forms(args) if args.test == 'forms' else test_tutorial(args)
    print('PASS' if errors == 0 else 'FAIL ({} errors)'.format(errors))
    return 0 if errors == 0 else 1


if __name__ == '__main__':
    sys.exit(main())
