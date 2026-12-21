# Python script run by the Damaris server core for test_damaris_pyscript_nd.yml (PyScriptND.* tests).
#
# For each iteration, it checks every cell of the 2D (`field2d') and 3D (`field3d') blocks against
# the values written by test_write_pyscript_nd.c:
#   value of a cell = 1000 * client rank + 100 * iteration + index of the cell in the local block
# and writes `pyscript_nd_It<iteration>.txt', one line per dataset:
#   <dataset> <number of blocks> <view_ok> <data_ok>
# - view_ok: the NumPy arrays given by Damaris are right as they are (correct strides);
# - data_ok: the data is right once the array is viewed with C-order strides, i.e. the plugin and
#   Damaris transmitted the right bytes, whatever the strides of the NumPy view.
#
# N.B. Damaris runs this file with separate globals and locals: everything is inside main().


def main(DD):
    import numpy as np

    def c_ordered(block):
        """The same memory as `block', viewed with C-order strides."""
        strides = [block.itemsize] * block.ndim
        for dim in range(block.ndim - 2, -1, -1):
            strides[dim] = strides[dim + 1] * block.shape[dim + 1]
        return np.lib.stride_tricks.as_strided(block, shape=block.shape, strides=strides, writeable=False)

    iter_dict = DD['iteration_data']
    iteration = iter_dict['iteration']
    lines = []
    for name in ('field2d', 'field3d'):
        variable = iter_dict[name]
        view_ok = True
        data_ok = True
        for _, key, position in variable['sort_list']:
            block = variable['numpy_data'][key]
            rank = int(position[0]) // block.shape[0]   # blocks are split along the first dimension
            expected = (1000 * rank + 100 * iteration + np.arange(block.size)).reshape(block.shape)
            view_ok = view_ok and np.array_equal(block, expected)
            data_ok = data_ok and np.array_equal(c_ordered(block), expected)
        lines.append('{} {} {} {}\n'.format(name, len(variable['sort_list']), int(view_ok), int(data_ok)))
    with open('pyscript_nd_It' + str(iteration) + '.txt', 'w') as result:
        result.writelines(lines)


if __name__ == '__main__':
    main(DamarisData)
