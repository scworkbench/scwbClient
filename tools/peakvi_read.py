"""Check the two synthetic embeddings through the public PyBench reader."""
import sys
import numpy as np
from pybench import open_bundle, close_bundle
from pybench.getters import space

path, reference_id, query_id, expected = sys.argv[1:]
bundle = open_bundle(path, access_mode="read_only")
try:
    target = np.fromfile(expected, dtype="<f8").reshape(100, 5)
    for name, prefix, values in ((reference_id, "r", target[:80]), (query_id, "q", target[80:])):
        z, ids, dims = space(bundle, name)
        assert ids == [prefix + str(i + 1) for i in range(len(values))]
        assert dims == [1, 2, 3, 4, 5]
        np.testing.assert_array_equal(z, values)
        print("PASS PyBench", name, z.shape, "all cells and coordinates exactly match R")
finally:
    close_bundle(bundle)
