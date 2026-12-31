"""Test the conversion of numpy scalars and arrays to C++ integer types.

The directory containing the _tNumpyScalar module must be given as argument.
"""

import sys

import numpy as np

sys.path.insert(0, sys.argv[1])
import _tNumpyScalar as mod

FUNCS = [name for name in dir(mod) if name.startswith("to_")]
DTYPES = [np.int16, np.uint16, np.int32, np.uint32, np.int64, np.uint64]

failures = []


def check(func, arg, expected):
    descr = f"{func}({type(arg).__name__} {arg!r})"
    try:
        result = getattr(mod, func)(arg)
    except Exception as exc:
        failures.append(f"{descr}: {type(exc).__name__}")
        return
    if result != expected:
        failures.append(f"{descr}: got {result!r}, expected {expected!r}")


for func in FUNCS:
    check(func, 7, 7)
    for dtype in DTYPES:
        check(func, dtype(7), 7)  # numpy scalar
        check(func, np.array(7, dtype=dtype), 7)  # 0-dim array

# Values which do not fit in 32 bits.
for func in ("to_int64", "to_longlong", "to_ssize"):
    check(func, np.int64(-(2**40)), -(2**40))
for func in ("to_uint64", "to_ulonglong"):
    check(func, np.uint64(2**40), 2**40)

# The elements of an IPosition are ssize_t.
check("sum_iposition", [2, 3, 4], 9)
for dtype in DTYPES:
    check("sum_iposition", np.array([2, 3, 4], dtype=dtype), 9)
    check("sum_iposition", [dtype(2), dtype(3)], 5)
    check("sum_iposition", dtype(5), 5)

for failure in failures:
    print(failure)
if failures:
    sys.exit(1)
print("OK")
