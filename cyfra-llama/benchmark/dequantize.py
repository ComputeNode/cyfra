#!/usr/bin/env python3
"""Writes reference values for quantised tensors of a GGUF file, dequantised with gguf-py.

usage: dequantize.py <model.gguf> <out-dir> [tensors-per-type] [max-weights]

For every quantised tensor type in the file, the first and last tensors of that type are written as little-endian float32 (`<n>.f32`, at most
max-weights values from the start of the tensor) and listed in `tensors.txt`. WeightFormatTest compares them with the engine's own decoding.
"""
import os
import sys

import numpy as np
from gguf import GGUFReader
from gguf.quants import dequantize

model, out = sys.argv[1], sys.argv[2]
per_type = int(sys.argv[3]) if len(sys.argv) > 3 else 2
limit = int(sys.argv[4]) if len(sys.argv) > 4 else 8 * 1024 * 1024
os.makedirs(out, exist_ok=True)

by_type = {}
for tensor in GGUFReader(model).tensors:
    if tensor.tensor_type.name in ("F32", "F16", "BF16"):
        continue
    by_type.setdefault(tensor.tensor_type.name, []).append(tensor)

names = []
for kind, tensors in sorted(by_type.items()):
    chosen = tensors[: (per_type + 1) // 2] + tensors[len(tensors) - per_type // 2 :] if len(tensors) > per_type else tensors
    for tensor in chosen:
        values = dequantize(tensor.data, tensor.tensor_type).astype("<f4").reshape(-1)[:limit]
        values.tofile(os.path.join(out, f"{len(names)}.f32"))
        names.append(tensor.name)
        print(f"{kind:6} {tensor.name:32} {values.size} values")
with open(os.path.join(out, "tensors.txt"), "w") as f:
    f.write("\n".join(names) + "\n")
