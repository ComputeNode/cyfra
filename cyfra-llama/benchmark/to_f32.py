#!/usr/bin/env python3
"""Rewrites a GGUF file with every quantised tensor dequantised to float32 (gguf-py).

usage: to_f32.py <in.gguf> <out.gguf>

llama.cpp's CPU backend quantises activations to 8 bits when it multiplies by quantised weights, so its output on a quantised file is not the exact
result for those weights. Run on the file written here, it computes with the same weight values in float arithmetic, which is the reference the
engine's quantised kernels are compared with.
"""
import sys

import numpy as np
import gguf
from gguf.quants import dequantize

source, target = sys.argv[1], sys.argv[2]
reader = gguf.GGUFReader(source)
arch = reader.get_field(gguf.Keys.General.ARCHITECTURE).contents()
writer = gguf.GGUFWriter(target, arch=arch)
for field in reader.fields.values():
    if field.name == gguf.Keys.General.ARCHITECTURE or field.name.startswith("GGUF."):
        continue
    kind = field.types[0]
    sub = field.types[-1] if kind == gguf.GGUFValueType.ARRAY else None
    value = 0 if field.name == gguf.Keys.General.FILE_TYPE else field.contents()
    writer.add_key_value(field.name, value, kind, sub_type=sub)
for tensor in reader.tensors:
    plain = tensor.tensor_type.name in ("F32", "F16", "BF16")
    data = tensor.data if plain else dequantize(tensor.data, tensor.tensor_type)
    writer.add_tensor(tensor.name, np.ascontiguousarray(data, dtype=np.float32) if not plain else data, raw_dtype=tensor.tensor_type if plain else None)
writer.write_header_to_file()
writer.write_kv_data_to_file()
writer.write_tensors_to_file()
writer.close()
