#!/usr/bin/env bash
# Runs one model through llama.cpp (CPU and GPU backend) and through the Cyfra graph engine, on the same prompt, and prints
# correctness and throughput side by side. Meant for a machine with a Vulkan GPU.
#
#   cyfra-llama/benchmark/run.sh <model.gguf> [--gemma3] [--quantized] [--tokens N] [--prompt TEXT | --prompt @file] [--ctx N]
#
# --gemma3 first exports the Gemma 3 package (graph plus shipped kernels) and runs the engine from those files.
# --quantized is for files with quantised weights (Q4_0, Q4_1, Q8_0, Q4_K, Q5_K, Q6_K). llama.cpp's CPU backend quantises activations
#   when it multiplies by such weights, so the correctness baseline is computed from a copy of the file dequantised to float32
#   (needs the gguf Python package and disk space for that copy). The GPU backend and the engine run the file as given.
#
# Requirements: sbt, a JDK, and a Python with numpy and llama-cpp-python built with the Vulkan backend:
#   CMAKE_ARGS="-DGGML_VULKAN=on" pip install --no-cache-dir --no-binary llama-cpp-python llama-cpp-python numpy
# Use PYTHON=/path/to/python to pick the interpreter.
set -euo pipefail

MODEL=${1:?usage: run.sh <model.gguf> [--gemma3] [--quantized] [--tokens N] [--prompt TEXT] [--ctx N]}; shift
TOKENS=32; PROMPT="The capital of France is"; CTX=128; GEMMA3=0; QUANTIZED=0
while [ $# -gt 0 ]; do
  case $1 in
    --gemma3) GEMMA3=1; shift ;;
    --quantized) QUANTIZED=1; shift ;;
    --tokens) TOKENS=$2; shift 2 ;;
    --prompt) PROMPT=$2; shift 2 ;;
    --ctx) CTX=$2; shift 2 ;;
    *) echo "unknown option $1" >&2; exit 2 ;;
  esac
done

HERE=$(cd "$(dirname "$0")" && pwd)
ROOT=$(cd "$HERE/../.." && pwd)
PYTHON=${PYTHON:-python3}
WORK=$(mktemp -d)
OUT=$WORK/reference
MODEL=$(realpath "$MODEL")

BASELINE=$MODEL
if [ "$QUANTIZED" = 1 ]; then
  BASELINE=$WORK/exact-f32.gguf
  "$PYTHON" "$HERE/to_f32.py" "$MODEL" "$BASELINE"
fi
"$PYTHON" "$HERE/reference.py" "$BASELINE" "$PROMPT" "$TOKENS" "$OUT" --ctx "$CTX" | grep '^RESULT' | tee "$WORK/cpu.txt"
"$PYTHON" "$HERE/reference.py" "$MODEL" "$PROMPT" "$TOKENS" "$OUT" --ctx "$CTX" --gpu | grep '^RESULT' | tee "$WORK/gpu.txt" || echo "llama.cpp GPU run failed"

cd "$ROOT"
if [ "$GEMMA3" = 1 ]; then
  sbt -batch "project llama" "runMain io.computenode.cyfra.llama.graph.models.ExportGemma3 $MODEL $WORK/package" > "$WORK/export.log" 2>&1 || { cat "$WORK/export.log"; exit 1; }
  export LLAMA_PACKAGE=$WORK/package
fi
export LLAMA_MODEL_PATH=$MODEL LLAMA_REF_JSON=$OUT.json LLAMA_MAX_SEQ_LEN=$CTX
sbt -batch -J-Xmx8g "project llama" "testOnly *GraphReferenceTest" > "$WORK/engine.log" 2>&1 || true
echo "--- Cyfra graph engine"
grep -E "^(graph '|prefill|logits after|matching prefix|decode)" "$WORK/engine.log" || { tail -40 "$WORK/engine.log"; exit 1; }
echo "full logs: $WORK"
