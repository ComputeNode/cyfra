"""llama.cpp side of the comparison with the Cyfra graph engine.

    python reference.py <model.gguf> <prompt | @file> <tokens> <out-prefix> [--ctx N] [--gpu]

Without --gpu the model runs on the CPU and the result is the correctness baseline: <out-prefix>.json (prompt tokens, greedy
continuation) and <out-prefix>.logits.f32 (logits after the prompt). With --gpu every layer is offloaded to llama.cpp's GPU
backend (Vulkan, if llama-cpp-python was built with -DGGML_VULKAN=on), nothing is written, and the continuation is checked
against the baseline.
"""
import argparse, json, os, time
import numpy as np
import llama_cpp
from llama_cpp import Llama

parser = argparse.ArgumentParser()
parser.add_argument("model"); parser.add_argument("prompt"); parser.add_argument("tokens", type=int); parser.add_argument("out")
parser.add_argument("--ctx", type=int, default=256)
parser.add_argument("--gpu", action="store_true")
parser.add_argument("--threads", type=int, default=os.cpu_count() or 4)
args = parser.parse_args()

prompt = open(args.prompt[1:]).read() if args.prompt.startswith("@") else args.prompt
llm = Llama(model_path=args.model, n_ctx=args.ctx, n_batch=args.ctx, n_gpu_layers=-1 if args.gpu else 0, n_threads=args.threads, verbose=False)
tokens = llm.tokenize(prompt.encode(), add_bos=True)


def last_logits():
    return np.ctypeslib.as_array(llama_cpp.llama_get_logits(llm.ctx), shape=(llm.n_vocab(),)).copy()


def run():
    llm.reset()
    start = time.time()
    llm.eval(tokens)
    after_prompt = last_logits()
    prefill = time.time() - start
    generated, logits = [], after_prompt
    start = time.time()
    for i in range(args.tokens):
        generated.append(int(np.argmax(logits)))
        if i < args.tokens - 1:
            llm.eval([generated[-1]])
            logits = last_logits()
    return after_prompt, generated, prefill, (args.tokens - 1) / (time.time() - start)


run()  # warm-up: backend initialisation and, on a GPU, shader compilation
after_prompt, generated, prefill, decode = run()
result = {"backend": "llama.cpp gpu" if args.gpu else "llama.cpp cpu", "prompt_length": len(tokens),
          "prefill_ms": round(prefill * 1000), "decode_tok_s": round(decode, 2)}
if args.gpu:
    baseline = json.load(open(args.out + ".json"))
    result["matches_cpu"] = sum(1 for a, b in zip(generated, baseline["greedy"]) if a == b)
    result["of"] = len(baseline["greedy"])
else:
    after_prompt.astype(np.float32).tofile(args.out + ".logits.f32")
    json.dump({"prompt_tokens": tokens, "greedy": generated, "text": llm.detokenize(generated).decode(errors="replace")}, open(args.out + ".json", "w"))
print("RESULT " + json.dumps(result))
