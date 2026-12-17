package io.computenode.cyfra.llama.graph.models

import io.computenode.cyfra.llama.graph.ModelGraph
import io.computenode.cyfra.llama.graph.ModelGraph.RopePairing.Halves

/** Qwen3. Differs from Llama in three places: queries and keys are RMS-normalised per head before RoPE, RoPE pairs element `i` with
  * `i + headSize / 2`, and the head size is independent of the hidden size.
  */
object Qwen3:
  def graph(h: Hyper): ModelGraph =
    val g = ModelGraph.Builder("qwen3", h.vocab)
    var x = g.embedding("token_embd.weight", h.dim)
    for layer <- 0 until h.layers do
      val p = s"blk.$layer"
      val n = g.rmsNorm(x, s"$p.attn_norm.weight", h.eps)
      val qRaw = g.linear(n, s"$p.attn_q.weight", h.heads * h.headSize)
      val kRaw = g.linear(n, s"$p.attn_k.weight", h.kvHeads * h.headSize)
      val q = g.rope(g.rmsNorm(qRaw, s"$p.attn_q_norm.weight", h.eps, groupSize = h.headSize), h.heads, h.theta, Halves)
      val k = g.rope(g.rmsNorm(kRaw, s"$p.attn_k_norm.weight", h.eps, groupSize = h.headSize), h.kvHeads, h.theta, Halves)
      val v = g.linear(n, s"$p.attn_v.weight", h.kvHeads * h.headSize)
      x = g.add(x, g.linear(g.attention(q, k, v, h.heads, h.kvHeads), s"$p.attn_output.weight", h.dim))
      val m = g.rmsNorm(x, s"$p.ffn_norm.weight", h.eps)
      val hidden = g.gated(g.linear(m, s"$p.ffn_gate.weight", h.ffn), g.linear(m, s"$p.ffn_up.weight", h.ffn))
      x = g.add(x, g.linear(hidden, s"$p.ffn_down.weight", h.dim))
    g.logits(g.rmsNorm(x, "output_norm.weight", h.eps), h.outputWeight)
    g.result
