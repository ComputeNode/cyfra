package io.computenode.cyfra.llama.graph.models

import io.computenode.cyfra.llama.graph.ModelGraph

/** Llama 2 / Llama 3 / SmolLM2: pre-norm blocks, grouped-query attention with RoPE, SwiGLU feed-forward. */
object Llama:
  def graph(h: Hyper): ModelGraph =
    val g = ModelGraph.Builder("llama", h.vocab)
    var x = g.embedding("token_embd.weight", h.dim)
    for layer <- 0 until h.layers do
      val p = s"blk.$layer"
      val n = g.rmsNorm(x, s"$p.attn_norm.weight", h.eps)
      val q = g.rope(g.linear(n, s"$p.attn_q.weight", h.heads * h.headSize), h.heads, h.theta)
      val k = g.rope(g.linear(n, s"$p.attn_k.weight", h.kvHeads * h.headSize), h.kvHeads, h.theta)
      val v = g.linear(n, s"$p.attn_v.weight", h.kvHeads * h.headSize)
      x = g.add(x, g.linear(g.attention(q, k, v, h.heads, h.kvHeads), s"$p.attn_output.weight", h.dim))
      val m = g.rmsNorm(x, s"$p.ffn_norm.weight", h.eps)
      val hidden = g.gated(g.linear(m, s"$p.ffn_gate.weight", h.ffn), g.linear(m, s"$p.ffn_up.weight", h.ffn))
      x = g.add(x, g.linear(hidden, s"$p.ffn_down.weight", h.dim))
    g.logits(g.rmsNorm(x, "output_norm.weight", h.eps), h.outputWeight)
    g.result
