package io.computenode.cyfra.llama.graph.models

import io.computenode.cyfra.llama.gguf.GGUFReader.GGUFFile

/** Hyper-parameters read from GGUF metadata, shared by the model definitions in this package. */
final case class Hyper(
  dim: Int,
  ffn: Int,
  heads: Int,
  kvHeads: Int,
  headSize: Int,
  layers: Int,
  vocab: Int,
  eps: Float,
  theta: Float,
  tiedOutput: Boolean,
  window: Int = 0,
):
  def outputWeight: String = if tiedOutput then "token_embd.weight" else "output.weight"

object Hyper:
  def read(gguf: GGUFFile): Hyper =
    val arch = gguf.getString("general.architecture").getOrElse(throw IllegalArgumentException("general.architecture is missing"))
    def int(key: String): Int = gguf.getInt(s"$arch.$key").getOrElse(throw IllegalArgumentException(s"$arch.$key is missing"))
    val dim = int("embedding_length")
    val heads = int("attention.head_count")
    val embedding = gguf.getTensor("token_embd.weight").getOrElse(throw IllegalArgumentException("token_embd.weight is missing"))
    Hyper(
      dim = dim,
      ffn = int("feed_forward_length"),
      heads = heads,
      kvHeads = gguf.getInt(s"$arch.attention.head_count_kv").getOrElse(heads),
      headSize = gguf.getInt(s"$arch.attention.key_length").getOrElse(dim / heads),
      layers = int("block_count"),
      vocab = (embedding.numElements / dim).toInt,
      eps = gguf.getFloat(s"$arch.attention.layer_norm_rms_epsilon").getOrElse(1e-5f),
      theta = gguf.getFloat(s"$arch.rope.freq_base").getOrElse(10000.0f),
      tiedOutput = gguf.getTensor("output.weight").isEmpty,
      window = gguf.getInt(s"$arch.attention.sliding_window").getOrElse(0),
    )
