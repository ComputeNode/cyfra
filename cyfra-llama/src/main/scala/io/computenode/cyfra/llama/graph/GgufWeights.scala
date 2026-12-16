package io.computenode.cyfra.llama.graph

import io.computenode.cyfra.llama.gguf.GGUFReader.{GGUFFile, QuantType}

import java.nio.{ByteBuffer, ByteOrder}

/** Serves F16, BF16 and F32 tensors of a GGUF file as half floats. */
final class GgufWeights(gguf: GGUFFile) extends WeightSource:
  def elements(tensor: String): Option[Long] = gguf.getTensor(tensor).map(_.numElements)

  def halfFloats(tensor: String): ByteBuffer =
    val info = gguf.getTensor(tensor).getOrElse(throw IllegalArgumentException(s"no tensor '$tensor'"))
    val raw = gguf.readTensorToBuffer(info)
    info.quantType match
      case QuantType.F16 => raw.order(ByteOrder.nativeOrder())
      case QuantType.F32 =>
        val floats = raw.order(ByteOrder.LITTLE_ENDIAN).asFloatBuffer()
        val out = ByteBuffer.allocateDirect(floats.remaining() * 2).order(ByteOrder.nativeOrder())
        while floats.hasRemaining do out.putShort(java.lang.Float.floatToFloat16(floats.get()))
        out.rewind()
        out
      case QuantType.BF16 =>
        // bfloat16 is the upper half of a single-precision float
        val shorts = raw.order(ByteOrder.LITTLE_ENDIAN).asShortBuffer()
        val out = ByteBuffer.allocateDirect(shorts.remaining() * 2).order(ByteOrder.nativeOrder())
        while shorts.hasRemaining do out.putShort(java.lang.Float.floatToFloat16(java.lang.Float.intBitsToFloat((shorts.get() & 0xffff) << 16)))
        out.rewind()
        out
      case other => throw IllegalArgumentException(s"tensor '$tensor' is $other; only F16, BF16 and F32 are supported")
