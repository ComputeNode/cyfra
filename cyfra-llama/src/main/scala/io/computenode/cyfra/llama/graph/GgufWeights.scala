package io.computenode.cyfra.llama.graph

import io.computenode.cyfra.llama.gguf.GGUFReader.{GGUFFile, QuantType, TensorInfo}

import java.nio.{ByteBuffer, ByteOrder}

/** Serves the tensors of a GGUF file. F16, BF16 and F32 tensors are bound as half floats; quantised matrices are bound as stored and decoded by the
  * kernels that read them.
  */
final class GgufWeights(gguf: GGUFFile) extends WeightSource:
  private def info(tensor: String): TensorInfo = gguf.getTensor(tensor).getOrElse(throw IllegalArgumentException(s"no tensor '$tensor'"))

  def elements(tensor: String): Option[Long] = gguf.getTensor(tensor).map(_.numElements)

  override def format(tensor: String): WeightFormat[?] =
    val quantType = info(tensor).quantType
    WeightFormat.of(quantType).getOrElse(throw IllegalArgumentException(s"tensor '$tensor' is $quantType, which is not supported"))

  override def matrix(tensor: String): ByteBuffer = format(tensor) match
    case WeightFormat.F16            => halfFloats(tensor)
    case packed: WeightFormat.Packed =>
      val tensorInfo = info(tensor)
      packed.pack(gguf.readTensorToBuffer(tensorInfo), tensorInfo.numElements)

  def halfFloats(tensor: String): ByteBuffer =
    val tensorInfo = info(tensor)
    def fromFloats(count: Int)(next: => Float): ByteBuffer =
      val out = ByteBuffer.allocateDirect(count * 2).order(ByteOrder.nativeOrder())
      var i = 0
      while i < count do
        out.putShort(java.lang.Float.floatToFloat16(next))
        i += 1
      out.rewind()
      out
    val raw = gguf.readTensorToBuffer(tensorInfo)
    tensorInfo.quantType match
      case QuantType.F16 => raw.order(ByteOrder.nativeOrder())
      case QuantType.F32 =>
        val floats = raw.order(ByteOrder.LITTLE_ENDIAN).asFloatBuffer()
        fromFloats(floats.remaining())(floats.get())
      case QuantType.BF16 =>
        // bfloat16 is the upper half of a single-precision float
        val shorts = raw.order(ByteOrder.LITTLE_ENDIAN).asShortBuffer()
        fromFloats(shorts.remaining())(java.lang.Float.intBitsToFloat((shorts.get() & 0xffff) << 16))
      case _ =>
        // a quantised tensor asked for as plain values, by an op that has no kernel for its format
        format(tensor) match
          case packed: WeightFormat.Packed =>
            val values = packed.dequantize(packed.pack(raw, tensorInfo.numElements), tensorInfo.numElements.toInt)
            var i = -1
            fromFloats(values.length) { i += 1; values(i) }
          case WeightFormat.F16 => throw IllegalStateException(s"tensor '$tensor'")
