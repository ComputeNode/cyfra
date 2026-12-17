package io.computenode.cyfra.llama.graph

import io.computenode.cyfra.dsl.{*, given}
import io.computenode.cyfra.core.memory.Focus.*
import io.computenode.cyfra.llama.gguf.GGUFReader.QuantType

import java.nio.{ByteBuffer, ByteOrder, IntBuffer}
import scala.annotation.targetName
import scala.language.implicitConversions

/** The vocabulary a block decoder is written in. `I` is a 32-bit integer and `F` a single-precision float.
  *
  * A decoder is written once against this interface and gets two meanings: GPU code ([[WeightFormat.Packed.decode]]) and plain values on the CPU
  * ([[WeightFormat.Packed.dequantize]]). The CPU meaning can be compared with a reference implementation without a GPU.
  */
trait Bits[I, F]:
  def int(value: Int): I
  def float(value: Float): F

  /** The stored 32-bit word at `index`. */
  def word(index: I): I

  /** `yes` where `a < bound`, `no` elsewhere. */
  def below(a: I, bound: Int)(yes: I, no: I): I

  /** The half floats in the low and in the high 16 bits of a word. */
  def halves(word: I): (F, F)

  extension (a: I)
    def +(b: I): I
    def -(b: I): I
    def *(b: I): I
    def <<(bits: I): I

    /** Arithmetic shift. */
    def >>(bits: I): I

    /** Logical shift. */
    def >>>(bits: I): I
    def &(b: I): I
    def |(b: I): I
    def toF: F

  extension (a: F)
    @targetName("timesFloat") def *(b: F): F
    @targetName("negateFloat") def unary_- : F

object Bits:
  /** Consecutive weights `scale * code + offset`. A missing scale is 1, a missing offset is 0. The number of codes is a multiple of 4. */
  final case class Group[F](codes: Vector[F], scale: Option[F], offset: Option[F])

  /** Plain values, reading from packed words. */
  final class Cpu(words: IntBuffer) extends Bits[Int, Float]:
    def int(value: Int): Int = value
    def float(value: Float): Float = value
    def word(index: Int): Int = words.get(index)
    def below(a: Int, bound: Int)(yes: Int, no: Int): Int = if a < bound then yes else no
    def halves(word: Int): (Float, Float) =
      (java.lang.Float.float16ToFloat((word & 0xffff).toShort), java.lang.Float.float16ToFloat((word >>> 16).toShort))
    extension (a: Int)
      def +(b: Int): Int = a + b
      def -(b: Int): Int = a - b
      def *(b: Int): Int = a * b
      def <<(bits: Int): Int = a << bits
      def >>(bits: Int): Int = a >> bits
      def >>>(bits: Int): Int = a >>> bits
      def &(b: Int): Int = a & b
      def |(b: Int): Int = a | b
      def toF: Float = a.toFloat
    extension (a: Float)
      @targetName("timesFloat") def *(b: Float): Float = a * b
      @targetName("negateFloat") def unary_- : Float = -a

  /** GPU code, reading from a bound buffer. */
  final class Gpu(buffer: I32Buf)(using GIO) extends Bits[Int32, Float32]:
    def int(value: Int): Int32 = Int32(value)
    def float(value: Float): Float32 = Float32(value)
    def word(index: Int32): Int32 = GIO.read(buffer.focus(_.at(index)))
    def below(a: Int32, bound: Int)(yes: Int32, no: Int32): Int32 = GIO.branch(a < bound, yes, no)
    def halves(word: Int32): (Float32, Float32) =
      val pair = GIO.eval(unpackHalf2x16(UInt32(word)))
      (pair.x, pair.y)
    extension (a: Int32)
      def +(b: Int32): Int32 = GIO.eval(a + b)
      def -(b: Int32): Int32 = GIO.eval(a - b)
      def *(b: Int32): Int32 = GIO.eval(a * b)
      def <<(bits: Int32): Int32 = GIO.eval(a << bits)
      def >>(bits: Int32): Int32 = GIO.eval(a >> bits)
      def >>>(bits: Int32): Int32 = GIO.eval(a >>> bits)
      def &(b: Int32): Int32 = GIO.eval(a & b)
      def |(b: Int32): Int32 = GIO.eval(a | b)
      def toF: Float32 = GIO.eval(a.asFloat)
    extension (a: Float32)
      @targetName("timesFloat") def *(b: Float32): Float32 = GIO.eval(a * b)
      @targetName("negateFloat") def unary_- : Float32 = GIO.eval(-a)

/** How a weight matrix is stored. Kernels that read matrices are generic in this: one linear kernel and one embedding kernel serve every format.
  *
  * A format hands out its weights in chunks of [[chunk]] consecutive values, each chunk as groups of the form `scale * code + offset`. Kernels may
  * use that structure: a dot product with a group is `scale * dot(codes, x) + offset * sum(x)`.
  *
  * @tparam W
  *   element type of the buffer the matrix is bound as
  */
sealed trait WeightFormat[W]:
  def name: String
  def value: Value[W]

  /** Weights handed out together. A row must consist of whole chunks. */
  def chunk: Int

  /** A row must consist of a whole number of this many weights. */
  def rowMultiple: Int

  /** Buffer elements that hold `weights` weights. */
  def length(weights: Long): Int

  /** Code that decodes chunk number `chunk` of the matrix. */
  def decode(buffer: GBuffer[RuntimeArray[W]], chunk: Int32)(using GIO): Vector[WeightFormat.Group]

  /** The buffer contents for a tensor as it is stored in a GGUF file. */
  def pack(raw: ByteBuffer, weights: Long): ByteBuffer

  /** CPU meaning of [[decode]] over a buffer made by [[pack]]. */
  def dequantize(packed: ByteBuffer, weights: Int): Array[Float]

object WeightFormat:
  /** Weights `scale * quad + offset`, four at a time. */
  final case class Group(quads: Vector[Vec4[Float32]], scale: Option[Float32], offset: Option[Float32])

  /** Half floats, bound four at a time. Also used for F32 and BF16 tensors, which are converted when loaded. */
  case object F16 extends WeightFormat[Vec4[Float16]]:
    val name = "F16"
    val value: Value[Vec4[Float16]] = summon
    val chunk = 4
    val rowMultiple = 4
    def length(weights: Long): Int = (weights / 4).toInt
    def decode(buffer: GBuffer[RuntimeArray[Vec4[Float16]]], chunk: Int32)(using GIO): Vector[Group] =
      Vector(Group(Vector(GIO.read(buffer.focus(_.at(chunk))).asFloat32), None, None))
    def pack(raw: ByteBuffer, weights: Long): ByteBuffer = raw
    def dequantize(packed: ByteBuffer, weights: Int): Array[Float] =
      val shorts = packed.duplicate().order(ByteOrder.nativeOrder()).asShortBuffer()
      Array.fill(weights)(java.lang.Float.float16ToFloat(shorts.get()))

  /** A block-quantised format: blocks of `blockWeights` weights, each block a sequence of byte fields.
    *
    * In the GPU buffer every field starts at a 32-bit word, so that all positions inside a block are known when the kernel is generated; [[pack]]
    * inserts the padding. `fields` are the byte lengths in file order.
    */
  sealed abstract class Packed(val name: String, val blockWeights: Int, fields: Vector[Int]) extends WeightFormat[Int32]:
    val value: Value[Int32] = summon
    val chunk = 32
    val rowMultiple: Int = blockWeights
    private val fieldWords = fields.map(bytes => (bytes + 3) / 4)

    /** Words per block in the GPU buffer. */
    val blockWords: Int = fieldWords.sum

    /** Bytes per block in the file. */
    val blockBytes: Int = fields.sum

    /** Word at which a field starts inside a block. */
    protected def field(index: Int): Int = fieldWords.take(index).sum

    /** The groups of chunk number `chunk`, in any meaning of [[Bits]]. */
    def groups[I, F](chunk: I)(using Bits[I, F]): Vector[Bits.Group[F]]

    def length(weights: Long): Int = (weights / blockWeights * blockWords).toInt

    def decode(buffer: I32Buf, chunk: Int32)(using GIO): Vector[Group] =
      groups[Int32, Float32](chunk)(using Bits.Gpu(buffer)).map: group =>
        Group(group.codes.grouped(4).map(c => Vec4(c(0), c(1), c(2), c(3))).toVector, group.scale, group.offset)

    def pack(raw: ByteBuffer, weights: Long): ByteBuffer =
      val blocks = (weights / blockWeights).toInt
      require(weights % blockWeights == 0 && raw.remaining() == blocks.toLong * blockBytes, s"$name: $weights weights in ${raw.remaining()} bytes")
      val in = raw.duplicate()
      // words are assembled from bytes in file order, lowest byte first, and written in the order the GPU reads them
      val out = ByteBuffer.allocateDirect(blocks * blockWords * 4).order(ByteOrder.LITTLE_ENDIAN)
      val padded = fields.map(bytes => (bytes, (4 - bytes % 4) % 4))
      var block = 0
      while block < blocks do
        padded.foreach: (bytes, padding) =>
          var i = 0
          while i < bytes do
            out.put(in.get())
            i += 1
          i = 0
          while i < padding do
            out.put(0.toByte)
            i += 1
        block += 1
      out.rewind()
      if ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN then out
      else
        val native = ByteBuffer.allocateDirect(out.capacity()).order(ByteOrder.nativeOrder())
        native.asIntBuffer().put(out.asIntBuffer())
        native

    def dequantize(packed: ByteBuffer, weights: Int): Array[Float] =
      given bits: Bits.Cpu = Bits.Cpu(packed.duplicate().order(ByteOrder.nativeOrder()).asIntBuffer())
      val out = new Array[Float](weights)
      var position = 0
      (0 until weights / chunk).foreach: index =>
        groups[Int, Float](index).foreach: group =>
          group.codes.foreach: code =>
            out(position) = group.scale.fold(code)(_ * code) + group.offset.getOrElse(0.0f)
            position += 1
      out

  // Parts shared by block decoders.

  /** The four 4-bit fields that start `shift` bits into each byte of a word. */
  private def nibbles[I, F](word: I, shift: I)(using bits: Bits[I, F]): Vector[I] =
    Vector.tabulate(4)(byte => (word >>> (bits.int(8 * byte) + shift)) & bits.int(0xf))

  private def nibbles[I, F](word: I, shift: Int)(using bits: Bits[I, F]): Vector[I] =
    Vector.tabulate(4)(byte => (word >>> bits.int(8 * byte + shift)) & bits.int(0xf))

  private def signedBytes[I, F](word: I)(using bits: Bits[I, F]): Vector[I] =
    Vector.tabulate(4)(byte => (word << bits.int(24 - 8 * byte)) >> bits.int(24))

  /** The 6-bit scale and minimum of sub-block `j` of a K block, packed in 12 bytes. */
  private def scaleAndMinimum[I, F](words: Vector[I], j: I)(using bits: Bits[I, F]): (I, I) =
    given Conversion[Int, I] = bits.int(_)
    val shift = (j & 3) << 3
    val a = (words(0) >>> shift) & 0xff
    val b = (words(1) >>> shift) & 0xff
    val c = (words(2) >>> shift) & 0xff
    val scale = bits.below(j, 4)(a & 63, (c & 0xf) | ((a >>> 6) << 4))
    val minimum = bits.below(j, 4)(b & 63, (c >>> 4) | ((b >>> 6) << 4))
    (scale, minimum)

  /** 32 signed bytes with one scale. */
  case object Q8_0 extends Packed("Q8_0", 32, Vector(2, 32)):
    def groups[I, F](chunk: I)(using bits: Bits[I, F]): Vector[Bits.Group[F]] =
      given Conversion[Int, I] = bits.int(_)
      val base = chunk * blockWords
      val (scale, _) = bits.halves(bits.word(base))
      val codes = Vector.tabulate(8)(i => signedBytes(bits.word(base + (1 + i)))).flatten
      Vector(Bits.Group(codes.map(_.toF), Some(scale), None))

  /** 32 four-bit values around 8 with one scale: the low halves of 16 bytes, then the high halves. */
  case object Q4_0 extends Packed("Q4_0", 32, Vector(2, 16)):
    def groups[I, F](chunk: I)(using bits: Bits[I, F]): Vector[Bits.Group[F]] =
      given Conversion[Int, I] = bits.int(_)
      val base = chunk * blockWords
      val (scale, _) = bits.halves(bits.word(base))
      val words = Vector.tabulate(4)(i => bits.word(base + (1 + i)))
      val codes = words.flatMap(nibbles(_, 0)) ++ words.flatMap(nibbles(_, 4))
      Vector(Bits.Group(codes.map(_.toF), Some(scale), Some(scale * bits.float(-8.0f))))

  /** As Q4_0 with a stored offset instead of the fixed centre. */
  case object Q4_1 extends Packed("Q4_1", 32, Vector(4, 16)):
    def groups[I, F](chunk: I)(using bits: Bits[I, F]): Vector[Bits.Group[F]] =
      given Conversion[Int, I] = bits.int(_)
      val base = chunk * blockWords
      val (scale, offset) = bits.halves(bits.word(base))
      val words = Vector.tabulate(4)(i => bits.word(base + (1 + i)))
      val codes = words.flatMap(nibbles(_, 0)) ++ words.flatMap(nibbles(_, 4))
      Vector(Bits.Group(codes.map(_.toF), Some(scale), Some(offset)))

  /** 256 weights in 8 sub-blocks of 32 four-bit values, each with a 6-bit scale and minimum. Fields: scales of the block, sub-block scales, values.
    */
  case object Q4_K extends Packed("Q4_K", 256, Vector(4, 12, 128)):
    def groups[I, F](chunk: I)(using bits: Bits[I, F]): Vector[Bits.Group[F]] =
      given Conversion[Int, I] = bits.int(_)
      val (base, j) = ((chunk >>> 3) * blockWords, chunk & 7)
      val (d, dmin) = bits.halves(bits.word(base))
      val (scale, minimum) = scaleAndMinimum(Vector.tabulate(3)(i => bits.word(base + (field(1) + i))), j)
      // sub-blocks 2p and 2p+1 share 32 bytes: the even one has the low halves
      val first = base + field(2) + ((j >>> 1) << 3)
      val shift = (j & 1) << 2
      val codes = Vector.tabulate(8)(i => nibbles(bits.word(first + i), shift)).flatten
      Vector(Bits.Group(codes.map(_.toF), Some(d * scale.toF), Some(-(dmin * minimum.toF))))

  /** As Q4_K with a fifth bit per value. Fields: scales of the block, sub-block scales, fifth bits, low four bits. */
  case object Q5_K extends Packed("Q5_K", 256, Vector(4, 12, 32, 128)):
    def groups[I, F](chunk: I)(using bits: Bits[I, F]): Vector[Bits.Group[F]] =
      given Conversion[Int, I] = bits.int(_)
      val (base, j) = ((chunk >>> 3) * blockWords, chunk & 7)
      val (d, dmin) = bits.halves(bits.word(base))
      val (scale, minimum) = scaleAndMinimum(Vector.tabulate(3)(i => bits.word(base + (field(1) + i))), j)
      val first = base + field(3) + ((j >>> 1) << 3)
      val shift = (j & 1) << 2
      val codes = Vector
        .tabulate(8): i =>
          val low = nibbles(bits.word(first + i), shift)
          // byte l of the fifth-bit field holds, at bit j, the fifth bit of value l of sub-block j
          val high = bits.word(base + (field(2) + i))
          Vector.tabulate(4)(byte => low(byte) | (((high >>> (bits.int(8 * byte) + j)) & 1) << 4))
        .flatten
      Vector(Bits.Group(codes.map(_.toF), Some(d * scale.toF), Some(-(dmin * minimum.toF))))

  /** 256 weights in 16 sub-blocks of 16 six-bit values around 32, each with a signed 8-bit scale. Fields: low four bits, high two bits, sub-block
    * scales, scale of the block.
    */
  case object Q6_K extends Packed("Q6_K", 256, Vector(128, 64, 16, 2)):
    def groups[I, F](chunk: I)(using bits: Bits[I, F]): Vector[Bits.Group[F]] =
      given Conversion[Int, I] = bits.int(_)
      val (base, j) = ((chunk >>> 3) * blockWords, chunk & 7)
      // a block is two halves of 128 weights; within a half, chunk g takes value l from byte l or l + 32 of the low field (low or high half of the
      // byte) and bits 2g and 2g + 1 of byte l of the high field
      val (half, g) = (j >>> 2, j & 3)
      val (d, _) = bits.halves(bits.word(base + field(3)))
      val low = base + (half << 4) + ((g & 1) << 3)
      val lowShift = (g >>> 1) << 2
      val high = base + field(1) + (half << 3)
      val highShift = g << 1
      val codes = Vector
        .tabulate(8): i =>
          val (l, h) = (bits.word(low + i), bits.word(high + i))
          Vector.tabulate(4)(byte => ((l >>> (bits.int(8 * byte) + lowShift)) & 0xf) | (((h >>> (bits.int(8 * byte) + highShift)) & 3) << 4))
        .flatten
      // the chunk spans sub-blocks 2j and 2j + 1, whose scales are two neighbouring bytes of one word
      val scales = bits.word(base + field(2) + (j >>> 1))
      val position = (j & 1) << 4
      val scale = Vector((scales << (bits.int(24) - position)) >> 24, (scales << (bits.int(16) - position)) >> 24).map(s => d * s.toF)
      Vector.tabulate(2): n =>
        Bits.Group(codes.slice(16 * n, 16 * n + 16).map(_.toF), Some(scale(n)), Some(scale(n) * bits.float(-32.0f)))

  val all: Vector[WeightFormat[?]] = Vector(F16, Q4_0, Q4_1, Q8_0, Q4_K, Q5_K, Q6_K)

  /** The format a GGUF tensor type is served as, if any. */
  def of(quantType: QuantType): Option[WeightFormat[?]] = quantType match
    case QuantType.F16 | QuantType.F32 | QuantType.BF16 => Some(F16)
    case QuantType.Q4_0                                 => Some(Q4_0)
    case QuantType.Q4_1                                 => Some(Q4_1)
    case QuantType.Q8_0                                 => Some(Q8_0)
    case QuantType.Q4_K                                 => Some(Q4_K)
    case QuantType.Q5_K                                 => Some(Q5_K)
    case QuantType.Q6_K                                 => Some(Q6_K)
    case _                                              => None
