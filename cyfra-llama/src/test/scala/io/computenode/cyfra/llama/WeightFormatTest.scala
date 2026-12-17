package io.computenode.cyfra.llama

import io.computenode.cyfra.core.{Allocation, Layout}
import io.computenode.cyfra.dsl.{*, given}
import io.computenode.cyfra.llama.gguf.GGUFReader
import io.computenode.cyfra.llama.graph.*
import io.computenode.cyfra.runtime.VkCyfraRuntime
import munit.FunSuite

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Paths}
import scala.util.Random

/** Checks the weight formats: the CPU meaning of each format against a direct port of the reference dequantisation, and the kernels generated for
  * each format against that CPU meaning. No model file is needed, except for the last test.
  */
class WeightFormatTest extends FunSuite:
  import WeightFormat.*

  private val packed: Vector[Packed] = Vector(Q4_0, Q4_1, Q8_0, Q4_K, Q5_K, Q6_K)

  /** Byte positions of the half floats inside a block as stored in a file. */
  private def halfFields(format: Packed): Seq[Int] = format match
    case Q4_0 | Q8_0        => Seq(0)
    case Q4_1 | Q4_K | Q5_K => Seq(0, 2)
    case Q6_K               => Seq(208)

  /** Blocks of random bits with small finite scales, as they would be stored in a file. */
  private def randomBlocks(format: Packed, weights: Int, seed: Int, magnitude: Float = 0.01f): ByteBuffer =
    val rnd = new Random(seed)
    val blocks = weights / format.blockWeights
    val raw = ByteBuffer.allocate(blocks * format.blockBytes).order(ByteOrder.LITTLE_ENDIAN)
    val bytes = new Array[Byte](raw.capacity())
    rnd.nextBytes(bytes)
    raw.put(bytes)
    (0 until blocks).foreach: block =>
      halfFields(format).foreach: at =>
        raw.putShort(block * format.blockBytes + at, java.lang.Float.floatToFloat16((rnd.nextFloat() - 0.3f) * magnitude))
    raw.rewind()
    raw

  /** The reference dequantisation, written directly after ggml-quants.c and independent of [[Bits]]. */
  private def reference(format: Packed, raw: ByteBuffer, weights: Int): Array[Float] =
    val out = new Array[Float](weights)
    def half(at: Int): Float = java.lang.Float.float16ToFloat(raw.getShort(at))
    def u8(at: Int): Int = raw.get(at) & 0xff
    def scaleMin(scales: Int, j: Int): (Int, Int) =
      if j < 4 then (u8(scales + j) & 63, u8(scales + j + 4) & 63)
      else ((u8(scales + j + 4) & 0xf) | ((u8(scales + j - 4) >> 6) << 4), (u8(scales + j + 4) >> 4) | ((u8(scales + j) >> 6) << 4))
    (0 until weights / format.blockWeights).foreach: block =>
      val (b, y) = (block * format.blockBytes, block * format.blockWeights)
      format match
        case Q8_0 =>
          val d = half(b)
          (0 until 32).foreach(j => out(y + j) = raw.get(b + 2 + j) * d)
        case Q4_0 =>
          val d = half(b)
          (0 until 16).foreach: j =>
            out(y + j) = ((u8(b + 2 + j) & 0xf) - 8) * d
            out(y + j + 16) = ((u8(b + 2 + j) >> 4) - 8) * d
        case Q4_1 =>
          val (d, m) = (half(b), half(b + 2))
          (0 until 16).foreach: j =>
            out(y + j) = (u8(b + 4 + j) & 0xf) * d + m
            out(y + j + 16) = (u8(b + 4 + j) >> 4) * d + m
        case Q4_K =>
          val (d, dmin) = (half(b), half(b + 2))
          (0 until 4).foreach: pair =>
            val q = b + 16 + 32 * pair
            val (sc1, m1) = scaleMin(b + 4, 2 * pair)
            val (sc2, m2) = scaleMin(b + 4, 2 * pair + 1)
            (0 until 32).foreach: l =>
              out(y + 64 * pair + l) = d * sc1 * (u8(q + l) & 0xf) - dmin * m1
              out(y + 64 * pair + 32 + l) = d * sc2 * (u8(q + l) >> 4) - dmin * m2
        case Q5_K =>
          val (d, dmin) = (half(b), half(b + 2))
          val qh = b + 16
          (0 until 4).foreach: pair =>
            val ql = b + 48 + 32 * pair
            val (sc1, m1) = scaleMin(b + 4, 2 * pair)
            val (sc2, m2) = scaleMin(b + 4, 2 * pair + 1)
            val (u1, u2) = (1 << (2 * pair), 2 << (2 * pair))
            (0 until 32).foreach: l =>
              out(y + 64 * pair + l) = d * sc1 * ((u8(ql + l) & 0xf) + (if (u8(qh + l) & u1) != 0 then 16 else 0)) - dmin * m1
              out(y + 64 * pair + 32 + l) = d * sc2 * ((u8(ql + l) >> 4) + (if (u8(qh + l) & u2) != 0 then 16 else 0)) - dmin * m2
        case Q6_K =>
          val d = half(b + 208)
          (0 until 2).foreach: n =>
            val (ql, qh, sc) = (b + 64 * n, b + 128 + 32 * n, b + 192 + 8 * n)
            (0 until 32).foreach: l =>
              val is = l / 16
              val q1 = ((u8(ql + l) & 0xf) | (((u8(qh + l) >> 0) & 3) << 4)) - 32
              val q2 = ((u8(ql + l + 32) & 0xf) | (((u8(qh + l) >> 2) & 3) << 4)) - 32
              val q3 = ((u8(ql + l) >> 4) | (((u8(qh + l) >> 4) & 3) << 4)) - 32
              val q4 = ((u8(ql + l + 32) >> 4) | (((u8(qh + l) >> 6) & 3) << 4)) - 32
              out(y + 128 * n + l) = d * raw.get(sc + is) * q1
              out(y + 128 * n + l + 32) = d * raw.get(sc + is + 2) * q2
              out(y + 128 * n + l + 64) = d * raw.get(sc + is + 4) * q3
              out(y + 128 * n + l + 96) = d * raw.get(sc + is + 6) * q4
    out

  private def halfBuffer(values: Array[Float]): ByteBuffer =
    val buf = ByteBuffer.allocateDirect(values.length * 2).order(ByteOrder.nativeOrder())
    values.foreach(v => buf.putShort(java.lang.Float.floatToFloat16(v)))
    buf.rewind()
    buf

  private def bytes(n: Int): ByteBuffer = ByteBuffer.allocateDirect(n).order(ByteOrder.nativeOrder())

  private def roundHalf(v: Float): Float = java.lang.Float.float16ToFloat(java.lang.Float.floatToFloat16(v))

  private def random(n: Int, seed: Int): Array[Float] =
    val rnd = new Random(seed)
    Array.fill(n)(roundHalf(rnd.nextFloat() * 2 - 1))

  private def withAllocation[T](body: Allocation ?=> T): T =
    var result: Option[T] = None
    VkCyfraRuntime.using:
      summon[VkCyfraRuntime].withAllocation(allocation => result = Some(body(using allocation)))
    result.get

  private def relativeError(actual: Array[Float], expected: Array[Double]): Double =
    assertEquals(actual.length, expected.length)
    actual.indices.map(i => math.abs(actual(i) - expected(i))).max / expected.map(math.abs).max

  /** Weights held in memory, each matrix in a format of its own. */
  private final class MemoryWeights(matrices: Map[String, (Packed, ByteBuffer, Int)], plain: Map[String, Array[Float]]) extends WeightSource:
    def elements(tensor: String): Option[Long] = matrices.get(tensor).map(_._3.toLong).orElse(plain.get(tensor).map(_.length.toLong))
    def halfFloats(tensor: String): ByteBuffer = halfBuffer(plain(tensor))
    override def format(tensor: String): WeightFormat[?] = matrices.get(tensor).fold[WeightFormat[?]](F16)(_._1)
    override def matrix(tensor: String): ByteBuffer = matrices.get(tensor) match
      case Some((format, raw, weights)) => format.pack(raw.duplicate().order(ByteOrder.LITTLE_ENDIAN), weights)
      case None                         => halfBuffer(plain(tensor))

  packed.foreach: format =>
    test(s"${format.name}: the CPU meaning equals the reference dequantisation"):
      val weights = 8 * 256
      val raw = randomBlocks(format, weights, seed = 1)
      val expected = reference(format, raw, weights)
      val actual = format.dequantize(format.pack(raw, weights), weights)
      val scale = expected.map(math.abs).max
      val worst = actual.indices.map(i => math.abs(actual(i) - expected(i))).max
      // the offset form `scale * code + offset` rounds differently from `scale * (code - centre)`
      assert(worst <= 4e-6 * scale, s"largest difference $worst at magnitude $scale")

  packed.foreach: format =>
    test(s"${format.name}: the linear kernel equals the CPU meaning"):
      val (rows, in, out) = (2, 2 * 256 + (if format.rowMultiple == 32 then 64 else 0), 6)
      val raw = randomBlocks(format, out * in, seed = 2)
      val stored = format.pack(raw, out * in)
      val w = format.dequantize(stored, out * in)
      val x = random(rows * in, 3)
      val expected = Array.tabulate(rows * out): idx =>
        val (row, o) = (idx / out, idx % out)
        (0 until in).map(i => w(o * in + i).toDouble * x(row * in + i)).sum
      val spec = LinearKernel.Spec(rows, in, out, format)
      val error = withAllocation:
        val allocation: Allocation = summon[Allocation]
        import allocation.*
        val result = GBuffer[RuntimeArray[Float32]](rows * out)
        val program = LinearKernel.build[Int32, Float32](spec)
        given Layout[LinearKernel.Bindings[Int32, Float32]] = program.summonLayout
        val bindings =
          LinearKernel.Bindings[Int32, Float32](GBuffer[RuntimeArray[Int32]](stored), GBuffer[RuntimeArray[Float16]](halfBuffer(x)), result)
        program.execute(spec, bindings)
        val buf = bytes(rows * out * 4)
        result.read(buf)
        buf.rewind()
        val actual = new Array[Float](rows * out)
        buf.asFloatBuffer().get(actual)
        relativeError(actual, expected)
      assert(error < 1e-4, s"relative error $error")

  test("one graph runs on matrices of every format, and the embedding and a tied projection share a table"):
    val (vocab, dim, hidden) = (16, 256, 512)
    val tokens = Array(3, 9, 14)
    def graph: ModelGraph =
      val g = ModelGraph.Builder("formats", vocab)
      val e = g.embedding("table", dim, 2.0f)
      val h = g.linear(e, "up", hidden)
      val d = g.linear(h, "down", dim)
      g.logits(g.add(d, e), "table")
      g.result
    val text = ModelGraph.Text.write(graph)

    def run(formats: Map[String, Packed], seed: Int): (Double, Int) =
      val sizes = Map("table" -> vocab * dim, "up" -> hidden * dim, "down" -> dim * hidden)
      val raws = formats.map((name, format) => name -> (format, randomBlocks(format, sizes(name), seed + name.length, magnitude = 2e-4f), sizes(name)))
      val values = raws.map { case (name, (format, raw, weights)) => name -> format.dequantize(format.pack(raw, weights), weights) }
      def matmul(w: Array[Float], x: Array[Float], in: Int, out: Int): Array[Float] =
        Array.tabulate(out)(o => roundHalf((0 until in).map(i => w(o * in + i).toDouble * x(i)).sum.toFloat))
      val e = Array.tabulate(dim)(i => roundHalf(values("table")(tokens.last * dim + i) * 2.0f))
      val d = matmul(values("down"), matmul(values("up"), e, dim, hidden), hidden, dim)
      val last = Array.tabulate(dim)(i => roundHalf(d(i) + e(i)))
      val expected = Array.tabulate(vocab)(t => (0 until dim).map(i => values("table")(t * dim + i).toDouble * last(i)).sum)
      withAllocation:
        val session = GraphSession(ModelGraph.Text.read(text), MemoryWeights(raws, Map.empty), 8)
        (relativeError(session.forward(tokens), expected), session.compiler.kernelCount)

    val (uniformError, uniformKernels) = run(Map("table" -> Q4_K, "up" -> Q4_K, "down" -> Q4_K), seed = 10)
    val (mixedError, mixedKernels) = run(Map("table" -> Q6_K, "up" -> Q4_K, "down" -> Q8_0), seed = 20)
    assert(uniformError < 2e-2, s"relative error $uniformError")
    assert(mixedError < 2e-2, s"relative error $mixedError")
    // embedding, two linear, add, last row, logits; the format is part of what a kernel is generated from
    assertEquals(uniformKernels, 6)
    assertEquals(mixedKernels, 6)

  test("a matrix whose rows are not whole blocks is rejected when the pipeline is built"):
    val g = ModelGraph.Builder("misaligned", 8)
    g.logits(g.linear(g.embedding("table", 256, 1.0f), "w", 96), "out")
    val weights = new WeightSource:
      def elements(tensor: String): Option[Long] = None
      def halfFloats(tensor: String): ByteBuffer = bytes(0)
      override def format(tensor: String): WeightFormat[?] = if tensor == "out" then Q4_K else F16
    val error = intercept[IllegalArgumentException]:
      withAllocation(GraphSession(g.result, weights, 8).pipelineFor(1))
    assert(error.getMessage.contains("multiple of 256"), error.getMessage)

  /** With LLAMA_DEQUANT_REF (a directory written by benchmark/dequantize.py) and LLAMA_MODEL_PATH: compares the CPU meaning of the formats with
    * gguf-py on tensors of a real model.
    */
  test("CPU meaning equals gguf-py on tensors of a model file"):
    assume(sys.env.contains("LLAMA_DEQUANT_REF") && sys.env.contains("LLAMA_MODEL_PATH"), "LLAMA_DEQUANT_REF and LLAMA_MODEL_PATH not set")
    val directory = Paths.get(sys.env("LLAMA_DEQUANT_REF"))
    val gguf = GGUFReader.read(Paths.get(sys.env("LLAMA_MODEL_PATH")))
    try
      val weights = GgufWeights(gguf)
      val names = Files.readAllLines(directory.resolve("tensors.txt")).toArray(Array[String]()).toSeq.filter(_.nonEmpty)
      assert(names.nonEmpty)
      names.zipWithIndex.foreach: (name, index) =>
        val expected = ByteBuffer.wrap(Files.readAllBytes(directory.resolve(s"$index.f32"))).order(ByteOrder.LITTLE_ENDIAN).asFloatBuffer()
        val count = expected.remaining()
        weights.format(name) match
          case format: Packed =>
            val actual = format.dequantize(weights.matrix(name), count)
            var (worst, scale) = (0.0f, 0.0f)
            var i = 0
            while i < count do
              val e = expected.get(i)
              worst = math.max(worst, math.abs(actual(i) - e))
              scale = math.max(scale, math.abs(e))
              i += 1
            println(f"$name%-28s ${format.name}%-5s $count%9d weights, largest difference $worst%.3g at magnitude $scale%.3g")
            assert(worst <= 4e-6 * scale, s"$name: largest difference $worst at magnitude $scale")
          case other => fail(s"$name is ${other.name}")
    finally gguf.close()
