package io.computenode.cyfra.llama

import io.computenode.cyfra.core.{Allocation, GExecution, GProgram, Layout}
import io.computenode.cyfra.dsl.{*, given}
import io.computenode.cyfra.llama.graph.*
import io.computenode.cyfra.llama.graph.models.{Hyper, Llama, Qwen2, Qwen3}
import io.computenode.cyfra.llama.programs.AttentionParams
import io.computenode.cyfra.runtime.VkCyfraRuntime
import munit.FunSuite

import java.nio.{ByteBuffer, ByteOrder}
import scala.util.Random

/** Checks the graph kernels against CPU references on whatever Vulkan device is present. No model file is needed. */
class GraphKernelsTest extends FunSuite:

  private def halfBuffer(values: Array[Float]): ByteBuffer =
    val buf = ByteBuffer.allocateDirect(values.length * 2).order(ByteOrder.nativeOrder())
    values.foreach(v => buf.putShort(java.lang.Float.floatToFloat16(v)))
    buf.rewind()
    buf

  private def readHalf(buf: ByteBuffer): Array[Float] =
    buf.rewind()
    Array.fill(buf.remaining() / 2)(java.lang.Float.float16ToFloat(buf.getShort()))

  private def readSingle(buf: ByteBuffer): Array[Float] =
    buf.rewind()
    val out = new Array[Float](buf.remaining() / 4)
    buf.asFloatBuffer().get(out)
    out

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

  /** Largest absolute error relative to the largest reference magnitude. */
  private def relativeError(actual: Array[Float], reference: Array[Double]): Double =
    assertEquals(actual.length, reference.length)
    actual.indices.map(i => math.abs(actual(i) - reference(i))).max / reference.map(math.abs).max

  private enum Output:
    case Half, HalfWithBias, Single

  private def linearError(rows: Int, in: Int, out: Int, output: Output): Double =
    type Quads = Vec4[Float16]
    val w = random(out * in, 1)
    val x = random(rows * in, 2)
    val b = if output == Output.HalfWithBias then random(out, 3) else Array.fill(out)(0.0f)
    val reference = Array.tabulate(rows * out): idx =>
      val (row, o) = (idx / out, idx % out)
      (0 until in).map(i => w(o * in + i).toDouble * x(row * in + i)).sum + b(o)
    val spec = LinearKernel.Spec(rows, in, out, WeightFormat.F16)
    withAllocation:
      val allocation: Allocation = summon[Allocation]
      import allocation.*
      val weight = GBuffer[RuntimeArray[Quads]](halfBuffer(w))
      val input = GBuffer[RuntimeArray[Float16]](halfBuffer(x))
      output match
        case Output.Half =>
          val result = GBuffer[RuntimeArray[Float16]](rows * out)
          val program = LinearKernel.build[Quads, Float16](spec)
          given Layout[LinearKernel.Bindings[Quads, Float16]] = program.summonLayout
          program.execute(spec, LinearKernel.Bindings[Quads, Float16](weight, input, result))
          val buf = bytes(rows * out * 2)
          result.read(buf)
          relativeError(readHalf(buf), reference)
        case Output.HalfWithBias =>
          val result = GBuffer[RuntimeArray[Float16]](rows * out)
          val bias = GBuffer[RuntimeArray[Float16]](halfBuffer(b))
          val program = LinearKernel.buildWithBias[Quads, Float16](spec)
          given Layout[LinearKernel.BiasBindings[Quads, Float16]] = program.summonLayout
          program.execute(spec, LinearKernel.BiasBindings[Quads, Float16](weight, bias, input, result))
          val buf = bytes(rows * out * 2)
          result.read(buf)
          relativeError(readHalf(buf), reference)
        case Output.Single =>
          val result = GBuffer[RuntimeArray[Float32]](rows * out)
          val program = LinearKernel.build[Quads, Float32](spec)
          given Layout[LinearKernel.Bindings[Quads, Float32]] = program.summonLayout
          program.execute(spec, LinearKernel.Bindings[Quads, Float32](weight, input, result))
          val buf = bytes(rows * out * 4)
          result.read(buf)
          relativeError(readSingle(buf), reference)

  test("linear: input width a multiple of the workgroup stride"):
    assert(linearError(rows = 1, in = 2048, out = 64, Output.Half) < 2e-3)

  test("linear: input width not a multiple of the workgroup stride"):
    assert(linearError(rows = 1, in = 576, out = 64, Output.Half) < 2e-3)

  test("linear: several rows and an output width not divisible by 4"):
    assert(linearError(rows = 3, in = 128, out = 6, Output.Half) < 2e-3)

  test("linear: bias"):
    assert(linearError(rows = 2, in = 896, out = 128, Output.HalfWithBias) < 2e-3)

  test("linear: single-precision output"):
    assert(linearError(rows = 1, in = 576, out = 1000, Output.Single) < 1e-4)

  test("rms norm over groups"):
    val (groups, size, eps) = (6, 64, 1e-6f)
    val x = random(groups * size, 4)
    val w = random(size, 5)
    val reference = Array.tabulate(groups * size): idx =>
      val group = x.slice(idx / size * size, idx / size * size + size)
      x(idx) / math.sqrt(group.map(v => v.toDouble * v).sum / size + eps) * w(idx % size)
    val spec = RmsNormKernel.Spec(groups, size, eps)
    val error = withAllocation:
      val allocation: Allocation = summon[Allocation]
      import allocation.*
      val result = GBuffer[RuntimeArray[Float16]](groups * size)
      val program = RmsNormKernel.build[Float16, Float16](spec)
      given Layout[RmsNormKernel.Bindings[Float16, Float16]] = program.summonLayout
      val bindings =
        RmsNormKernel.Bindings[Float16, Float16](GBuffer[RuntimeArray[Float16]](halfBuffer(x)), GBuffer[RuntimeArray[Float16]](halfBuffer(w)), result)
      program.execute(spec, bindings)
      val buf = bytes(groups * size * 2)
      result.read(buf)
      relativeError(readHalf(buf), reference)
    assert(error < 2e-3, s"relative error $error")

  test("attention weights are a causal softmax over the key cache"):
    val shape = AttentionShape(rows = 2, heads = 4, kvHeads = 2, headSize = 8, maxSeq = 200)
    val (seqLen, startPos) = (150, 148)
    val q = random(shape.rows * shape.heads * shape.headSize, 6)
    val keys = random(shape.cacheLength, 7)
    val reference = Array.tabulate(shape.rows * shape.heads * seqLen): idx =>
      val (row, head, key) = (idx / (shape.heads * seqLen), idx / seqLen % shape.heads, idx % seqLen)
      def score(k: Int): Double = (0 until shape.headSize)
        .map(d => q((row * shape.heads + head) * shape.headSize + d).toDouble * keys(k * shape.kvWidth + head / shape.group * shape.headSize + d))
        .sum / math.sqrt(shape.headSize)
      val visible = 0 to (startPos + row)
      if key > startPos + row then 0.0 else math.exp(score(key)) / visible.map(k => math.exp(score(k))).sum
    val actual = withAllocation:
      val allocation = summon[Allocation]
      import allocation.*
      val weights = GBuffer[RuntimeArray[Float32]](shape.rows * shape.heads * shape.maxSeq)
      val position = bytes(8)
      position.putInt(seqLen).putInt(startPos).rewind()
      AttentionWeightsKernel
        .build(shape)
        .execute(
          shape,
          AttentionWeightsKernel.Bindings(
            GBuffer[RuntimeArray[Float16]](halfBuffer(q)),
            GBuffer[RuntimeArray[Float16]](halfBuffer(keys)),
            weights,
            GUniform[AttentionParams](position),
          ),
        )
      val buf = bytes(shape.rows * shape.heads * shape.maxSeq * 4)
      weights.read(buf)
      val all = readSingle(buf)
      Array.tabulate(shape.rows * shape.heads * seqLen)(idx => all(idx / seqLen * shape.maxSeq + idx % seqLen))
    val error = actual.indices.map(i => math.abs(actual(i) - reference(i))).max
    assert(error < 1e-4, s"largest error $error")

  test("graph text form round-trips"):
    val h =
      Hyper(dim = 64, ffn = 128, heads = 4, kvHeads = 2, headSize = 16, layers = 2, vocab = 100, eps = 1e-5f, theta = 10000.0f, tiedOutput = true)
    for graph <- Seq(Llama.graph(h), Qwen2.graph(h), Qwen3.graph(h)) do assertEquals(ModelGraph.Text.read(ModelGraph.Text.write(graph)), graph)

  test("layers of equal shape share shaders"):
    val h =
      Hyper(dim = 64, ffn = 128, heads = 4, kvHeads = 2, headSize = 16, layers = 8, vocab = 100, eps = 1e-5f, theta = 10000.0f, tiedOutput = true)
    val compiler = GraphCompiler(Llama.graph(h), maxSeq = 32)
    val pipeline = compiler.compile(rows = 1)
    // 17 dispatches per layer, plus embedding, final norm, last-row selection and the logits projection
    assertEquals(pipeline.dispatches, 8 * 17 + 4)
    assertEquals(compiler.kernelCount, 15)
