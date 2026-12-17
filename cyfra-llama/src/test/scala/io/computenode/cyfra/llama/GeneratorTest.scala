package io.computenode.cyfra.llama

import io.computenode.cyfra.core.{Allocation, Layout}
import io.computenode.cyfra.dsl.{*, given}
import io.computenode.cyfra.llama.graph.*
import io.computenode.cyfra.llama.graph.ModelGraph.{Op, Precision}
import io.computenode.cyfra.runtime.VkCyfraRuntime
import munit.FunSuite

import java.nio.{ByteBuffer, ByteOrder}
import scala.util.Random

/** Kernels as generators: formulas with several meanings, element-generic kernels, fusion, and what is rejected before anything runs. */
class GeneratorTest extends FunSuite:
  import Formula.{x, gelu, silu, sigmoid}

  private def roundHalf(v: Double): Double = java.lang.Float.float16ToFloat(java.lang.Float.floatToFloat16(v.toFloat)).toDouble

  private def random(n: Int, seed: Int, scale: Float = 3.0f): Array[Float] =
    val rnd = new Random(seed)
    Array.fill(n)(roundHalf((rnd.nextFloat() * 2 - 1) * scale).toFloat)

  private def bytes(precision: Precision, values: Array[Float]): ByteBuffer =
    val width = if precision == Precision.Half then 2 else 4
    val buf = ByteBuffer.allocateDirect(values.length * width).order(ByteOrder.nativeOrder())
    precision match
      case Precision.Half   => values.foreach(v => buf.putShort(java.lang.Float.floatToFloat16(v)))
      case Precision.Single => values.foreach(buf.putFloat)
    buf.flip()
    buf

  private def withAllocation[T](body: Allocation ?=> T): T =
    var result: Option[T] = None
    VkCyfraRuntime.using:
      summon[VkCyfraRuntime].withAllocation(allocation => result = Some(body(using allocation)))
    result.get

  private final class MemoryWeights(tensors: Map[String, Array[Float]]) extends WeightSource:
    def elements(tensor: String): Option[Long] = tensors.get(tensor).map(_.length.toLong)
    def halfFloats(tensor: String): ByteBuffer = bytes(Precision.Half, tensors(tensor))

  private def relativeError(actual: Array[Float], reference: Array[Double]): Double =
    assertEquals(actual.length, reference.length)
    actual.indices.map(i => math.abs(actual(i) - reference(i))).max / reference.map(math.abs).max

  private val formulas: Seq[Formula] = Seq(
    x(0) + x(1),
    silu(x(0)) * x(1),
    gelu(x(0)) * x(1),
    Formula.max(x(0), Formula.Const(0.0f)) * x(1) - Formula.sqrt(Formula.abs(x(2))),
    sigmoid(x(0) - x(1)) / (Formula.Const(1.5f) + Formula.abs(x(2))),
    Formula.min(x(0) * x(0), Formula.exp(-x(1))),
  )

  test("a formula survives its text form"):
    for formula <- formulas do assertEquals(Formula.parse(formula.toString), formula)
    intercept[IllegalArgumentException](Formula.parse("add(x0"))
    intercept[IllegalArgumentException](Formula.parse("frobnicate(x0)"))

  test("every formula means the same on the GPU as on the CPU, for every way of storing its operands"):
    val elements = 300
    val operands = Vector.tabulate(3)(i => random(elements, 10 + i))
    val storage = Seq(
      (Vector(Precision.Half, Precision.Half, Precision.Half), Precision.Half),
      (Vector(Precision.Single, Precision.Half, Precision.Half), Precision.Single),
      (Vector(Precision.Half, Precision.Single, Precision.Single), Precision.Half),
    )
    val errors = withAllocation:
      val allocation: Allocation = summon[Allocation]
      import allocation.*
      for
        formula <- formulas
        (inputs, output) <- storage
      yield
        val spec = ElementwiseKernel.Spec(elements, inputs, output, formula)
        val program = ElementwiseKernel.build(spec)
        def buffer(precision: Precision, data: ByteBuffer) = precision match
          case Precision.Half   => GBuffer[RuntimeArray[Float16]](data)
          case Precision.Single => GBuffer[RuntimeArray[Float32]](data)
        val result = buffer(output, bytes(output, new Array[Float](elements)))
        val bindings = ElementwiseKernel.Bindings(inputs.indices.map(i => buffer(inputs(i), bytes(inputs(i), operands(i)))) :+ result)
        given Layout[ElementwiseKernel.Bindings] = program.summonLayout
        program.execute(spec, bindings)
        val raw = bytes(output, new Array[Float](elements))
        result.read(raw)
        raw.rewind()
        val actual = Array.fill(elements)(if output == Precision.Half then java.lang.Float.float16ToFloat(raw.getShort()) else raw.getFloat())
        val expected = Array.tabulate(elements)(i => formula.evaluate(operands.map(_(i).toDouble)))
        (formula, inputs, output, relativeError(actual, expected))
    for (formula, inputs, output, error) <- errors do assert(error < 2e-3, s"$formula with ${inputs.mkString(",")} -> $output: error $error")

  test("chains of element-wise steps become one kernel"):
    val (vocab, dim) = (16, 64)
    val g = ModelGraph.Builder("fusion", vocab)
    val e = g.embedding("table", dim)
    val doubled = g.elementwise(e)(v => v(0) * Formula.Const(2.0f))
    val shifted = g.elementwise(doubled, e)(v => v(0) + v(1))
    g.logits(g.elementwise(shifted)(v => gelu(v(0))), "table")
    val graph = g.result
    assertEquals(graph.ops.count(_.isInstanceOf[Op.Elementwise]), 3)
    val fused = graph.fused.ops.collect { case op: Op.Elementwise => op }
    assertEquals(fused.length, 1)
    assertEquals(fused.head.in, Vector(e))
    // embedding, one element-wise kernel, last-row selection and the logits projection
    assertEquals(GraphCompiler(graph, maxSeq = 8).compile(rows = 1).dispatches, 4)

    val table = random(vocab * dim, 20, scale = 1.0f)
    val tokens = Array(3, 9, 14)
    val logits = withAllocation(GraphSession(graph, MemoryWeights(Map("table" -> table)), 8).forward(tokens))
    val row = Array.tabulate(dim)(d => table(tokens.last * dim + d).toDouble)
    val activated = row.map(v => roundHalf(gelu(x(0)).evaluate(Vector(v * 2 + v))))
    val expected = Array.tabulate(vocab)(t => (0 until dim).map(d => table(t * dim + d) * activated(d)).sum)
    assert(relativeError(logits, expected) < 2e-3, s"error ${relativeError(logits, expected)}")

  test("equal formulas share a shader, different ones do not"):
    val g = ModelGraph.Builder("sharing", 16)
    val e = g.embedding("table", 64)
    val a = g.gated(e, e, silu)
    val b = g.gated(a, e, silu)
    val c = g.gated(b, a, gelu)
    g.logits(g.add(c, b), "table")
    val compiler = GraphCompiler(g.result, maxSeq = 8)
    compiler.compile(rows = 1)
    // embedding, last-row, logits, and three element-wise shaders (silu gate twice, gelu gate, add)
    assertEquals(compiler.kernelCount, 3 + 3)

  test("a single-precision value reaching an op that only exists for half floats is rejected when the pipeline is built"):
    val g = ModelGraph.Builder("precision", 16)
    val e = g.embedding("table", 64)
    val wide = g.add(e, e, Precision.Single)
    g.logits(g.linear(wide, "w", 64), "table")
    val error = intercept[IllegalArgumentException](GraphCompiler(g.result, maxSeq = 8).compile(rows = 1))
    assert(error.getMessage.contains("single precision"), error.getMessage)
    // the same value is accepted by the element-generic kernels
    val ok = ModelGraph.Builder("precision", 16)
    val e2 = ok.embedding("table", 64)
    ok.logits(ok.rmsNorm(ok.add(e2, e2, Precision.Single), "w", 1e-6f), "table")
    assertEquals(GraphCompiler(ok.result, maxSeq = 8).compile(rows = 1).dispatches, 5)

  test("bindings of an element-generic kernel are checked by the Scala compiler"):
    val accepted =
      compileErrors("def bind(single: F32Buf, half: F16Buf) = RmsNormKernel.Bindings[Float32, Float16](input = single, weight = half, output = half)")
    assertEquals(accepted, "")
    val rejected =
      compileErrors("def bind(single: F32Buf, half: F16Buf) = RmsNormKernel.Bindings[Float32, Float16](input = half, weight = half, output = half)")
    assert(rejected.contains("Found") && rejected.contains("Float16"), rejected)
