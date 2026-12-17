package io.computenode.cyfra.llama

import io.computenode.cyfra.core.Allocation
import io.computenode.cyfra.llama.graph.*
import io.computenode.cyfra.llama.graph.ModelGraph.Arg
import io.computenode.cyfra.llama.graph.models.{Gemma3, Hyper}
import io.computenode.cyfra.runtime.VkCyfraRuntime
import munit.FunSuite

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.Files
import scala.util.Random

/** Kernels shipped with a model: packaging, loading from files and execution. Needs no model file. */
class ShippedKernelTest extends FunSuite:

  private def roundHalf(v: Float): Float = java.lang.Float.float16ToFloat(java.lang.Float.floatToFloat16(v))
  private def roundHalf(v: Double): Double = roundHalf(v.toFloat).toDouble

  private def random(n: Int, seed: Int): Array[Float] =
    val rnd = new Random(seed)
    Array.fill(n)(roundHalf(rnd.nextFloat() * 2 - 1))

  private final class MemoryWeights(tensors: Map[String, Array[Float]]) extends WeightSource:
    def elements(tensor: String): Option[Long] = tensors.get(tensor).map(_.length.toLong)
    def halfFloats(tensor: String): ByteBuffer =
      val values = tensors(tensor)
      val buf = ByteBuffer.allocateDirect(values.length * 2).order(ByteOrder.nativeOrder())
      values.foreach(v => buf.putShort(java.lang.Float.floatToFloat16(v)))
      buf.rewind()
      buf

  private def withAllocation[T](body: Allocation ?=> T): T =
    var result: Option[T] = None
    VkCyfraRuntime.using:
      summon[VkCyfraRuntime].withAllocation(allocation => result = Some(body(using allocation)))
    result.get

  /** Writes a package to a fresh directory and reads it back, so that everything the engine uses has gone through files. */
  private def throughFiles(pkg: ModelPackage): ModelPackage =
    val directory = Files.createTempDirectory("cyfra-package")
    ModelPackage.write(pkg, directory)
    ModelPackage.read(directory)

  private def relativeError(actual: Array[Float], reference: Array[Double]): Double =
    assertEquals(actual.length, reference.length)
    actual.indices.map(i => math.abs(actual(i) - reference(i))).max / reference.map(math.abs).max

  private val tiny =
    Hyper(dim = 64, ffn = 128, heads = 4, kvHeads = 2, headSize = 16, layers = 7, vocab = 100, eps = 1e-6f, theta = 1000000.0f, tiedOutput = true)

  test("a package round-trips through its directory form"):
    val pkg = Gemma3.build(tiny, window = 8)
    val read = throughFiles(pkg)
    assertEquals(read.graph, pkg.graph)
    assertEquals(read.kernels.map(_.name), pkg.kernels.map(_.name))
    for (a, b) <- read.kernels.zip(pkg.kernels) do
      assertEquals((a.workgroup, a.dispatch, a.bindings), (b.workgroup, b.dispatch, b.bindings))
      assert(a.spirv.sameElements(b.spirv), s"${a.name}: SPIR-V differs")
    // six local layers call three attention kernels each; the seventh layer is global
    val custom = pkg.graph.ops.collect { case ModelGraph.Op.Custom(kernel, _) => kernel }
    assertEquals(custom.count(_.startsWith("gemma3.swa.")), 6 * 3)
    assertEquals(pkg.graph.ops.count(_.isInstanceOf[ModelGraph.Op.Attention]), 1)

  test("arguments that do not fit a kernel's manifest are rejected before anything runs"):
    val shape = Gemma3.Attention.Shape(heads = 2, kvHeads = 1, headSize = 8, window = 4)
    val g = ModelGraph.Builder("bad", 24)
    val e = g.embedding("table", 16)
    val narrow = g.linear(e, "wk", 4) // keys must be 8 wide
    val v = g.linear(e, "wv", 8)
    g.logits(Gemma3.Attention.emit(g, "a", e, narrow, v, shape), "table")
    val error = intercept[IllegalArgumentException](GraphCompiler(g.result, maxSeq = 16, Gemma3.Attention.kernels(shape)).compile(rows = 1))
    assert(error.getMessage.contains("gemma3.swa.append"), error.getMessage)
    val missing = intercept[IllegalArgumentException](GraphCompiler(g.result, maxSeq = 16).compile(rows = 1))
    assert(missing.getMessage.contains("ships no kernel"), missing.getMessage)

  test("shipped sliding-window attention, loaded from files, matches a CPU reference across calls"):
    val (vocab, heads, headSize, window, maxSeq) = (24, 2, 8, 4, 16)
    val width = heads * headSize
    val shape = Gemma3.Attention.Shape(heads, kvHeads = 1, headSize, window)
    val g = ModelGraph.Builder("windowed", vocab)
    val e = g.embedding("table", width)
    val k = g.linear(e, "wk", headSize)
    val v = g.linear(e, "wv", headSize)
    g.logits(Gemma3.Attention.emit(g, "a", e, k, v, shape), "table")
    val pkg = throughFiles(ModelPackage(g.result, Gemma3.Attention.kernels(shape)))

    // the same model with the window as a parameter of the engine's attention generator instead of shipped kernels
    val p = ModelGraph.Builder("windowed", vocab)
    val pe = p.embedding("table", width)
    p.logits(p.attention(pe, p.linear(pe, "wk", headSize), p.linear(pe, "wv", headSize), heads, kvHeads = 1, window), "table")
    val parametric = ModelGraph.Text.read(ModelGraph.Text.write(p.result))

    val table = random(vocab * width, 1)
    val wk = random(headSize * width, 2)
    val wv = random(headSize * width, 3)
    val tokens = Array(3, 17, 5, 22, 9, 0, 14, 8, 21, 11)

    /** Logits after every position, attending to at most `visible` positions. */
    def reference(visible: Int): Array[Array[Double]] =
      val q = tokens.map(t => Array.tabulate(width)(d => table(t * width + d).toDouble))
      def project(w: Array[Float])(x: Array[Double]): Array[Double] =
        Array.tabulate(headSize)(o => roundHalf((0 until width).map(i => w(o * width + i) * x(i)).sum))
      val keys = q.map(project(wk))
      val values = q.map(project(wv))
      tokens.indices.toArray.map: p =>
        val first = math.max(0, p - visible + 1)
        val attended = (0 until heads).toArray.flatMap: head =>
          val scores = (first to p).map(j => (0 until headSize).map(d => q(p)(head * headSize + d) * keys(j)(d)).sum / math.sqrt(headSize))
          val exps = scores.map(s => math.exp(s - scores.max))
          Array.tabulate(headSize)(d => roundHalf((first to p).indices.map(j => exps(j) / exps.sum * values(first + j)(d)).sum))
        Array.tabulate(vocab)(t => (0 until width).map(d => table(t * width + d) * attended(d)).sum)

    val windowed = reference(window)
    val unlimited = reference(tokens.length)
    val (errors, parametricErrors) = withAllocation:
      val weights = MemoryWeights(Map("table" -> table, "wk" -> wk, "wv" -> wv))
      // five positions at once, then one at a time
      def run(session: GraphSession): Seq[Double] =
        val first = session.forward(tokens.take(5))
        val rest = tokens.drop(5).map(t => session.forward(Array(t)))
        (first +: rest.toSeq).zipWithIndex.map((logits, i) => relativeError(logits, windowed(4 + i)))
      val session = GraphSession(pkg.graph, weights, maxSeq, pkg.kernels)
      val shippedErrors = run(session)
      // built-in kernels are specialised per row count (embedding, projection and last-row twice, logits once); shipped ones are not
      assertEquals(session.compiler.kernelCount, 3 + 7)
      (shippedErrors, run(GraphSession(parametric, weights, maxSeq)))
    assert(errors.max < 2e-2, s"errors per call: ${errors.mkString(", ")}")
    assert(parametricErrors.max < 2e-2, s"errors per call with a window parameter: ${parametricErrors.mkString(", ")}")
    // the test would not notice a missing window unless the window changes the result
    val windowEffect = relativeError(unlimited.last.map(_.toFloat), windowed.last)
    assert(windowEffect > 0.1, s"window changes the result by only $windowEffect")

  test("a single-precision residual stream shipped with the model survives values beyond the half-float range"):
    val (vocab, dim) = (16, 64)
    val table = random(vocab * dim, 4)
    val weight = random(dim, 5)
    val tokens = Array(1, 7, 12)
    val scale = 40000.0f

    def graph(shipped: Boolean, precision: ModelGraph.Precision = ModelGraph.Precision.Half): ModelGraph =
      val g = ModelGraph.Builder("residual", vocab)
      val e = g.embedding("table", dim, scale)
      if shipped then
        val x = g.buffer("residual", ModelGraph.Storage.Single, ModelGraph.Size.Rows * dim)
        val out = g.value(dim)
        g.custom(Gemma3.Residual.Set, Arg.Value(e), x)
        g.custom(Gemma3.Residual.Add, x, Arg.Value(e))
        g.custom(Gemma3.Residual.Norm, x, Arg.Weight("weight"), Arg.Value(out))
        g.logits(out, "table")
      else g.logits(g.rmsNorm(g.add(e, e, precision), "weight", 1e-6f), "table")
      g.result

    val last = Array.tabulate(dim)(d => 2.0 * roundHalf(table(tokens.last * dim + d) * scale))
    val rms = math.sqrt(last.map(x => x * x).sum / dim + 1e-6)
    val normalised = Array.tabulate(dim)(d => roundHalf(last(d) / rms * weight(d)))
    val expected = Array.tabulate(vocab)(t => (0 until dim).map(d => table(t * dim + d) * normalised(d)).sum)

    val pkg = throughFiles(ModelPackage(graph(shipped = true), Gemma3.Residual.kernels(dim, 1e-6f)))
    val (viaShipped, viaHalf, viaPrecision) = withAllocation:
      val weights = MemoryWeights(Map("table" -> table, "weight" -> weight))
      (
        GraphSession(pkg.graph, weights, 8, pkg.kernels).forward(tokens),
        GraphSession(graph(shipped = false), weights, 8).forward(tokens),
        GraphSession(graph(shipped = false, ModelGraph.Precision.Single), weights, 8).forward(tokens),
      )
    assert(relativeError(viaShipped, expected) < 1e-2, s"error ${relativeError(viaShipped, expected)}")
    // the same, asked for as a property of the value instead of with shipped kernels
    assert(relativeError(viaPrecision, expected) < 1e-2, s"error ${relativeError(viaPrecision, expected)}")
    assert(viaHalf.exists(v => !v.isFinite), "half-float values were expected to overflow")
