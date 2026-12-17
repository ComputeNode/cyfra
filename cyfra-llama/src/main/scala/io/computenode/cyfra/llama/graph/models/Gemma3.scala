package io.computenode.cyfra.llama.graph.models

import io.computenode.cyfra.core.{GProgram, Layout}
import io.computenode.cyfra.core.GProgram.StaticDispatch
import io.computenode.cyfra.core.memory.Focus.*
import io.computenode.cyfra.dsl.{*, given}
import io.computenode.cyfra.llama.gguf.GGUFReader
import io.computenode.cyfra.llama.graph.{F16Buf, F32Buf, Formula, KernelContext, ModelGraph, ModelPackage, Reduce, ShippedKernel}
import io.computenode.cyfra.llama.graph.ModelGraph.{Arg, Precision, Size, Storage}
import io.computenode.cyfra.llama.graph.ModelGraph.RopePairing.Halves

import java.nio.file.Path

/** Gemma 3. Two things set it apart from the Llama family:
  *   - Five of every six layers attend only to the last `window` positions (and use a different RoPE base).
  *   - The residual stream grows beyond the largest half float (about 65504) after a few layers, so it has to be kept in single precision.
  *
  * It is defined twice, to compare the two ways a model can ask for something unusual:
  *   - [[graph]] is data only. The window is a parameter of the attention generator and the precision a property of the residual values.
  *   - [[build]] brings both as compiled kernels, as if the engine offered neither.
  */
object Gemma3:
  private val GlobalEvery = 6
  private val LocalTheta = 10000.0f

  def isLocal(layer: Int): Boolean = layer % GlobalEvery < GlobalEvery - 1

  def window(gguf: GGUFReader.GGUFFile): Int = gguf.getInt("gemma3.attention.sliding_window").getOrElse(1024)

  def graph(h: Hyper): ModelGraph =
    val g = ModelGraph.Builder("gemma3", h.vocab)
    var x = g.embedding("token_embd.weight", h.dim, scale = math.sqrt(h.dim).toFloat)
    for layer <- 0 until h.layers do
      val p = s"blk.$layer"
      val (theta, window) = if isLocal(layer) then (LocalTheta, h.window) else (h.theta, 0)
      val n = g.rmsNorm(x, s"$p.attn_norm.weight", h.eps)
      val qRaw = g.linear(n, s"$p.attn_q.weight", h.heads * h.headSize)
      val kRaw = g.linear(n, s"$p.attn_k.weight", h.kvHeads * h.headSize)
      val q = g.rope(g.rmsNorm(qRaw, s"$p.attn_q_norm.weight", h.eps, groupSize = h.headSize), h.heads, theta, Halves)
      val k = g.rope(g.rmsNorm(kRaw, s"$p.attn_k_norm.weight", h.eps, groupSize = h.headSize), h.kvHeads, theta, Halves)
      val v = g.linear(n, s"$p.attn_v.weight", h.kvHeads * h.headSize)
      val attended = g.linear(g.attention(q, k, v, h.heads, h.kvHeads, window), s"$p.attn_output.weight", h.dim)
      x = g.add(x, g.rmsNorm(attended, s"$p.post_attention_norm.weight", h.eps), Precision.Single)
      val m = g.rmsNorm(x, s"$p.ffn_norm.weight", h.eps)
      val hidden = g.gated(g.linear(m, s"$p.ffn_gate.weight", h.ffn), g.linear(m, s"$p.ffn_up.weight", h.ffn), Formula.gelu)
      x = g.add(x, g.rmsNorm(g.linear(hidden, s"$p.ffn_down.weight", h.dim), s"$p.post_ffw_norm.weight", h.eps), Precision.Single)
    g.logits(g.rmsNorm(x, "output_norm.weight", h.eps), h.outputWeight)
    g.result

  /** @param windowed
    *   when false, every layer uses the engine's built-in attention over all positions. That is what the model would compute on an engine without
    *   shipped kernels, and is wrong once the sequence is longer than the window.
    */
  def build(h: Hyper, window: Int, windowed: Boolean = true): ModelPackage =
    val shape = Attention.Shape(h.heads, h.kvHeads, h.headSize, window)
    val kernels = Residual.kernels(h.dim, h.eps) ++ (if windowed then Attention.kernels(shape) else Vector.empty)
    val g = ModelGraph.Builder("gemma3", h.vocab)
    val x = g.buffer("residual", Storage.Single, Size.Rows * h.dim)
    def normalised(weight: String): Int =
      val out = g.value(h.dim)
      g.custom(Residual.Norm, x, Arg.Weight(weight), Arg.Value(out))
      out

    g.custom(Residual.Set, Arg.Value(g.embedding("token_embd.weight", h.dim, scale = math.sqrt(h.dim).toFloat)), x)
    for layer <- 0 until h.layers do
      val p = s"blk.$layer"
      val local = isLocal(layer)
      val theta = if local then LocalTheta else h.theta
      val n = normalised(s"$p.attn_norm.weight")
      val qRaw = g.linear(n, s"$p.attn_q.weight", h.heads * h.headSize)
      val kRaw = g.linear(n, s"$p.attn_k.weight", h.kvHeads * h.headSize)
      val q = g.rope(g.rmsNorm(qRaw, s"$p.attn_q_norm.weight", h.eps, groupSize = h.headSize), h.heads, theta, Halves)
      val k = g.rope(g.rmsNorm(kRaw, s"$p.attn_k_norm.weight", h.eps, groupSize = h.headSize), h.kvHeads, theta, Halves)
      val v = g.linear(n, s"$p.attn_v.weight", h.kvHeads * h.headSize)
      val mixed = if local && windowed then Attention.emit(g, p, q, k, v, shape) else g.attention(q, k, v, h.heads, h.kvHeads)
      val attended = g.rmsNorm(g.linear(mixed, s"$p.attn_output.weight", h.dim), s"$p.post_attention_norm.weight", h.eps)
      g.custom(Residual.Add, x, Arg.Value(attended))
      val m = normalised(s"$p.ffn_norm.weight")
      val hidden = g.gated(g.linear(m, s"$p.ffn_gate.weight", h.ffn), g.linear(m, s"$p.ffn_up.weight", h.ffn), Formula.gelu)
      g.custom(Residual.Add, x, Arg.Value(g.rmsNorm(g.linear(hidden, s"$p.ffn_down.weight", h.dim), s"$p.post_ffw_norm.weight", h.eps)))
    g.logits(normalised("output_norm.weight"), h.outputWeight)
    ModelPackage(g.result, kernels)

  // Sizes and dispatch of the DSL programs below are placeholders: the shipped manifest states the real, symbolic ones.
  private def program[L: Layout](layout: GProgram.InitProgramLayout ?=> L, workgroup: Int)(body: L => GIO ?=> Unit): GProgram[Unit, L] =
    GioProgram[Unit, L](layout = _ => layout, dispatch = (_, _) => StaticDispatch((1, 1, 1)), workgroupSize = (workgroup, 1, 1))(body)

  /** The residual stream in single precision: `[rows, dim]`, one buffer for the whole model. */
  object Residual:
    val Set = "gemma3.residual.set"
    val Add = "gemma3.residual.add"
    val Norm = "gemma3.residual.norm"

    case class SetBindings(input: F16Buf, residual: F32Buf) derives Layout
    case class AddBindings(residual: F32Buf, input: F16Buf) derives Layout
    case class NormBindings(residual: F32Buf, weight: F16Buf, output: F16Buf) derives Layout

    private val Block = 128

    /** Runs `body(index)` for every element of the `[rows, dim]` tensor; the row is the workgroup's y coordinate. */
    private def forEachElement(dim: Int)(body: Int32 => GIO ?=> Unit)(using GIO): Unit =
      val column: Int32 = GIO.workgroupId.x * Block + GIO.localInvocationId.x
      GIO.when(column < dim):
        body(GIO.eval(GIO.workgroupId.y * dim + column))

    private def set(dim: Int): GProgram[Unit, SetBindings] =
      program(SetBindings(GBuffer(1), GBuffer(1)), Block): layout =>
        forEachElement(dim): i =>
          GIO.write(layout.residual.focus(_.at(i)), GIO.read(layout.input.focus(_.at(i))).asFloat32)

    private def add(dim: Int): GProgram[Unit, AddBindings] =
      program(AddBindings(GBuffer(1), GBuffer(1)), Block): layout =>
        forEachElement(dim): i =>
          val sum = GIO.eval(GIO.read(layout.residual.focus(_.at(i))) + GIO.read(layout.input.focus(_.at(i))).asFloat32)
          GIO.write(layout.residual.focus(_.at(i)), sum)

    private def norm(dim: Int, eps: Float): GProgram[Unit, NormBindings] =
      val iterations = (dim + Block - 1) / Block
      program(NormBindings(GBuffer(1), GBuffer(1), GBuffer(1)), Block): layout =>
        val tid: Int32 = GIO.localInvocationId.x
        val base = GIO.eval(GIO.workgroupId.x * dim)
        val localSquares = GIO.foldRepeat[Float32](iterations, 0.0f): (iter, acc) =>
          val column: Int32 = tid + iter * Block
          GIO.branch(
            column < dim, {
              val x = GIO.read(layout.residual.focus(_.at(base + column)))
              acc + x * x
            },
            acc,
          )
        val scale = GIO.eval(1.0f / sqrt(Reduce.sum(localSquares).total / dim.toFloat + eps))
        GIO.repeat(iterations): iter =>
          val column: Int32 = tid + iter * Block
          GIO.when(column < dim):
            val x = GIO.read(layout.residual.focus(_.at(base + column)))
            val w = GIO.read(layout.weight.focus(_.at(column))).asFloat32
            GIO.write(layout.output.focus(_.at(base + column)), (x * scale * w).asFloat16)

    def kernels(dim: Int, eps: Float): Vector[ShippedKernel] =
      val one = Size(1)
      val tensor = Size.Rows * dim
      val elementwise = (Size((dim + Block - 1) / Block), Size.Rows, one)
      Vector(
        ShippedKernel.compile(Set, set(dim), elementwise, Seq(tensor, tensor)),
        ShippedKernel.compile(Add, add(dim), elementwise, Seq(tensor, tensor)),
        ShippedKernel.compile(Norm, norm(dim, eps), (Size.Rows, one, one), Seq(tensor, Size(dim), tensor)),
      )

  /** Causal attention restricted to the last `window` positions.
    *
    * The kernels are compiled once, without knowing the row count or the sequence limit: both arrive in [[KernelContext]]. The work per query is
    * bounded by the window rather than by the sequence length.
    *
    * Key cache: `[position][kvHead][dim]`. Value cache: `[kvHead][dim][position]`. Weights: `[row][head][slot]`, where slot 0 is the oldest visible
    * position of that row.
    */
  object Attention:
    val Append = "gemma3.swa.append"
    val Weights = "gemma3.swa.weights"
    val Mix = "gemma3.swa.mix"

    final case class Shape(heads: Int, kvHeads: Int, headSize: Int, window: Int):
      require(heads % kvHeads == 0 && headSize % 4 == 0, s"unsupported attention shape $this")
      def group: Int = heads / kvHeads
      def kvWidth: Int = kvHeads * headSize

    /** Adds windowed attention over `q`, `k`, `v` to a graph, with caches named after `prefix`, and returns the attended value. */
    def emit(g: ModelGraph.Builder, prefix: String, q: Int, k: Int, v: Int, shape: Shape): Int =
      val keys = g.buffer(s"$prefix.keys", Storage.Half, Size.MaxSeq * shape.kvWidth, persistent = true)
      val values = g.buffer(s"$prefix.values", Storage.Half, Size.MaxSeq * shape.kvWidth, persistent = true)
      val weights = g.buffer(s"$prefix.weights", Storage.Single, Size.Rows * (shape.heads * shape.window))
      val out = g.value(shape.heads * shape.headSize)
      g.custom(Append, Arg.Value(k), Arg.Value(v), keys, values, Arg.Context)
      g.custom(Weights, Arg.Value(q), keys, weights, Arg.Context)
      g.custom(Mix, weights, values, Arg.Value(out), Arg.Context)
      out

    case class AppendBindings(keys: F16Buf, values: F16Buf, keyCache: F16Buf, valueCache: F16Buf, context: GUniform[KernelContext]) derives Layout
    case class WeightsBindings(queries: F16Buf, keyCache: F16Buf, weights: F32Buf, context: GUniform[KernelContext]) derives Layout
    case class MixBindings(weights: F32Buf, valueCache: F16Buf, output: F16Buf, context: GUniform[KernelContext]) derives Layout

    private val Block = 128
    private val Lowest = -1.0e30f

    private def append(shape: Shape): GProgram[Unit, AppendBindings] =
      program(AppendBindings(GBuffer(1), GBuffer(1), GBuffer(1), GBuffer(1), GUniform()), Block): layout =>
        val element: Int32 = GIO.workgroupId.x * Block + GIO.localInvocationId.x
        val row = GIO.workgroupId.y
        GIO.when(element < shape.kvWidth):
          val context = GIO.read(layout.context)
          val position = GIO.eval(context.startPos + row)
          val source = GIO.eval(row * shape.kvWidth + element)
          GIO.write(layout.keyCache.focus(_.at(position * shape.kvWidth + element)), GIO.read(layout.keys.focus(_.at(source))))
          GIO.write(layout.valueCache.focus(_.at(element * context.maxSeq + position)), GIO.read(layout.values.focus(_.at(source))))

    /** First visible position and number of visible positions for the query in `row`. */
    private def visible(context: KernelContext, row: Int32, window: Int)(using GIO): (Int32, Int32) =
      val query = GIO.eval(context.startPos + row)
      val first = GIO.eval(max(query - (window - 1), 0))
      (first, GIO.eval(query - first + 1))

    private def weights(shape: Shape): GProgram[Unit, WeightsBindings] =
      val scale = 1.0f / math.sqrt(shape.headSize).toFloat
      program(WeightsBindings(GBuffer(1), GBuffer(1), GBuffer(1), GUniform()), Block): layout =>
        val tid: Int32 = GIO.localInvocationId.x
        val head = GIO.workgroupId.x
        val row = GIO.workgroupId.y
        val (first, count) = visible(GIO.read(layout.context), row, shape.window)
        val iterations = GIO.eval((count + (Block - 1)) / Block)
        val queryBase = GIO.eval((row * shape.heads + head) * shape.headSize)
        val keyBase = GIO.eval((head / shape.group) * shape.headSize)
        val weightsBase = GIO.eval((row * shape.heads + head) * shape.window)

        val localMax = GIO.foldRepeat[Float32](iterations, Lowest): (iter, best) =>
          val slot: Int32 = tid + iter * Block
          GIO.branch(
            slot < count, {
              val keyOffset = GIO.eval(keyBase + (first + slot) * shape.kvWidth)
              val dot = GIO.foldRepeat[Float32](shape.headSize, 0.0f): (d, acc) =>
                acc + GIO.read(layout.queries.focus(_.at(queryBase + d))).asFloat32 * GIO.read(layout.keyCache.focus(_.at(keyOffset + d))).asFloat32
              val score = GIO.eval(dot * scale)
              GIO.write(layout.weights.focus(_.at(weightsBase + slot)), score)
              max(best, score)
            },
            best,
          )
        val highest = Reduce.max(localMax, Lowest).total

        val localSum = GIO.foldRepeat[Float32](iterations, 0.0f): (iter, acc) =>
          val slot: Int32 = tid + iter * Block
          GIO.branch(slot < count, acc + exp(GIO.read(layout.weights.focus(_.at(weightsBase + slot))) - highest), acc)
        val norm = GIO.eval(1.0f / Reduce.sum(localSum).total)

        GIO.repeat(iterations): iter =>
          val slot: Int32 = tid + iter * Block
          GIO.when(slot < count):
            val score = GIO.read(layout.weights.focus(_.at(weightsBase + slot)))
            GIO.write(layout.weights.focus(_.at(weightsBase + slot)), exp(score - highest) * norm)

    private def mix(shape: Shape): GProgram[Unit, MixBindings] =
      program(MixBindings(GBuffer(1), GBuffer(1), GBuffer(1), GUniform()), Block): layout =>
        val tid: Int32 = GIO.localInvocationId.x
        val workgroup = GIO.workgroupId
        val firstDim = GIO.eval(workgroup.x * 4)
        val head = workgroup.y
        val row = workgroup.z
        val context = GIO.read(layout.context)
        val maxSeq = GIO.eval(context.maxSeq)
        val (first, count) = visible(context, row, shape.window)
        val iterations = GIO.eval((count + (Block - 1)) / Block)
        val weightsBase = GIO.eval((row * shape.heads + head) * shape.window)
        val valueBase = GIO.eval(((head / shape.group) * shape.headSize + firstDim) * maxSeq + first)

        val local = GIO.foldRepeat[Vec4[Float32]](iterations, Vec4(0.0f, 0.0f, 0.0f, 0.0f)): (iter, acc) =>
          val slot: Int32 = tid + iter * Block
          GIO.branch(
            slot < count, {
              val weight = GIO.read(layout.weights.focus(_.at(weightsBase + slot)))
              def value(offset: Int): Float32 = GIO.read(layout.valueCache.focus(_.at(valueBase + maxSeq * offset + slot))).asFloat32
              Vec4(acc.x + weight * value(0), acc.y + weight * value(1), acc.z + weight * value(2), acc.w + weight * value(3))
            },
            acc,
          )
        val pending = Reduce.sum4(local)
        GIO.when(tid === 0):
          val total = pending.total
          val out = (row * shape.heads + head) * shape.headSize + firstDim
          GIO.write(layout.output.focus(_.at(out)), total.x.asFloat16)
          GIO.write(layout.output.focus(_.at(out + 1)), total.y.asFloat16)
          GIO.write(layout.output.focus(_.at(out + 2)), total.z.asFloat16)
          GIO.write(layout.output.focus(_.at(out + 3)), total.w.asFloat16)

    /** Compiles the three kernels to SPIR-V with their manifests. */
    def kernels(shape: Shape): Vector[ShippedKernel] =
      val one = Size(1)
      val cache = Size.MaxSeq * shape.kvWidth
      val rowKv = Size.Rows * shape.kvWidth
      val rowQ = Size.Rows * (shape.heads * shape.headSize)
      val rowWeights = Size.Rows * (shape.heads * shape.window)
      Vector(
        ShippedKernel.compile(Append, append(shape), (Size((shape.kvWidth + Block - 1) / Block), Size.Rows, one), Seq(rowKv, rowKv, cache, cache, one)),
        ShippedKernel.compile(Weights, weights(shape), (Size(shape.heads), Size.Rows, one), Seq(rowQ, cache, rowWeights, one)),
        ShippedKernel.compile(Mix, mix(shape), (Size(shape.headSize / 4), Size(shape.heads), Size.Rows), Seq(rowWeights, cache, rowQ, one)),
      )

/** Writes a Gemma 3 package: `ExportGemma3 <model.gguf> <out-directory> [full]`.
  *
  * With `full` the package omits the attention kernels and uses the engine's attention over all positions in every layer.
  */
@main def ExportGemma3(model: String, out: String, variant: String*): Unit =
  val gguf = GGUFReader.read(Path.of(model))
  try
    val pkg = Gemma3.build(Hyper.read(gguf), Gemma3.window(gguf), windowed = !variant.contains("full"))
    ModelPackage.write(pkg, Path.of(out))
    val bytes = pkg.kernels.map(_.spirv.length).sum
    println(s"wrote ${pkg.graph.ops.length} ops and ${pkg.kernels.length} kernels ($bytes bytes of SPIR-V) to $out")
  finally gguf.close()
