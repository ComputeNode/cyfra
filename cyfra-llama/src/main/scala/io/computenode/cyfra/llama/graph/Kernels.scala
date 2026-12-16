package io.computenode.cyfra.llama.graph

import io.computenode.cyfra.core.{GProgram, Layout}
import io.computenode.cyfra.core.GProgram.StaticDispatch
import io.computenode.cyfra.core.memory.Focus.*
import io.computenode.cyfra.dsl.{*, given}
import io.computenode.cyfra.llama.programs.AttentionParams

/** Workgroup-wide reductions that do not assume a subgroup size or a subgroup layout.
  *
  * Each subgroup reduces its own values, one elected invocation per subgroup publishes the partial result to shared memory, and after a barrier any
  * invocation can combine the `numSubgroups` partial results. Works for subgroup sizes from 1 to the workgroup size.
  */
object Reduce:
  /** Largest supported workgroup size (one shared slot per subgroup, worst case subgroup size 1). */
  inline val MaxWorkgroup = 128

  final class Pending[T: Value](shared: SharedVariable[SizedArray[T, 128]], zero: T, combine: (T, T) => T):
    /** Combines the published partial results. Valid in every invocation of the workgroup. */
    def total(using GIO): T =
      GIO.foldRepeat[T](GIO.numSubgroups, zero): (i, acc) =>
        combine(acc, GIO.read(shared.focus(_.at(i))))

  private def publish[T: Value](partial: T, zero: T, combine: (T, T) => T)(using GIO): Pending[T] =
    val shared = SharedVariable[SizedArray[T, 128]]()
    val value = GIO.eval(partial)
    GIO.when(GIO.subgroupElect):
      GIO.write(shared.focus(_.at(GIO.subgroupId)), value)
    GIO.barrier
    Pending(shared, zero, combine)

  def sum(local: Float32)(using GIO): Pending[Float32] =
    publish[Float32](GIO.subgroupAdd(local), 0.0f, _ + _)

  def max(local: Float32, lowest: Float)(using GIO): Pending[Float32] =
    publish[Float32](GIO.subgroupMax(local), lowest, (a, b) => io.computenode.cyfra.dsl.max(a, b))

  def sum4(local: Vec4[Float32])(using GIO): Pending[Vec4[Float32]] =
    publish[Vec4[Float32]](
      Vec4(GIO.subgroupAdd(local.x), GIO.subgroupAdd(local.y), GIO.subgroupAdd(local.z), GIO.subgroupAdd(local.w)),
      Vec4(0.0f, 0.0f, 0.0f, 0.0f),
      (a, b) => Vec4(a.x + b.x, a.y + b.y, a.z + b.z, a.w + b.w),
    )

type F16Buf = GBuffer[RuntimeArray[Float16]]
type F16x4Buf = GBuffer[RuntimeArray[Vec4[Float16]]]
type F32Buf = GBuffer[RuntimeArray[Float32]]
type I32Buf = GBuffer[RuntimeArray[Int32]]

private def ceilDiv(a: Int, b: Int): Int = (a + b - 1) / b

/** Token lookup. The table is read through its Vec4 view so that it can share a buffer with a tied output projection. */
object EmbeddingKernel:
  case class Spec(rows: Int, dim: Int, vocab: Int, scale: Float):
    require(dim % 4 == 0, s"embedding width $dim must be divisible by 4")
  case class Bindings(tokens: I32Buf, table: F16x4Buf, output: F16Buf) derives Layout

  def build(spec: Spec): GProgram[Spec, Bindings] =
    val quadsPerRow = spec.dim / 4
    val total = spec.rows * quadsPerRow
    GioProgram[Spec, Bindings](
      layout = s => Bindings(GBuffer(s.rows), GBuffer(s.vocab * s.dim / 4), GBuffer(s.rows * s.dim)),
      dispatch = (_, _) => StaticDispatch((ceilDiv(total, 128), 1, 1)),
      workgroupSize = (128, 1, 1),
    ): layout =>
      val idx = GIO.invocationId
      GIO.when(idx < total):
        val row = idx / quadsPerRow
        val quad = idx % quadsPerRow
        val token = GIO.read(layout.tokens.focus(_.at(row)))
        val value = GIO.read(layout.table.focus(_.at(token * quadsPerRow + quad)))
        val out = idx * 4
        def put(offset: Int, component: Float16): Unit =
          val scaled = if spec.scale == 1.0f then component else (component.asFloat32 * spec.scale).asFloat16
          GIO.write(layout.output.focus(_.at(out + offset)), scaled)
        put(0, value.x); put(1, value.y); put(2, value.z); put(3, value.w)

/** RMS normalisation over consecutive groups of `groupSize` elements, multiplied by a per-element weight of length `groupSize`. */
object RmsNormKernel:
  case class Spec(groups: Int, groupSize: Int, eps: Float)
  case class Bindings(input: F16Buf, weight: F16Buf, output: F16Buf) derives Layout
  private val Block = 128

  def build(spec: Spec): GProgram[Spec, Bindings] =
    val size = spec.groupSize
    val iterations = ceilDiv(size, Block)
    GioProgram[Spec, Bindings](
      layout = s => Bindings(GBuffer(s.groups * s.groupSize), GBuffer(s.groupSize), GBuffer(s.groups * s.groupSize)),
      dispatch = (_, s) => StaticDispatch((s.groups, 1, 1)),
      workgroupSize = (Block, 1, 1),
    ): layout =>
      val tid: Int32 = GIO.localInvocationId.x
      val base = GIO.eval(GIO.workgroupId.x * size)
      val localSquares = GIO.foldRepeat[Float32](iterations, 0.0f): (iter, acc) =>
        val col: Int32 = tid + iter * Block
        GIO.branch(
          col < size, {
            val x = GIO.read(layout.input.focus(_.at(base + col))).asFloat32
            acc + x * x
          },
          acc,
        )
      val sumSquares = Reduce.sum(localSquares).total
      val scale = GIO.eval(1.0f / sqrt(sumSquares / size.toFloat + spec.eps))
      GIO.repeat(iterations): iter =>
        val col: Int32 = tid + iter * Block
        GIO.when(col < size):
          val x = GIO.read(layout.input.focus(_.at(base + col))).asFloat32
          val w = GIO.read(layout.weight.focus(_.at(col))).asFloat32
          GIO.write(layout.output.focus(_.at(base + col)), (x * scale * w).asFloat16)

/** Dense layer `y = W x (+ b)` applied to every row. W is stored row-major as Vec4-packed half floats.
  *
  * A workgroup computes four outputs; its invocations split the input dimension between them and combine through [[Reduce]]. The bounds check in the
  * inner loop is only generated when the input width is not a multiple of the workgroup's stride.
  */
object LinearKernel:
  enum Output:
    case Half, HalfWithBias, Single

  case class Spec(rows: Int, in: Int, out: Int, output: Output):
    require(in % 4 == 0, s"linear input width $in must be divisible by 4")

  case class Bindings(weight: F16x4Buf, input: F16Buf, output: F16Buf) derives Layout
  case class BiasBindings(weight: F16x4Buf, bias: F16Buf, input: F16Buf, output: F16Buf) derives Layout
  case class SingleBindings(weight: F16x4Buf, input: F16Buf, output: F32Buf) derives Layout

  private val Block = 128
  private val UnrollLimit = 32

  private def dispatch(spec: Spec) = StaticDispatch((ceilDiv(spec.out, 4), spec.rows, 1))

  private def body(spec: Spec, weight: F16x4Buf, input: F16Buf)(emit: (Int32, Int32, Float32) => GIO ?=> Unit)(using GIO): Unit =
    val inQuads = spec.in / 4
    val iterations = ceilDiv(inQuads, Block)
    val exact = inQuads % Block == 0
    val aligned = spec.out % 4 == 0
    val tid: Int32 = GIO.localInvocationId.x
    val workgroup = GIO.workgroupId
    val firstOut = GIO.eval(workgroup.x * 4)
    val inputBase = GIO.eval(workgroup.y * spec.in)
    def weightBase(offset: Int): Int32 =
      val outIdx: Int32 =
        if aligned || offset == 0 then firstOut + offset
        else GIO.branch(firstOut + offset < spec.out, firstOut + offset, firstOut)
      GIO.eval(outIdx * inQuads)
    val w0 = weightBase(0)
    val w1 = weightBase(1)
    val w2 = weightBase(2)
    val w3 = weightBase(3)

    val local = GIO.foldRepeat[Vec4[Float32]](iterations, Vec4(0.0f, 0.0f, 0.0f, 0.0f), unroll = iterations <= UnrollLimit): (iter, acc) =>
      val k: Int32 = tid + iter * Block
      def step(using GIO): Vec4[Float32] =
        val i = inputBase + k * 4
        val x = Vec4(
          GIO.read(input.focus(_.at(i))).asFloat32,
          GIO.read(input.focus(_.at(i + 1))).asFloat32,
          GIO.read(input.focus(_.at(i + 2))).asFloat32,
          GIO.read(input.focus(_.at(i + 3))).asFloat32,
        )
        Vec4(
          acc.x + GIO.read(weight.focus(_.at(w0 + k))).asFloat32.dot(x),
          acc.y + GIO.read(weight.focus(_.at(w1 + k))).asFloat32.dot(x),
          acc.z + GIO.read(weight.focus(_.at(w2 + k))).asFloat32.dot(x),
          acc.w + GIO.read(weight.focus(_.at(w3 + k))).asFloat32.dot(x),
        )
      if exact then step else GIO.branch(k < inQuads, step, acc)

    val pending = Reduce.sum4(local)
    GIO.when(tid === 0):
      val total = pending.total
      val row = workgroup.y
      def put(offset: Int, value: Float32): Unit =
        if aligned || offset == 0 then emit(row, firstOut + offset, value)
        else GIO.when(firstOut + offset < spec.out)(emit(row, firstOut + offset, value))
      put(0, total.x); put(1, total.y); put(2, total.z); put(3, total.w)

  def build(spec: Spec): GProgram[Spec, Bindings] =
    require(spec.output == Output.Half)
    GioProgram[Spec, Bindings](
      layout = s => Bindings(GBuffer(s.out * s.in / 4), GBuffer(s.rows * s.in), GBuffer(s.rows * s.out)),
      dispatch = (_, s) => dispatch(s),
      workgroupSize = (Block, 1, 1),
    ): layout =>
      body(spec, layout.weight, layout.input): (row, out, value) =>
        GIO.write(layout.output.focus(_.at(row * spec.out + out)), value.asFloat16)

  def buildWithBias(spec: Spec): GProgram[Spec, BiasBindings] =
    require(spec.output == Output.HalfWithBias)
    GioProgram[Spec, BiasBindings](
      layout = s => BiasBindings(GBuffer(s.out * s.in / 4), GBuffer(s.out), GBuffer(s.rows * s.in), GBuffer(s.rows * s.out)),
      dispatch = (_, s) => dispatch(s),
      workgroupSize = (Block, 1, 1),
    ): layout =>
      body(spec, layout.weight, layout.input): (row, out, value) =>
        val bias = GIO.read(layout.bias.focus(_.at(out))).asFloat32
        GIO.write(layout.output.focus(_.at(row * spec.out + out)), (value + bias).asFloat16)

  def buildSingle(spec: Spec): GProgram[Spec, SingleBindings] =
    require(spec.output == Output.Single)
    GioProgram[Spec, SingleBindings](
      layout = s => SingleBindings(GBuffer(s.out * s.in / 4), GBuffer(s.rows * s.in), GBuffer(s.rows * s.out)),
      dispatch = (_, s) => dispatch(s),
      workgroupSize = (Block, 1, 1),
    ): layout =>
      body(spec, layout.weight, layout.input): (row, out, value) =>
        GIO.write(layout.output.focus(_.at(row * spec.out + out)), value)

/** Rotary position embedding of `[rows, heads, headSize]`. `Adjacent` rotates (x[2i], x[2i+1]); `Halves` rotates (x[i], x[i + headSize/2]). */
object RopeKernel:
  enum Pairing:
    case Adjacent, Halves

  case class Spec(rows: Int, heads: Int, headSize: Int, theta: Float, pairing: Pairing):
    require(headSize % 2 == 0, s"head size $headSize must be even")
  case class Bindings(input: F16Buf, output: F16Buf, position: GUniform[AttentionParams]) derives Layout

  def build(spec: Spec): GProgram[Spec, Bindings] =
    val half = spec.headSize / 2
    val pairsPerRow = spec.heads * half
    val total = spec.rows * pairsPerRow
    val elements = spec.rows * spec.heads * spec.headSize
    GioProgram[Spec, Bindings](
      layout = s => Bindings(GBuffer(elements), GBuffer(elements), GUniform()),
      dispatch = (_, _) => StaticDispatch((ceilDiv(total, 128), 1, 1)),
      workgroupSize = (128, 1, 1),
    ): layout =>
      val idx = GIO.invocationId
      GIO.when(idx < total):
        val row = idx / pairsPerRow
        val inRow = idx % pairsPerRow
        val head = inRow / half
        val d = inRow % half
        val position = GIO.read(layout.position).startPos + row
        val angle = position.asFloat * pow(Float32(spec.theta), d.asFloat * (-2.0f / spec.headSize))
        val c = cos(angle)
        val s = sin(angle)
        val headBase = (row * spec.heads + head) * spec.headSize
        val (i0: Int32, i1: Int32) = spec.pairing match
          case Pairing.Adjacent => (headBase + d * 2, headBase + d * 2 + 1)
          case Pairing.Halves   => (headBase + d, headBase + d + half)
        val x0 = GIO.read(layout.input.focus(_.at(i0))).asFloat32
        val x1 = GIO.read(layout.input.focus(_.at(i1))).asFloat32
        GIO.write(layout.output.focus(_.at(i0)), (x0 * c - x1 * s).asFloat16)
        GIO.write(layout.output.focus(_.at(i1)), (x0 * s + x1 * c).asFloat16)

/** Shapes shared by the attention kernels. The engine owns both caches.
  *
  * Key cache layout: `[position][kvHead][dim]`. Value cache layout: `[kvHead][dim][position]`, so that invocations walking over positions read
  * consecutive memory.
  */
case class AttentionShape(rows: Int, heads: Int, kvHeads: Int, headSize: Int, maxSeq: Int):
  require(heads % kvHeads == 0, s"heads $heads must be a multiple of kvHeads $kvHeads")
  require(headSize % 4 == 0, s"head size $headSize must be divisible by 4")
  def group: Int = heads / kvHeads
  def kvWidth: Int = kvHeads * headSize
  def cacheLength: Int = maxSeq * kvWidth

/** Appends the keys and values of the current rows to the caches. */
object KvAppendKernel:
  case class Bindings(keys: F16Buf, values: F16Buf, keyCache: F16Buf, valueCache: F16Buf, position: GUniform[AttentionParams]) derives Layout

  def build(shape: AttentionShape): GProgram[AttentionShape, Bindings] =
    val total = shape.rows * shape.kvWidth
    GioProgram[AttentionShape, Bindings](
      layout = s => Bindings(GBuffer(s.rows * s.kvWidth), GBuffer(s.rows * s.kvWidth), GBuffer(s.cacheLength), GBuffer(s.cacheLength), GUniform()),
      dispatch = (_, _) => StaticDispatch((ceilDiv(total, 128), 1, 1)),
      workgroupSize = (128, 1, 1),
    ): layout =>
      val idx = GIO.invocationId
      GIO.when(idx < total):
        val row = idx / shape.kvWidth
        val inRow = idx % shape.kvWidth
        val position = GIO.read(layout.position).startPos + row
        GIO.write(layout.keyCache.focus(_.at(position * shape.kvWidth + inRow)), GIO.read(layout.keys.focus(_.at(idx))))
        GIO.write(layout.valueCache.focus(_.at(inRow * shape.maxSeq + position)), GIO.read(layout.values.focus(_.at(idx))))

/** Causal attention weights: scaled dot products against the key cache followed by softmax, written as `[rows, heads, maxSeq]`.
  *
  * Only positions below the current sequence length are visited; masked positions inside that range are written as zero.
  */
object AttentionWeightsKernel:
  case class Bindings(queries: F16Buf, keyCache: F16Buf, weights: F32Buf, position: GUniform[AttentionParams]) derives Layout
  private val Block = 64
  private val Lowest = -1.0e30f

  def build(shape: AttentionShape): GProgram[AttentionShape, Bindings] =
    val scale = 1.0f / math.sqrt(shape.headSize).toFloat
    GioProgram[AttentionShape, Bindings](
      layout = s => Bindings(GBuffer(s.rows * s.heads * s.headSize), GBuffer(s.cacheLength), GBuffer(s.rows * s.heads * s.maxSeq), GUniform()),
      dispatch = (_, s) => StaticDispatch((s.heads, s.rows, 1)),
      workgroupSize = (Block, 1, 1),
    ): layout =>
      val tid: Int32 = GIO.localInvocationId.x
      val head = GIO.workgroupId.x
      val row = GIO.workgroupId.y
      val position = GIO.read(layout.position)
      val seqLen = GIO.eval(position.seqLen)
      val queryPosition = GIO.eval(position.startPos + row)
      val iterations = GIO.eval((seqLen + (Block - 1)) / Block)
      val queryBase = GIO.eval((row * shape.heads + head) * shape.headSize)
      val keyBase = GIO.eval((head / shape.group) * shape.headSize)
      val weightsBase = GIO.eval((row * shape.heads + head) * shape.maxSeq)

      val localMax = GIO.foldRepeat[Float32](iterations, Lowest): (iter, best) =>
        val key: Int32 = tid + iter * Block
        GIO.branch(
          key <= queryPosition && key < seqLen, {
            val keyOffset = GIO.eval(keyBase + key * shape.kvWidth)
            val dot = GIO.foldRepeat[Float32](shape.headSize, 0.0f, unroll = true): (d, acc) =>
              acc + GIO.read(layout.queries.focus(_.at(queryBase + d))).asFloat32 * GIO.read(layout.keyCache.focus(_.at(keyOffset + d))).asFloat32
            val score = GIO.eval(dot * scale)
            GIO.write(layout.weights.focus(_.at(weightsBase + key)), score)
            max(best, score)
          },
          best,
        )
      val highest = Reduce.max(localMax, Lowest).total

      val localSum = GIO.foldRepeat[Float32](iterations, 0.0f): (iter, acc) =>
        val key: Int32 = tid + iter * Block
        GIO.branch(key <= queryPosition && key < seqLen, acc + exp(GIO.read(layout.weights.focus(_.at(weightsBase + key))) - highest), acc)
      val norm = GIO.eval(1.0f / Reduce.sum(localSum).total)

      GIO.repeat(iterations): iter =>
        val key: Int32 = tid + iter * Block
        GIO.when(key < seqLen):
          val weight = GIO.branch(key <= queryPosition, exp(GIO.read(layout.weights.focus(_.at(weightsBase + key))) - highest) * norm, Float32(0.0f))
          GIO.write(layout.weights.focus(_.at(weightsBase + key)), weight)

/** Weighted sum of cached values: `out[row, head, d] = sum over positions of weights[row, head, p] * value[head / group, d, p]`. */
object AttentionMixKernel:
  case class Bindings(weights: F32Buf, valueCache: F16Buf, output: F16Buf, position: GUniform[AttentionParams]) derives Layout
  private val Block = 128

  def build(shape: AttentionShape): GProgram[AttentionShape, Bindings] =
    GioProgram[AttentionShape, Bindings](
      layout = s => Bindings(GBuffer(s.rows * s.heads * s.maxSeq), GBuffer(s.cacheLength), GBuffer(s.rows * s.heads * s.headSize), GUniform()),
      dispatch = (_, s) => StaticDispatch((s.headSize / 4, s.heads, s.rows)),
      workgroupSize = (Block, 1, 1),
    ): layout =>
      val tid: Int32 = GIO.localInvocationId.x
      val workgroup = GIO.workgroupId
      val firstDim = GIO.eval(workgroup.x * 4)
      val head = workgroup.y
      val row = workgroup.z
      val seqLen = GIO.eval(GIO.read(layout.position).seqLen)
      val iterations = GIO.eval((seqLen + (Block - 1)) / Block)
      val weightsBase = GIO.eval((row * shape.heads + head) * shape.maxSeq)
      val valueBase = GIO.eval(((head / shape.group) * shape.headSize + firstDim) * shape.maxSeq)

      val local = GIO.foldRepeat[Vec4[Float32]](iterations, Vec4(0.0f, 0.0f, 0.0f, 0.0f)): (iter, acc) =>
        val key: Int32 = tid + iter * Block
        GIO.branch(
          key < seqLen, {
            val weight = GIO.read(layout.weights.focus(_.at(weightsBase + key)))
            def value(offset: Int): Float32 = GIO.read(layout.valueCache.focus(_.at(valueBase + offset * shape.maxSeq + key))).asFloat32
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

/** Element-wise kernels over two inputs. */
object BinaryKernel:
  enum Function:
    /** a + b */
    case Add

    /** silu(a) * b */
    case SiluGate

    /** gelu(a) * b, tanh approximation */
    case GeluGate

  case class Spec(elements: Int, function: Function)
  case class Bindings(a: F16Buf, b: F16Buf, output: F16Buf) derives Layout

  def build(spec: Spec): GProgram[Spec, Bindings] =
    GioProgram[Spec, Bindings](
      layout = s => Bindings(GBuffer(s.elements), GBuffer(s.elements), GBuffer(s.elements)),
      dispatch = (_, s) => StaticDispatch((ceilDiv(s.elements, 128), 1, 1)),
      workgroupSize = (128, 1, 1),
    ): layout =>
      val idx = GIO.invocationId
      GIO.when(idx < spec.elements):
        val a = GIO.read(layout.a.focus(_.at(idx))).asFloat32
        val b = GIO.read(layout.b.focus(_.at(idx))).asFloat32
        val result: Float32 = spec.function match
          case Function.Add      => a + b
          case Function.SiluGate => a / (1.0f + exp(-a)) * b
          case Function.GeluGate =>
            val inner = 0.7978845608f * (a + 0.044715f * a * a * a)
            val e = exp(inner * 2.0f)
            // tanh(x) = 1 - 2 / (exp(2x) + 1), which stays finite when exp overflows
            0.5f * a * (2.0f - 2.0f / (e + 1.0f)) * b
        GIO.write(layout.output.focus(_.at(idx)), result.asFloat16)

/** Copies the last of `rows` rows. */
object LastRowKernel:
  case class Spec(rows: Int, dim: Int)
  case class Bindings(input: F16Buf, output: F16Buf) derives Layout

  def build(spec: Spec): GProgram[Spec, Bindings] =
    GioProgram[Spec, Bindings](
      layout = s => Bindings(GBuffer(s.rows * s.dim), GBuffer(s.dim)),
      dispatch = (_, s) => StaticDispatch((ceilDiv(s.dim, 128), 1, 1)),
      workgroupSize = (128, 1, 1),
    ): layout =>
      val idx = GIO.invocationId
      GIO.when(idx < spec.dim):
        GIO.write(layout.output.focus(_.at(idx)), GIO.read(layout.input.focus(_.at((spec.rows - 1) * spec.dim + idx))))
