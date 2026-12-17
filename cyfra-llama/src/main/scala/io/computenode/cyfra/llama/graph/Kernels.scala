package io.computenode.cyfra.llama.graph

import io.computenode.cyfra.core.{GProgram, Layout}
import io.computenode.cyfra.core.GProgram.{InitProgramLayout, StaticDispatch}
import io.computenode.cyfra.core.memory.{BufferRef, GBinding}
import io.computenode.cyfra.core.memory.Focus.*
import io.computenode.cyfra.llama.graph.ModelGraph.Precision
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

/** A float type that tensor data can be stored as. Kernels compute in single precision and are generic in how their operands are stored. */
sealed trait Element[T]:
  def precision: Precision
  def value: Value[T]
  def load(stored: T): Float32
  def store(computed: Float32): T

object Element:
  given half: Element[Float16] with
    val precision: Precision = Precision.Half
    val value: Value[Float16] = summon
    def load(stored: Float16): Float32 = stored.asFloat32
    def store(computed: Float32): Float16 = computed.asFloat16

  given single: Element[Float32] with
    val precision: Precision = Precision.Single
    val value: Value[Float32] = summon
    def load(stored: Float32): Float32 = stored
    def store(computed: Float32): Float32 = computed

  def of(precision: Precision): Element[?] = precision match
    case Precision.Half   => half
    case Precision.Single => single

/** Token lookup: row `token` of the table, times `scale`.
  *
  * Generic in how the table is stored. An invocation decodes one chunk of the row; a table of half floats is read through its Vec4 view, so a tied
  * output projection can bind the same buffer.
  */
object EmbeddingKernel:
  case class Spec[W](rows: Int, dim: Int, vocab: Int, scale: Float, format: WeightFormat[W]):
    require(dim % format.rowMultiple == 0, s"embedding width $dim must be a multiple of ${format.rowMultiple} for ${format.name} weights")
    def tableLength: Int = format.length(vocab.toLong * dim)
  case class Bindings[W](tokens: I32Buf, table: GBuffer[RuntimeArray[W]], output: F16Buf)

  def build[W](spec: Spec[W]): GProgram[Spec[W], Bindings[W]] =
    val format = spec.format
    given Value[W] = format.value
    given Layout[Bindings[W]] = Layout.derived
    val chunksPerRow = spec.dim / format.chunk
    val total = spec.rows * chunksPerRow
    GioProgram[Spec[W], Bindings[W]](
      layout = s => Bindings(GBuffer(s.rows), GBuffer(s.tableLength), GBuffer(s.rows * s.dim)),
      dispatch = (_, _) => StaticDispatch((ceilDiv(total, 128), 1, 1)),
      workgroupSize = (128, 1, 1),
    ): layout =>
      val idx = GIO.invocationId
      GIO.when(idx < total):
        val row = idx / chunksPerRow
        val chunk = idx % chunksPerRow
        val token = GIO.read(layout.tokens.focus(_.at(row)))
        val out = GIO.eval(idx * format.chunk)
        val quads = format
          .decode(layout.table, token * chunksPerRow + chunk)
          .flatMap: group =>
            group.quads.map: codes =>
              val scaled = group.scale.fold(codes)(codes * _)
              group.offset.fold(scaled)(offset => scaled + Vec4(offset, offset, offset, offset))
        quads.zipWithIndex.foreach: (weights, quad) =>
          val value = GIO.eval(if spec.scale == 1.0f then weights else weights * Float32(spec.scale))
          def put(offset: Int, component: Float32): Unit =
            GIO.write(layout.output.focus(_.at(out + (4 * quad + offset))), component.asFloat16)
          put(0, value.x); put(1, value.y); put(2, value.z); put(3, value.w)

/** RMS normalisation over consecutive groups of `groupSize` elements, multiplied by a per-element weight of length `groupSize`.
  *
  * Generic in how input and output are stored: `build[Float32, Float16]` reads single precision and writes half floats. The bindings carry the
  * element types, so connecting a buffer of the wrong type does not compile.
  */
object RmsNormKernel:
  case class Spec(groups: Int, groupSize: Int, eps: Float)
  case class Bindings[A, B](input: GBuffer[RuntimeArray[A]], weight: F16Buf, output: GBuffer[RuntimeArray[B]])
  private val Block = 128

  def build[A, B](spec: Spec)(using a: Element[A], b: Element[B]): GProgram[Spec, Bindings[A, B]] =
    given Value[A] = a.value
    given Value[B] = b.value
    given Layout[Bindings[A, B]] = Layout.derived
    val size = spec.groupSize
    val iterations = ceilDiv(size, Block)
    GioProgram[Spec, Bindings[A, B]](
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
            val x = a.load(GIO.read(layout.input.focus(_.at(base + col))))
            acc + x * x
          },
          acc,
        )
      val sumSquares = Reduce.sum(localSquares).total
      val scale = GIO.eval(1.0f / sqrt(sumSquares / size.toFloat + spec.eps))
      GIO.repeat(iterations): iter =>
        val col: Int32 = tid + iter * Block
        GIO.when(col < size):
          val x = a.load(GIO.read(layout.input.focus(_.at(base + col))))
          val w = GIO.read(layout.weight.focus(_.at(col))).asFloat32
          GIO.write(layout.output.focus(_.at(base + col)), b.store(x * scale * w))

/** Dense layer `y = W x (+ b)` applied to every row.
  *
  * Generic in how W is stored ([[WeightFormat]]) and in how the result is stored ([[Element]]). A workgroup computes four outputs; its invocations
  * split the input dimension into the format's chunks and combine through [[Reduce]]. Per chunk the kernel uses the format's structure: a group of
  * weights `scale * code + offset` contributes `scale * dot(codes, x) + offset * sum(x)`, and `sum(x)` is shared by the four outputs.
  *
  * The bounds check in the inner loop is only generated when the number of chunks is not a multiple of the workgroup size.
  */
object LinearKernel:
  case class Spec[W](rows: Int, in: Int, out: Int, format: WeightFormat[W]):
    require(in % format.rowMultiple == 0, s"linear input width $in must be a multiple of ${format.rowMultiple} for ${format.name} weights")
    def chunks: Int = in / format.chunk
    def weightLength: Int = format.length(out.toLong * in)

    /** Invocations per workgroup: enough for one pass over a row where that is possible. */
    def block: Int = math.min(Reduce.MaxWorkgroup, math.max(32, Integer.highestOneBit(chunks - 1) * 2))

  case class Bindings[W, B](weight: GBuffer[RuntimeArray[W]], input: F16Buf, output: GBuffer[RuntimeArray[B]])
  case class BiasBindings[W, B](weight: GBuffer[RuntimeArray[W]], bias: F16Buf, input: F16Buf, output: GBuffer[RuntimeArray[B]])

  private val UnrollLimit = 32

  private def dispatch(spec: Spec[?]) = StaticDispatch((ceilDiv(spec.out, 4), spec.rows, 1))

  private def body[W](spec: Spec[W], weight: GBuffer[RuntimeArray[W]], input: F16Buf)(emit: (Int32, Int32, Float32) => GIO ?=> Unit)(using
    GIO,
  ): Unit =
    val format = spec.format
    val (chunks, block) = (spec.chunks, spec.block)
    val iterations = ceilDiv(chunks, block)
    val exact = chunks % block == 0
    val aligned = spec.out % 4 == 0
    val tid: Int32 = GIO.localInvocationId.x
    val workgroup = GIO.workgroupId
    val firstOut = GIO.eval(workgroup.x * 4)
    val inputBase = GIO.eval(workgroup.y * spec.in)
    // number of the first chunk of each of the four weight rows
    val rowStart = Vector.tabulate(4): offset =>
      val outIdx: Int32 =
        if aligned || offset == 0 then firstOut + offset
        else GIO.branch(firstOut + offset < spec.out, firstOut + offset, firstOut)
      GIO.eval(outIdx * chunks)
    val ones: Vec4[Float32] = Vec4(1.0f, 1.0f, 1.0f, 1.0f)

    val local = GIO.foldRepeat[Vec4[Float32]](iterations, Vec4(0.0f, 0.0f, 0.0f, 0.0f), unroll = iterations <= UnrollLimit): (iter, acc) =>
      val k: Int32 = tid + iter * block
      def step(using GIO): Vec4[Float32] =
        val first = GIO.eval(inputBase + k * format.chunk)
        val x = Vector.tabulate(format.chunk / 4): quad =>
          def at(offset: Int): Float32 = GIO.read(input.focus(_.at(first + (4 * quad + offset)))).asFloat32
          GIO.eval(Vec4(at(0), at(1), at(2), at(3)))
        val sums = scala.collection.mutable.Map[(Int, Int), Float32]()
        def sum(from: Int, count: Int): Float32 =
          sums.getOrElseUpdate((from, count), GIO.eval(x.slice(from, from + count).map(_.dot(ones)).reduce(_ + _)))
        def dot(row: Int32): Float32 =
          var from = 0
          format
            .decode(weight, row + k)
            .map: group =>
              val start = from
              from += group.quads.length
              val codes = group.quads.zipWithIndex.map((quad, i) => quad.dot(x(start + i))).reduce(_ + _)
              val scaled = group.scale.fold(codes)(_ * codes)
              group.offset.fold(scaled)(offset => scaled + offset * sum(start, group.quads.length))
            .reduce(_ + _)
        Vec4(acc.x + dot(rowStart(0)), acc.y + dot(rowStart(1)), acc.z + dot(rowStart(2)), acc.w + dot(rowStart(3)))
      if exact then step else GIO.branch(k < chunks, step, acc)

    val pending = Reduce.sum4(local)
    GIO.when(tid === 0):
      val total = pending.total
      val row = workgroup.y
      def put(offset: Int, value: Float32): Unit =
        if aligned || offset == 0 then emit(row, firstOut + offset, value)
        else GIO.when(firstOut + offset < spec.out)(emit(row, firstOut + offset, value))
      put(0, total.x); put(1, total.y); put(2, total.z); put(3, total.w)

  def build[W, B](spec: Spec[W])(using b: Element[B]): GProgram[Spec[W], Bindings[W, B]] =
    given Value[W] = spec.format.value
    given Value[B] = b.value
    given Layout[Bindings[W, B]] = Layout.derived
    GioProgram[Spec[W], Bindings[W, B]](
      layout = s => Bindings(GBuffer(s.weightLength), GBuffer(s.rows * s.in), GBuffer(s.rows * s.out)),
      dispatch = (_, s) => dispatch(s),
      workgroupSize = (spec.block, 1, 1),
    ): layout =>
      body(spec, layout.weight, layout.input): (row, out, value) =>
        GIO.write(layout.output.focus(_.at(row * spec.out + out)), b.store(value))

  def buildWithBias[W, B](spec: Spec[W])(using b: Element[B]): GProgram[Spec[W], BiasBindings[W, B]] =
    given Value[W] = spec.format.value
    given Value[B] = b.value
    given Layout[BiasBindings[W, B]] = Layout.derived
    GioProgram[Spec[W], BiasBindings[W, B]](
      layout = s => BiasBindings(GBuffer(s.weightLength), GBuffer(s.out), GBuffer(s.rows * s.in), GBuffer(s.rows * s.out)),
      dispatch = (_, s) => dispatch(s),
      workgroupSize = (spec.block, 1, 1),
    ): layout =>
      body(spec, layout.weight, layout.input): (row, out, value) =>
        val bias = GIO.read(layout.bias.focus(_.at(out))).asFloat32
        GIO.write(layout.output.focus(_.at(row * spec.out + out)), b.store(value + bias))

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
case class AttentionShape(rows: Int, heads: Int, kvHeads: Int, headSize: Int, maxSeq: Int, window: Int = 0):
  require(heads % kvHeads == 0, s"heads $heads must be a multiple of kvHeads $kvHeads")
  require(headSize % 4 == 0, s"head size $headSize must be divisible by 4")
  def group: Int = heads / kvHeads
  def kvWidth: Int = kvHeads * headSize
  def cacheLength: Int = maxSeq * kvWidth

  /** Whether the query at `query` attends to the key at `key`: causal, and within the last `window` positions if there is a window. The window is
    * decided when the kernel is generated, so a model without one pays nothing for it.
    */
  def visible(key: Int32, query: Int32): Bool =
    if window > 0 then key <= query && key > query - window else key <= query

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

/** Attention weights: scaled dot products against the visible part of the key cache followed by softmax, written as `[rows, heads, maxSeq]`.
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
          shape.visible(key, queryPosition) && key < seqLen, {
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
        GIO.branch(
          shape.visible(key, queryPosition) && key < seqLen,
          acc + exp(GIO.read(layout.weights.focus(_.at(weightsBase + key))) - highest),
          acc,
        )
      val norm = GIO.eval(1.0f / Reduce.sum(localSum).total)

      GIO.repeat(iterations): iter =>
        val key: Int32 = tid + iter * Block
        GIO.when(key < seqLen):
          val weight =
            GIO.branch(shape.visible(key, queryPosition), exp(GIO.read(layout.weights.focus(_.at(weightsBase + key))) - highest) * norm, Float32(0.0f))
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

/** `output[i] = formula(inputs(0)[i], inputs(1)[i], ...)` for any number of inputs, each stored as half or single precision.
  *
  * One generator covers every element-wise step of a model: residual additions, gated activations, scaling, and whatever a formula can express. Two
  * specs with equal formulas are equal, so they share one compiled shader.
  */
object ElementwiseKernel:
  case class Spec(elements: Int, inputs: Vector[Precision], output: Precision, formula: Formula):
    require(formula.arity <= inputs.length, s"formula $formula refers to ${formula.arity} inputs, ${inputs.length} given")

  /** Inputs in order, then the output. The number of bindings depends on the spec, so they are not a case class. */
  final case class Bindings(bindings: IndexedSeq[GBinding[?]])

  private def read(precision: Precision, binding: GBinding[?], index: Int32)(using GIO): Float32 = precision match
    case Precision.Half   => GIO.read(binding.asInstanceOf[F16Buf].focus(_.at(index))).asFloat32
    case Precision.Single => GIO.read(binding.asInstanceOf[F32Buf].focus(_.at(index)))

  private def write(precision: Precision, binding: GBinding[?], index: Int32, value: Float32)(using GIO): Unit = precision match
    case Precision.Half   => GIO.write(binding.asInstanceOf[F16Buf].focus(_.at(index)), value.asFloat16)
    case Precision.Single => GIO.write(binding.asInstanceOf[F32Buf].focus(_.at(index)), value)

  def build(spec: Spec): GProgram[Spec, Bindings] =
    val precisions = spec.inputs :+ spec.output
    given Layout[Bindings] with
      def fromBindings(bindings: Seq[GBinding[?]]): Bindings = Bindings(bindings.toIndexedSeq)
      def toBindings(layout: Bindings): Seq[GBinding[?]] = layout.bindings
      val layoutRef: Bindings = Bindings(precisions.zipWithIndex.map:
        case (Precision.Half, index)   => BufferRef[RuntimeArray[Float16]](index)
        case (Precision.Single, index) => BufferRef[RuntimeArray[Float32]](index))
    def declare(elements: Int)(using InitProgramLayout): Bindings =
      Bindings(precisions.map:
        case Precision.Half   => GBuffer[RuntimeArray[Float16]](elements)
        case Precision.Single => GBuffer[RuntimeArray[Float32]](elements))
    GioProgram[Spec, Bindings](
      layout = s => declare(s.elements),
      dispatch = (_, s) => StaticDispatch((ceilDiv(s.elements, 128), 1, 1)),
      workgroupSize = (128, 1, 1),
    ): layout =>
      val idx = GIO.invocationId
      GIO.when(idx < spec.elements):
        val inputs = spec.inputs.indices.map(i => read(spec.inputs(i), layout.bindings(i), idx))
        write(spec.output, layout.bindings.last, idx, spec.formula.emit(inputs))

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
