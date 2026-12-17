package io.computenode.cyfra.llama.graph

import io.computenode.cyfra.core.{Allocation, GExecution, GProgram, Layout}
import io.computenode.cyfra.core.memory.GBinding
import io.computenode.cyfra.dsl.{*, given}
import io.computenode.cyfra.llama.graph.ModelGraph.{Arg, Op, Precision, Storage}
import io.computenode.cyfra.llama.programs.AttentionParams

import java.nio.{ByteBuffer, ByteOrder}
import scala.collection.mutable

/** Bindings of a pipeline whose shape is only known at run time. */
final case class Slots(bindings: IndexedSeq[GBinding[?]])

object Slots:
  given layout: Layout[Slots] with
    def fromBindings(bindings: Seq[GBinding[?]]): Slots = Slots(bindings.toIndexedSeq)
    def toBindings(layout: Slots): Seq[GBinding[?]] = layout.bindings
    def layoutRef: Slots = throw UnsupportedOperationException("Slots has no static shape")

/** One binding a pipeline needs. Slots with the same key refer to the same GPU memory. */
final case class Slot(key: String, kind: Slot.Kind, length: Int, lifetime: Slot.Lifetime)

object Slot:
  enum Kind:
    case Half, Single, Int, Position, Context

    /** A weight matrix in the layout of its format. */
    case Matrix(format: WeightFormat[?])

  enum Lifetime:
    /** Read-only tensor from the weight file. */
    case Weight(tensor: String)

    /** Kept between calls and shared by every pipeline of a session, for example attention caches. */
    case Session

    /** Scratch memory of one pipeline. */
    case Pipeline

  val Tokens = "tokens"
  val Logits = "logits"
  val Position = "position"
  val Context = "context"

/** A model graph lowered to GPU dispatches for a fixed number of rows. */
final case class Pipeline(rows: Int, slots: Vector[Slot], execution: GExecution[Unit, Slots, Slots], dispatches: Int)

/** Lowers a [[ModelGraph]] to kernels. Kernels are cached by their parameters, so layers of equal shape share one compiled shader.
  *
  * `shipped` are the kernels the model brings itself; custom ops refer to them by name. `formats` says how each weight matrix is stored; the kernels
  * that read a matrix are generated for its format.
  */
final class GraphCompiler(
  source: ModelGraph,
  maxSeq: Int,
  shipped: Seq[ShippedKernel] = Nil,
  formats: String => WeightFormat[?] = _ => WeightFormat.F16,
):
  import Slots.layout

  /** The graph that is lowered: the source with chains of element-wise steps merged. */
  val graph: ModelGraph = source.fused

  private val kernels = mutable.Map[Any, GProgram[?, ?]]()
  private val shippedByName = shipped.map(k => k.name -> k).toMap
  private val buffersByName = graph.buffers.map(b => b.name -> b).toMap

  /** Number of distinct shaders built so far. */
  def kernelCount: Int = kernels.size

  private def kernel[S, L](spec: S, tag: String = "")(build: S => GProgram[S, L]): GProgram[S, L] =
    kernels.getOrElseUpdate((spec, tag), build(spec)).asInstanceOf[GProgram[S, L]]

  def compile(rows: Int): Pipeline =
    val slots = mutable.LinkedHashMap[String, Slot]()
    var execution: GExecution[Unit, Slots, Slots] = GExecution[Unit, Slots]()
    var dispatches = 0

    def slot(key: String, kind: Slot.Kind, length: Int, lifetime: Slot.Lifetime): Int =
      slots.get(key) match
        case Some(existing) =>
          require(existing.kind == kind && existing.length == length, s"slot $key is used as $kind[$length] and ${existing.kind}[${existing.length}]")
        case None => slots(key) = Slot(key, kind, length, lifetime)
      slots.keysIterator.indexOf(key)

    def value(id: Int): Int =
      val kind = graph.precision(id) match
        case Precision.Half   => Slot.Kind.Half
        case Precision.Single => Slot.Kind.Single
      slot(s"value:$id", kind, rows * graph.width(id), Slot.Lifetime.Pipeline)

    /** A value for a kernel that only exists for half floats. */
    def half(id: Int, op: String): Int =
      require(graph.precision(id) == Precision.Half, s"$op: value $id is single precision, which this op does not accept")
      value(id)
    def scalars(tensor: String, length: Int): Int = slot(s"weight:$tensor", Slot.Kind.Half, length, Slot.Lifetime.Weight(tensor))
    def matrix(tensor: String, format: WeightFormat[?], weights: Long): Int =
      slot(s"matrix:$tensor", Slot.Kind.Matrix(format), format.length(weights), Slot.Lifetime.Weight(tensor))
    val position = slot(Slot.Position, Slot.Kind.Position, 1, Slot.Lifetime.Session)

    def at[T](index: Int)(slots: Slots): T = slots.bindings(index).asInstanceOf[T]

    def run[S, L: Layout](program: GProgram[S, L], spec: S)(bind: Slots => L): Unit =
      execution = execution.addProgram[S, Unit, L, GProgram[S, L]](program)(_ => spec, bind)
      dispatches += 1

    def rmsNorm[A, B](spec: RmsNormKernel.Spec, in: Int, weight: Int, out: Int)(using a: Element[A], b: Element[B]): Unit =
      val program = kernel(spec, s"${a.precision}>${b.precision}")(RmsNormKernel.build[A, B])
      run(program, spec)(s => RmsNormKernel.Bindings[A, B](at(in)(s), at(weight)(s), at(out)(s)))(using program.summonLayout)

    def embedding[W](spec: EmbeddingKernel.Spec[W], tokens: Int, table: Int, out: Int): Unit =
      val program = kernel(spec)(EmbeddingKernel.build[W])
      run(program, spec)(s => EmbeddingKernel.Bindings[W](at(tokens)(s), at(table)(s), at(out)(s)))(using program.summonLayout)

    def linear[W, B](spec: LinearKernel.Spec[W], weight: Int, bias: Option[Int], in: Int, out: Int)(using b: Element[B]): Unit =
      bias match
        case None =>
          val program = kernel(spec, s"${b.precision}")(LinearKernel.build[W, B])
          run(program, spec)(s => LinearKernel.Bindings[W, B](at(weight)(s), at(in)(s), at(out)(s)))(using program.summonLayout)
        case Some(biasSlot) =>
          val program = kernel(spec, s"${b.precision}+bias")(LinearKernel.buildWithBias[W, B])
          run(program, spec)(s => LinearKernel.BiasBindings[W, B](at(weight)(s), at(biasSlot)(s), at(in)(s), at(out)(s)))(using program.summonLayout)

    graph.ops.zipWithIndex.foreach:
      case (Op.Embedding(table, scale, out), _) =>
        val tokens = slot(Slot.Tokens, Slot.Kind.Int, rows, Slot.Lifetime.Pipeline)
        formats(table) match
          case format: WeightFormat[w] =>
            val spec = EmbeddingKernel.Spec[w](rows, graph.width(out), graph.vocabSize, scale, format)
            embedding(spec, tokens, matrix(table, format, spec.vocab.toLong * spec.dim), half(out, "embedding"))

      case (Op.RmsNorm(in, weight, eps, groupSize, out), _) =>
        require(graph.width(in) % groupSize == 0, s"rmsnorm group $groupSize does not divide width ${graph.width(in)}")
        val spec = RmsNormKernel.Spec(rows * graph.width(in) / groupSize, groupSize, eps)
        rmsNorm(spec, value(in), scalars(weight, groupSize), value(out))(using Element.of(graph.precision(in)), Element.of(graph.precision(out)))

      case (Op.Linear(in, weight, bias, out), _) =>
        val (inWidth, outWidth) = (graph.width(in), graph.width(out))
        formats(weight) match
          case format: WeightFormat[w] =>
            val spec = LinearKernel.Spec[w](rows, inWidth, outWidth, format)
            val w = matrix(weight, format, outWidth.toLong * inWidth)
            linear(spec, w, bias.map(scalars(_, outWidth)), half(in, "linear"), value(out))(using Element.of(graph.precision(out)))

      case (Op.Rope(in, heads, theta, pairing, out), _) =>
        val kernelPairing = pairing match
          case ModelGraph.RopePairing.Adjacent => RopeKernel.Pairing.Adjacent
          case ModelGraph.RopePairing.Halves   => RopeKernel.Pairing.Halves
        val spec = RopeKernel.Spec(rows, heads, graph.width(in) / heads, theta, kernelPairing)
        val (i, o) = (half(in, "rope"), half(out, "rope"))
        run(kernel(spec)(RopeKernel.build), spec)(s => RopeKernel.Bindings(at(i)(s), at(o)(s), at(position)(s)))

      case (Op.Attention(q, k, v, heads, kvHeads, window, out), index) =>
        val shape = AttentionShape(rows, heads, kvHeads, graph.width(q) / heads, maxSeq, window)
        require(graph.width(k) == shape.kvWidth && graph.width(v) == shape.kvWidth, s"attention $index: key/value width must be ${shape.kvWidth}")
        val keyCache = slot(s"state:$index:keys", Slot.Kind.Half, shape.cacheLength, Slot.Lifetime.Session)
        val valueCache = slot(s"state:$index:values", Slot.Kind.Half, shape.cacheLength, Slot.Lifetime.Session)
        val weights = slot(s"attention:$index:weights", Slot.Kind.Single, rows * heads * maxSeq, Slot.Lifetime.Pipeline)
        val (qi, ki, vi, o) = (half(q, "attention"), half(k, "attention"), half(v, "attention"), half(out, "attention"))
        run(kernel(shape, "append")(KvAppendKernel.build), shape): s =>
          KvAppendKernel.Bindings(at(ki)(s), at(vi)(s), at(keyCache)(s), at(valueCache)(s), at(position)(s))
        run(kernel(shape, "weights")(AttentionWeightsKernel.build), shape): s =>
          AttentionWeightsKernel.Bindings(at(qi)(s), at(keyCache)(s), at(weights)(s), at(position)(s))
        run(kernel(shape, "mix")(AttentionMixKernel.build), shape): s =>
          AttentionMixKernel.Bindings(at(weights)(s), at(valueCache)(s), at(o)(s), at(position)(s))

      case (Op.Elementwise(in, formula, out), _) =>
        require(in.forall(graph.width(_) == graph.width(out)), s"element-wise inputs of value $out differ in width")
        val spec = ElementwiseKernel.Spec(rows * graph.width(out), in.map(graph.precision), graph.precision(out), formula)
        val indices = in.map(value) :+ value(out)
        val program = kernel(spec)(ElementwiseKernel.build)
        run(program, spec)(s => ElementwiseKernel.Bindings(indices.map(s.bindings)))(using program.summonLayout)

      case (Op.Logits(in, weight), _) =>
        val width = graph.width(in)
        val last = slot("logits:input", Slot.Kind.Half, width, Slot.Lifetime.Pipeline)
        val i = half(in, "logits")
        val lastSpec = LastRowKernel.Spec(rows, width)
        run(kernel(lastSpec)(LastRowKernel.build), lastSpec)(s => LastRowKernel.Bindings(at(i)(s), at(last)(s)))
        val o = slot(Slot.Logits, Slot.Kind.Single, graph.vocabSize, Slot.Lifetime.Pipeline)
        formats(weight) match
          case format: WeightFormat[w] =>
            val spec = LinearKernel.Spec[w](1, width, graph.vocabSize, format)
            linear(spec, matrix(weight, format, graph.vocabSize.toLong * width), None, last, o)(using Element.single)

      case (Op.Custom(name, args), index) =>
        val kernel = shippedByName.getOrElse(name, throw IllegalArgumentException(s"op $index: the model ships no kernel '$name'"))
        require(
          args.length == kernel.bindings.length,
          s"op $index: kernel '$name' has ${kernel.bindings.length} bindings, got ${args.length} arguments",
        )
        val indices = args
          .zip(kernel.bindings)
          .zipWithIndex
          .map:
            case ((arg, binding), n) =>
              val expected = binding.size(rows, maxSeq)
              def checked(storage: Storage, length: Int): Int =
                require(
                  storage == binding.storage && length == expected,
                  s"op $index: kernel '$name' binding $n is ${binding.storage}[${binding.size}], argument $arg is $storage[$length]",
                )
                length
              arg match
                case Arg.Value(id)      => checked(Storage.Half, rows * graph.width(id)); half(id, s"kernel '$name'")
                case Arg.Context        => checked(Storage.Context, 1); slot(Slot.Context, Slot.Kind.Context, 1, Slot.Lifetime.Session)
                case Arg.Weight(tensor) =>
                  require(!binding.size.perRow && !binding.size.perPosition, s"op $index: weight '$tensor' bound to a binding of variable size")
                  scalars(tensor, checked(Storage.Half, expected))
                case Arg.Buffer(buffer) =>
                  val decl = buffersByName.getOrElse(buffer, throw IllegalArgumentException(s"op $index: undeclared buffer '$buffer'"))
                  val kind = decl.storage match
                    case Storage.Half   => Slot.Kind.Half
                    case Storage.Single => Slot.Kind.Single
                    case _              => Slot.Kind.Int
                  val length = checked(decl.storage, decl.size(rows, maxSeq))
                  slot(s"buffer:$buffer", kind, length, if decl.persistent then Slot.Lifetime.Session else Slot.Lifetime.Pipeline)
        val program =
          kernels.getOrElseUpdate(("shipped", name), ShippedKernel.program(kernel)).asInstanceOf[GProgram[ShippedKernel.Shape, ShippedKernel.Args]]
        run(program, ShippedKernel.Shape(rows, maxSeq))(s => ShippedKernel.Args(indices.map(s.bindings)))(using program.summonLayout)

    Pipeline(rows, slots.values.toVector, execution, dispatches)

/** Weight tensors of a model. */
trait WeightSource:
  def elements(tensor: String): Option[Long]

  /** A tensor as half floats in native byte order, whatever it is stored as. */
  def halfFloats(tensor: String): ByteBuffer

  /** How a matrix is stored. */
  def format(tensor: String): WeightFormat[?] = WeightFormat.F16

  /** A matrix in the layout of its [[format]]. */
  def matrix(tensor: String): ByteBuffer = halfFloats(tensor)

/** Runs a graph incrementally: every call to [[forward]] appends positions and returns the logits of the last one. */
final class GraphSession(graph: ModelGraph, weights: WeightSource, val maxSeq: Int, shipped: Seq[ShippedKernel] = Nil)(using allocation: Allocation):
  import allocation.*
  import Slots.layout

  val compiler = GraphCompiler(graph, maxSeq, shipped, weights.format)
  private val shared = mutable.Map[String, GBinding[?]]()
  private val instances = mutable.Map[Int, (Pipeline, Slots, Map[String, GBinding[?]])]()
  private val positionBytes = ByteBuffer.allocateDirect(8).order(ByteOrder.nativeOrder())
  private val contextBytes = ByteBuffer.allocateDirect(KernelContext.Bytes).order(ByteOrder.nativeOrder())
  private val logitBytes = ByteBuffer.allocateDirect(graph.vocabSize * 4).order(ByteOrder.nativeOrder())
  private var length = 0

  def sequenceLength: Int = length
  def reset(): Unit = length = 0
  def pipelineFor(rows: Int): Pipeline = instance(rows)._1

  private def allocate(slot: Slot): GBinding[?] =
    slot.lifetime match
      case Slot.Lifetime.Weight(tensor) =>
        val actual = weights.elements(tensor).getOrElse(throw IllegalArgumentException(s"weight file has no tensor '$tensor'"))
        def checked(expected: Long): Unit =
          require(actual == expected, s"tensor '$tensor' has $actual elements, the graph expects $expected")
        slot.kind match
          case Slot.Kind.Matrix(format) =>
            require(format.length(actual) == slot.length, s"tensor '$tensor' has $actual elements, the graph expects ${slot.length} of ${format.name}")
            val data = weights.matrix(tensor)
            format match
              case WeightFormat.F16       => GBuffer[RuntimeArray[Vec4[Float16]]](data)
              case _: WeightFormat.Packed => GBuffer[RuntimeArray[Int32]](data)
          case Slot.Kind.Half =>
            checked(slot.length.toLong)
            GBuffer[RuntimeArray[Float16]](weights.halfFloats(tensor))
          case other => throw IllegalArgumentException(s"weights cannot be bound as $other")
      case _ =>
        slot.kind match
          case Slot.Kind.Half      => GBuffer[RuntimeArray[Float16]](slot.length)
          case Slot.Kind.Matrix(_) => throw IllegalArgumentException(s"slot ${slot.key}: a matrix is always a weight")
          case Slot.Kind.Single    => GBuffer[RuntimeArray[Float32]](slot.length)
          case Slot.Kind.Int       => GBuffer[RuntimeArray[Int32]](slot.length)
          case Slot.Kind.Position  => GUniform[AttentionParams](ByteBuffer.allocateDirect(8).order(ByteOrder.nativeOrder()))
          case Slot.Kind.Context   => GUniform[KernelContext](ByteBuffer.allocateDirect(KernelContext.Bytes).order(ByteOrder.nativeOrder()))

  private def instance(rows: Int): (Pipeline, Slots, Map[String, GBinding[?]]) =
    instances.getOrElseUpdate(
      rows, {
        val pipeline = compiler.compile(rows)
        val bindings = pipeline.slots.map: slot =>
          slot.lifetime match
            case Slot.Lifetime.Pipeline => slot.key -> allocate(slot)
            case _                      => slot.key -> shared.getOrElseUpdate(slot.key, allocate(slot))
        (pipeline, Slots(bindings.map(_._2)), bindings.toMap)
      },
    )

  /** Appends `tokens` to the sequence and returns the logits predicted after the last of them. */
  def forward(tokens: Array[Int]): Array[Float] =
    require(tokens.nonEmpty, "no tokens")
    require(length + tokens.length <= maxSeq, s"sequence of ${length + tokens.length} positions exceeds the limit of $maxSeq")
    val (pipeline, slots, byKey) = instance(tokens.length)

    val tokenBytes = ByteBuffer.allocateDirect(tokens.length * 4).order(ByteOrder.nativeOrder())
    tokenBytes.asIntBuffer().put(tokens)
    byKey(Slot.Tokens).write(tokenBytes)
    positionBytes.clear()
    positionBytes.putInt(length + tokens.length).putInt(length).flip()
    byKey(Slot.Position).write(positionBytes)
    byKey
      .get(Slot.Context)
      .foreach: context =>
        contextBytes.clear()
        contextBytes.putInt(length + tokens.length).putInt(length).putInt(tokens.length).putInt(maxSeq).flip()
        context.write(contextBytes)

    pipeline.execution.execute((), slots)

    logitBytes.clear()
    byKey(Slot.Logits).read(logitBytes)
    logitBytes.rewind()
    val logits = new Array[Float](graph.vocabSize)
    logitBytes.asFloatBuffer().get(logits)
    length += tokens.length
    logits

  /** Reads back an intermediate value of the most recent [[forward]] call with `rows` rows, as `[rows, width]`. For debugging. */
  def value(rows: Int, id: Int): Array[Float] =
    val single = graph.precision(id) == Precision.Single
    val bytes = ByteBuffer.allocateDirect(rows * graph.width(id) * (if single then 4 else 2)).order(ByteOrder.nativeOrder())
    instance(rows)._3(s"value:$id").read(bytes)
    bytes.rewind()
    Array.fill(rows * graph.width(id))(if single then bytes.getFloat() else java.lang.Float.float16ToFloat(bytes.getShort()))

  /** Greedy continuation of `prompt`. */
  def generate(prompt: Array[Int], count: Int, onToken: Int => Unit = _ => ()): Array[Int] =
    val out = new Array[Int](count)
    var logits = forward(prompt)
    var i = 0
    while i < count do
      val token = GraphSession.argmax(logits)
      out(i) = token
      onToken(token)
      i += 1
      if i < count then logits = forward(Array(token))
    out

object GraphSession:
  def argmax(values: Array[Float]): Int =
    var best = 0
    var i = 1
    while i < values.length do
      if values(i) > values(best) then best = i
      i += 1
    best
