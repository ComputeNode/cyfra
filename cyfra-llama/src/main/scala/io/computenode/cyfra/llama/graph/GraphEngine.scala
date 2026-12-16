package io.computenode.cyfra.llama.graph

import io.computenode.cyfra.core.{Allocation, GExecution, GProgram, Layout}
import io.computenode.cyfra.core.memory.GBinding
import io.computenode.cyfra.dsl.{*, given}
import io.computenode.cyfra.llama.graph.ModelGraph.{Arg, Op, Storage}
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
    case Half, HalfQuads, Single, Int, Position, Context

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
  * `shipped` are the kernels the model brings itself; custom ops refer to them by name.
  */
final class GraphCompiler(graph: ModelGraph, maxSeq: Int, shipped: Seq[ShippedKernel] = Nil):
  import Slots.layout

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

    def value(id: Int): Int = slot(s"value:$id", Slot.Kind.Half, rows * graph.width(id), Slot.Lifetime.Pipeline)
    def scalars(tensor: String, length: Int): Int = slot(s"weight:$tensor", Slot.Kind.Half, length, Slot.Lifetime.Weight(tensor))
    def quads(tensor: String, length: Int): Int = slot(s"weight4:$tensor", Slot.Kind.HalfQuads, length / 4, Slot.Lifetime.Weight(tensor))
    val position = slot(Slot.Position, Slot.Kind.Position, 1, Slot.Lifetime.Session)

    def at[T](index: Int)(slots: Slots): T = slots.bindings(index).asInstanceOf[T]

    def run[S, L: Layout](program: GProgram[S, L], spec: S)(bind: Slots => L): Unit =
      execution = execution.addProgram[S, Unit, L, GProgram[S, L]](program)(_ => spec, bind)
      dispatches += 1

    def binary(function: BinaryKernel.Function, a: Int, b: Int, out: Int): Unit =
      val spec = BinaryKernel.Spec(rows * graph.width(out), function)
      val (ai, bi, o) = (value(a), value(b), value(out))
      run(kernel(spec)(BinaryKernel.build), spec)(s => BinaryKernel.Bindings(at(ai)(s), at(bi)(s), at(o)(s)))

    graph.ops.zipWithIndex.foreach:
      case (Op.Embedding(table, scale, out), _) =>
        val spec = EmbeddingKernel.Spec(rows, graph.width(out), graph.vocabSize, scale)
        val (t, w, o) = (slot(Slot.Tokens, Slot.Kind.Int, rows, Slot.Lifetime.Pipeline), quads(table, spec.vocab * spec.dim), value(out))
        run(kernel(spec)(EmbeddingKernel.build), spec)(s => EmbeddingKernel.Bindings(at(t)(s), at(w)(s), at(o)(s)))

      case (Op.RmsNorm(in, weight, eps, groupSize, out), _) =>
        require(graph.width(in) % groupSize == 0, s"rmsnorm group $groupSize does not divide width ${graph.width(in)}")
        val spec = RmsNormKernel.Spec(rows * graph.width(in) / groupSize, groupSize, eps)
        val (i, w, o) = (value(in), scalars(weight, groupSize), value(out))
        run(kernel(spec)(RmsNormKernel.build), spec)(s => RmsNormKernel.Bindings(at(i)(s), at(w)(s), at(o)(s)))

      case (Op.Linear(in, weight, bias, out), _) =>
        val (inWidth, outWidth) = (graph.width(in), graph.width(out))
        val (w, i, o) = (quads(weight, outWidth * inWidth), value(in), value(out))
        bias match
          case None =>
            val spec = LinearKernel.Spec(rows, inWidth, outWidth, LinearKernel.Output.Half)
            run(kernel(spec)(LinearKernel.build), spec)(s => LinearKernel.Bindings(at(w)(s), at(i)(s), at(o)(s)))
          case Some(tensor) =>
            val spec = LinearKernel.Spec(rows, inWidth, outWidth, LinearKernel.Output.HalfWithBias)
            val b = scalars(tensor, outWidth)
            run(kernel(spec)(LinearKernel.buildWithBias), spec)(s => LinearKernel.BiasBindings(at(w)(s), at(b)(s), at(i)(s), at(o)(s)))

      case (Op.Rope(in, heads, theta, pairing, out), _) =>
        val kernelPairing = pairing match
          case ModelGraph.RopePairing.Adjacent => RopeKernel.Pairing.Adjacent
          case ModelGraph.RopePairing.Halves   => RopeKernel.Pairing.Halves
        val spec = RopeKernel.Spec(rows, heads, graph.width(in) / heads, theta, kernelPairing)
        val (i, o) = (value(in), value(out))
        run(kernel(spec)(RopeKernel.build), spec)(s => RopeKernel.Bindings(at(i)(s), at(o)(s), at(position)(s)))

      case (Op.Attention(q, k, v, heads, kvHeads, out), index) =>
        val shape = AttentionShape(rows, heads, kvHeads, graph.width(q) / heads, maxSeq)
        require(graph.width(k) == shape.kvWidth && graph.width(v) == shape.kvWidth, s"attention $index: key/value width must be ${shape.kvWidth}")
        val keyCache = slot(s"state:$index:keys", Slot.Kind.Half, shape.cacheLength, Slot.Lifetime.Session)
        val valueCache = slot(s"state:$index:values", Slot.Kind.Half, shape.cacheLength, Slot.Lifetime.Session)
        val weights = slot(s"attention:$index:weights", Slot.Kind.Single, rows * heads * maxSeq, Slot.Lifetime.Pipeline)
        val (qi, ki, vi, o) = (value(q), value(k), value(v), value(out))
        run(kernel(shape, "append")(KvAppendKernel.build), shape): s =>
          KvAppendKernel.Bindings(at(ki)(s), at(vi)(s), at(keyCache)(s), at(valueCache)(s), at(position)(s))
        run(kernel(shape, "weights")(AttentionWeightsKernel.build), shape): s =>
          AttentionWeightsKernel.Bindings(at(qi)(s), at(keyCache)(s), at(weights)(s), at(position)(s))
        run(kernel(shape, "mix")(AttentionMixKernel.build), shape): s =>
          AttentionMixKernel.Bindings(at(weights)(s), at(valueCache)(s), at(o)(s), at(position)(s))

      case (Op.Add(a, b, out), _) =>
        binary(BinaryKernel.Function.Add, a, b, out)

      case (Op.Gated(gate, up, activation, out), _) =>
        val function = activation match
          case ModelGraph.Activation.Silu => BinaryKernel.Function.SiluGate
          case ModelGraph.Activation.Gelu => BinaryKernel.Function.GeluGate
        binary(function, gate, up, out)

      case (Op.Logits(in, weight), _) =>
        val width = graph.width(in)
        val last = slot("logits:input", Slot.Kind.Half, width, Slot.Lifetime.Pipeline)
        val i = value(in)
        val lastSpec = LastRowKernel.Spec(rows, width)
        run(kernel(lastSpec)(LastRowKernel.build), lastSpec)(s => LastRowKernel.Bindings(at(i)(s), at(last)(s)))
        val spec = LinearKernel.Spec(1, width, graph.vocabSize, LinearKernel.Output.Single)
        val (w, o) = (quads(weight, graph.vocabSize * width), slot(Slot.Logits, Slot.Kind.Single, graph.vocabSize, Slot.Lifetime.Pipeline))
        run(kernel(spec)(LinearKernel.buildSingle), spec)(s => LinearKernel.SingleBindings(at(w)(s), at(last)(s), at(o)(s)))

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
                case Arg.Value(id)      => checked(Storage.Half, rows * graph.width(id)); value(id)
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

/** Weight tensors as half floats in native byte order. */
trait WeightSource:
  def elements(tensor: String): Option[Long]
  def halfFloats(tensor: String): ByteBuffer

/** Runs a graph incrementally: every call to [[forward]] appends positions and returns the logits of the last one. */
final class GraphSession(graph: ModelGraph, weights: WeightSource, val maxSeq: Int, shipped: Seq[ShippedKernel] = Nil)(using allocation: Allocation):
  import allocation.*
  import Slots.layout

  val compiler = GraphCompiler(graph, maxSeq, shipped)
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
        val expected = slot.kind match
          case Slot.Kind.HalfQuads => slot.length.toLong * 4
          case _                   => slot.length.toLong
        val actual = weights.elements(tensor).getOrElse(throw IllegalArgumentException(s"weight file has no tensor '$tensor'"))
        require(actual == expected, s"tensor '$tensor' has $actual elements, the graph expects $expected")
        val data = weights.halfFloats(tensor)
        slot.kind match
          case Slot.Kind.HalfQuads => GBuffer[RuntimeArray[Vec4[Float16]]](data)
          case Slot.Kind.Half      => GBuffer[RuntimeArray[Float16]](data)
          case other               => throw IllegalArgumentException(s"weights cannot be bound as $other")
      case _ =>
        slot.kind match
          case Slot.Kind.Half      => GBuffer[RuntimeArray[Float16]](slot.length)
          case Slot.Kind.HalfQuads => GBuffer[RuntimeArray[Vec4[Float16]]](slot.length)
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
    val bytes = ByteBuffer.allocateDirect(rows * graph.width(id) * 2).order(ByteOrder.nativeOrder())
    instance(rows)._3(s"value:$id").read(bytes)
    bytes.rewind()
    Array.fill(rows * graph.width(id))(java.lang.Float.float16ToFloat(bytes.getShort()))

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
