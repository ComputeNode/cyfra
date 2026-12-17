package io.computenode.cyfra.llama.graph

/** A model's forward pass for one batch of consecutive token positions, expressed as data.
  *
  * The graph names weight tensors and parametrised kernels, and nothing else: it contains no buffer sizes for a particular sequence length, no device
  * details and no executable code. An engine turns it into a GPU pipeline for a given device and row count.
  *
  * Every value is a `[rows, width]` tensor, identified by its index in `widths`. Values are stored as half floats, except those listed in `single`.
  *
  * A graph may also call kernels that the engine does not know (`Op.Custom`). Those are shipped with the model as SPIR-V, see [[ModelPackage]], and
  * may keep their own memory in `buffers`, which is how a model uses layouts or element types that values do not offer.
  */
final case class ModelGraph(
  name: String,
  vocabSize: Int,
  widths: Vector[Int],
  ops: Vector[ModelGraph.Op],
  buffers: Vector[ModelGraph.BufferDecl] = Vector.empty,
  single: Set[Int] = Set.empty,
):
  def width(value: Int): Int = widths(value)
  def precision(value: Int): ModelGraph.Precision = if single(value) then ModelGraph.Precision.Single else ModelGraph.Precision.Half

  /** Merges every element-wise step into the element-wise steps that are its only readers, by substituting formulas. The merged value is never
    * stored, so its rounding to the storage precision disappears as well.
    */
  def fused: ModelGraph =
    import ModelGraph.Op
    val readers = ops.flatMap(_.inputs).groupMapReduce(identity)(_ => 1)(_ + _)
    val producers = scala.collection.mutable.Map[Int, (Vector[Int], Formula)]()
    val merged = scala.collection.mutable.Set[Int]()
    val rewritten = ops.map:
      case Op.Elementwise(inputs, formula, out) =>
        var combined = Vector.empty[Int]
        def position(value: Int): Int =
          if !combined.contains(value) then combined :+= value
          combined.indexOf(value)
        val expanded = formula.substitute: index =>
          producers.get(inputs(index)) match
            case Some((producerInputs, producerFormula)) if readers(inputs(index)) == 1 =>
              merged += inputs(index)
              producerFormula.substitute(i => Formula.Input(position(producerInputs(i))))
            case _ => Formula.Input(position(inputs(index)))
        producers(out) = (combined, expanded)
        Op.Elementwise(combined, expanded, out)
      case other => other
    copy(ops = rewritten.filterNot:
      case Op.Elementwise(_, _, out) => merged(out)
      case _                         => false)

object ModelGraph:
  /** How the elements of a value are stored. Kernels compute in single precision either way. */
  enum Precision:
    case Half, Single

  /** `factor`, optionally multiplied by the row count and by the sequence limit. Both are chosen by the engine, so a model can only refer to them
    * symbolically. Written as `256`, `rows`, `4*rows*maxSeq`.
    */
  final case class Size(factor: Int, perRow: Boolean = false, perPosition: Boolean = false):
    def apply(rows: Int, maxSeq: Int): Int = factor * (if perRow then rows else 1) * (if perPosition then maxSeq else 1)
    def *(other: Size): Size =
      require(!(perRow && other.perRow) && !(perPosition && other.perPosition), s"$this * $other is not linear in rows and maxSeq")
      Size(factor * other.factor, perRow || other.perRow, perPosition || other.perPosition)
    override def toString: String =
      val symbols = Seq("rows").filter(_ => perRow) ++ Seq("maxSeq").filter(_ => perPosition)
      if factor == 1 && symbols.nonEmpty then symbols.mkString("*") else (factor.toString +: symbols).mkString("*")

  object Size:
    val Rows: Size = Size(1, perRow = true)
    val MaxSeq: Size = Size(1, perPosition = true)
    given Conversion[Int, Size] = Size(_)

    def parse(text: String): Size =
      text
        .split('*')
        .map:
          case "rows"   => Rows
          case "maxSeq" => MaxSeq
          case number   => Size(number.toInt)
        .reduce(_ * _)

  /** Element type of memory handed to a shipped kernel. `Context` is the engine-provided uniform with the current position and shape. */
  enum Storage:
    case Half, Single, Int, Context

  /** Memory owned by the model's own kernels. Persistent buffers keep their content between calls, like an attention cache. */
  final case class BufferDecl(name: String, storage: Storage, size: Size, persistent: Boolean):
    require(storage != Storage.Context, s"buffer $name: Context is not a buffer type")
    require(!(persistent && size.perRow), s"buffer $name: persistent buffers cannot depend on the row count")

  /** What a custom op binds to one binding of its kernel. */
  enum Arg:
    case Value(id: Int)
    case Buffer(name: String)

    /** A tensor of the weight file, as half floats. */
    case Weight(tensor: String)
    case Context

    override def toString: String = this match
      case Value(id)      => s"value:$id"
      case Buffer(name)   => s"buffer:$name"
      case Weight(tensor) => s"weight:$tensor"
      case Context        => "context"

  object Arg:
    def parse(text: String): Arg = text match
      case "context"         => Context
      case s"value:$id"      => Value(id.toInt)
      case s"buffer:$name"   => Buffer(name)
      case s"weight:$tensor" => Weight(tensor)
      case other             => throw IllegalArgumentException(s"unknown argument '$other'")

  enum RopePairing:
    case Adjacent, Halves

  enum Op:
    /** Looks up each token in `table` (`[vocab, width]`) and multiplies by `scale`. */
    case Embedding(table: String, scale: Float, out: Int)

    /** RMS-normalises consecutive groups of `groupSize` elements and multiplies by `weight` (`[groupSize]`). */
    case RmsNorm(in: Int, weight: String, eps: Float, groupSize: Int, out: Int)

    /** `out = weight · in (+ bias)`, with `weight` of shape `[width(out), width(in)]`. */
    case Linear(in: Int, weight: String, bias: Option[String], out: Int)

    /** Rotary position embedding over `heads` heads. */
    case Rope(in: Int, heads: Int, theta: Float, pairing: RopePairing, out: Int)

    /** Causal self-attention over the positions seen so far, or over the last `window` of them if `window > 0`. The engine keeps the keys and values
      * of earlier positions.
      */
    case Attention(q: Int, k: Int, v: Int, heads: Int, kvHeads: Int, window: Int, out: Int)

    /** `out[i] = formula(inputs(0)[i], inputs(1)[i], ...)` */
    case Elementwise(in: Vector[Int], formula: Formula, out: Int)

    /** Final projection of the last row to vocabulary logits. */
    case Logits(in: Int, weight: String)

    /** Runs a kernel shipped with the model. `args` are bound to the kernel's bindings in order. */
    case Custom(kernel: String, args: Vector[Arg])

    /** Values this op reads. */
    def inputs: Vector[Int] = this match
      case Embedding(_, _, _)             => Vector.empty
      case RmsNorm(in, _, _, _, _)        => Vector(in)
      case Linear(in, _, _, _)            => Vector(in)
      case Rope(in, _, _, _, _)           => Vector(in)
      case Attention(q, k, v, _, _, _, _) => Vector(q, k, v)
      case Elementwise(in, _, _)          => in
      case Logits(in, _)                  => Vector(in)
      case Custom(_, args)                => args.collect { case Arg.Value(id) => id }

  /** Builds a graph imperatively. This is what a model author writes. */
  final class Builder(name: String, vocabSize: Int):
    private val ops = Vector.newBuilder[Op]
    private val buffers = Vector.newBuilder[BufferDecl]
    private var widths = Vector.empty[Int]
    private var single = Set.empty[Int]

    /** Declares a `[rows, width]` value. Built-in ops do this themselves; custom ops write to values declared here. */
    def value(width: Int, precision: Precision = Precision.Half): Int =
      widths :+= width
      if precision == Precision.Single then single += widths.length - 1
      widths.length - 1

    def buffer(name: String, storage: Storage, size: Size, persistent: Boolean = false): Arg =
      buffers += BufferDecl(name, storage, size, persistent)
      Arg.Buffer(name)

    def custom(kernel: String, args: Arg*): Unit =
      ops += Op.Custom(kernel, args.toVector)

    private def emit(op: Op, out: Int): Int =
      ops += op
      out

    def width(value: Int): Int = widths(value)

    def embedding(table: String, width: Int, scale: Float = 1.0f): Int =
      val out = value(width)
      emit(Op.Embedding(table, scale, out), out)

    def rmsNorm(in: Int, weight: String, eps: Float, groupSize: Int = -1, precision: Precision = Precision.Half): Int =
      val out = value(width(in), precision)
      emit(Op.RmsNorm(in, weight, eps, if groupSize < 0 then width(in) else groupSize, out), out)

    def linear(in: Int, weight: String, outWidth: Int, bias: Option[String] = None): Int =
      val out = value(outWidth)
      emit(Op.Linear(in, weight, bias, out), out)

    def rope(in: Int, heads: Int, theta: Float, pairing: RopePairing = RopePairing.Adjacent): Int =
      val out = value(width(in))
      emit(Op.Rope(in, heads, theta, pairing, out), out)

    def attention(q: Int, k: Int, v: Int, heads: Int, kvHeads: Int, window: Int = 0): Int =
      val out = value(width(q))
      emit(Op.Attention(q, k, v, heads, kvHeads, window, out), out)

    /** An element-wise step written as a formula over its inputs, for example `elementwise(a, b)(x => x(0) + x(1) * 2.0f)`. */
    def elementwise(inputs: Int*)(formula: IndexedSeq[Formula] => Formula, precision: Precision = Precision.Half): Int =
      require(inputs.nonEmpty && inputs.forall(width(_) == width(inputs.head)), "element-wise inputs must have the same width")
      val out = value(width(inputs.head), precision)
      emit(Op.Elementwise(inputs.toVector, formula(inputs.indices.map(Formula.Input(_))), out), out)

    def add(a: Int, b: Int, precision: Precision = Precision.Half): Int = elementwise(a, b)(x => x(0) + x(1), precision)

    /** `activation(gate) * up` */
    def gated(gate: Int, up: Int, activation: Formula => Formula = Formula.silu): Int = elementwise(gate, up)(x => activation(x(0)) * x(1))

    def logits(in: Int, weight: String): Unit =
      ops += Op.Logits(in, weight)

    def result: ModelGraph = ModelGraph(name, vocabSize, widths, ops.result(), buffers.result(), single)

  /** Line-oriented text form of a graph, so that it can be stored next to (or inside) the weight file. */
  object Text:
    private val Header = "cyfra-graph 1"

    def write(graph: ModelGraph): String =
      def line(op: String, fields: (String, Any)*): String = (op +: fields.map((k, v) => s"$k=$v")).mkString(" ")
      val lines = graph.ops.map:
        case Op.Embedding(table, scale, out)             => line("embedding", "table" -> table, "scale" -> scale, "out" -> out)
        case Op.RmsNorm(in, weight, eps, groupSize, out) =>
          line("rmsnorm", "in" -> in, "weight" -> weight, "eps" -> eps, "group" -> groupSize, "out" -> out)
        case Op.Linear(in, weight, bias, out) =>
          line("linear", (Seq[(String, Any)]("in" -> in, "weight" -> weight) ++ bias.map("bias" -> _) :+ ("out" -> out))*)
        case Op.Rope(in, heads, theta, pairing, out) =>
          line("rope", "in" -> in, "heads" -> heads, "theta" -> theta, "pairing" -> pairing, "out" -> out)
        case Op.Attention(q, k, v, heads, kvHeads, window, out) =>
          line("attention", "q" -> q, "k" -> k, "v" -> v, "heads" -> heads, "kvheads" -> kvHeads, "window" -> window, "out" -> out)
        case Op.Elementwise(in, formula, out) => line("elementwise", "in" -> in.mkString(","), "formula" -> formula, "out" -> out)
        case Op.Logits(in, weight)            => line("logits", "in" -> in, "weight" -> weight)
        case Op.Custom(kernel, args)          => line("custom", "kernel" -> kernel, "args" -> args.mkString(","))
      val buffers = graph.buffers.map: b =>
        line("buffer", "name" -> b.name, "storage" -> b.storage, "size" -> b.size, "persistent" -> b.persistent)
      val single = if graph.single.isEmpty then Nil else Seq(s"single ${graph.single.toSeq.sorted.mkString(",")}")
      (Seq(Header, s"name ${graph.name}", s"vocab ${graph.vocabSize}", s"widths ${graph.widths.mkString(",")}") ++ single ++ buffers ++ lines)
        .mkString("\n")

    /** Splits `op key=value key=value` into the op name and its fields. */
    def fields(line: String): (String, Map[String, String]) =
      val parts = line.split(' ')
      parts.head -> parts.tail.map(p => p.take(p.indexOf('=')) -> p.drop(p.indexOf('=') + 1)).toMap

    def read(text: String): ModelGraph =
      val lines = text.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
      require(lines.headOption.contains(Header), s"not a graph file: expected '$Header'")
      def header(key: String): String =
        lines.find(_.startsWith(key + " ")).map(_.drop(key.length + 1)).getOrElse(throw IllegalArgumentException(s"missing '$key'"))
      val body = lines.drop(1).filterNot(l => Seq("name ", "vocab ", "widths ", "single ", "kernel ").exists(l.startsWith))
      val single = lines.find(_.startsWith("single ")).map(_.drop(7).split(',').map(_.toInt).toSet).getOrElse(Set.empty)
      val (bufferLines, opLines) = body.partition(_.startsWith("buffer "))
      val buffers = bufferLines.map: l =>
        val f = fields(l)._2
        BufferDecl(f("name"), Storage.valueOf(f("storage")), Size.parse(f("size")), f("persistent").toBoolean)
      val ops = opLines
        .map: l =>
          val (op, f) = fields(l)
          def int(key: String): Int = f(key).toInt
          op match
            case "embedding" => Op.Embedding(f("table"), f("scale").toFloat, int("out"))
            case "rmsnorm"   => Op.RmsNorm(int("in"), f("weight"), f("eps").toFloat, int("group"), int("out"))
            case "linear"    => Op.Linear(int("in"), f("weight"), f.get("bias"), int("out"))
            case "rope"      => Op.Rope(int("in"), int("heads"), f("theta").toFloat, RopePairing.valueOf(f("pairing")), int("out"))
            case "attention" => Op.Attention(int("q"), int("k"), int("v"), int("heads"), int("kvheads"), f.get("window").fold(0)(_.toInt), int("out"))
            case "elementwise" => Op.Elementwise(f("in").split(',').map(_.toInt).toVector, Formula.parse(f("formula")), int("out"))
            case "logits"      => Op.Logits(int("in"), f("weight"))
            case "custom"      => Op.Custom(f("kernel"), f("args").split(',').map(Arg.parse).toVector)
            case other         => throw IllegalArgumentException(s"unknown op '$other'")
      ModelGraph(header("name"), header("vocab").toInt, header("widths").split(',').map(_.toInt).toVector, ops, buffers, single)
