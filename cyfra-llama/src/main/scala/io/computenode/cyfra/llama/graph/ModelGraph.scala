package io.computenode.cyfra.llama.graph

/** A model's forward pass for one batch of consecutive token positions, expressed as data.
  *
  * The graph names weight tensors and parametrised kernels, and nothing else: it contains no buffer sizes for a particular sequence length, no device
  * details and no executable code. An engine turns it into a GPU pipeline for a given device and row count.
  *
  * Every value is a `[rows, width]` half-float tensor, identified by its index in `widths`.
  */
final case class ModelGraph(name: String, vocabSize: Int, widths: Vector[Int], ops: Vector[ModelGraph.Op]):
  def width(value: Int): Int = widths(value)

object ModelGraph:
  enum RopePairing:
    case Adjacent, Halves

  enum Activation:
    case Silu, Gelu

  enum Op:
    /** Looks up each token in `table` (`[vocab, width]`) and multiplies by `scale`. */
    case Embedding(table: String, scale: Float, out: Int)

    /** RMS-normalises consecutive groups of `groupSize` elements and multiplies by `weight` (`[groupSize]`). */
    case RmsNorm(in: Int, weight: String, eps: Float, groupSize: Int, out: Int)

    /** `out = weight · in (+ bias)`, with `weight` of shape `[width(out), width(in)]`. */
    case Linear(in: Int, weight: String, bias: Option[String], out: Int)

    /** Rotary position embedding over `heads` heads. */
    case Rope(in: Int, heads: Int, theta: Float, pairing: RopePairing, out: Int)

    /** Causal self-attention over every position seen so far. The engine keeps the keys and values of earlier positions. */
    case Attention(q: Int, k: Int, v: Int, heads: Int, kvHeads: Int, out: Int)

    case Add(a: Int, b: Int, out: Int)

    /** `out = activation(gate) * up` */
    case Gated(gate: Int, up: Int, activation: Activation, out: Int)

    /** Final projection of the last row to vocabulary logits. */
    case Logits(in: Int, weight: String)

  /** Builds a graph imperatively. This is what a model author writes. */
  final class Builder(name: String, vocabSize: Int):
    private val ops = Vector.newBuilder[Op]
    private var widths = Vector.empty[Int]

    private def value(width: Int): Int =
      widths :+= width
      widths.length - 1

    private def emit(op: Op, out: Int): Int =
      ops += op
      out

    def width(value: Int): Int = widths(value)

    def embedding(table: String, width: Int, scale: Float = 1.0f): Int =
      val out = value(width)
      emit(Op.Embedding(table, scale, out), out)

    def rmsNorm(in: Int, weight: String, eps: Float, groupSize: Int = -1): Int =
      val out = value(width(in))
      emit(Op.RmsNorm(in, weight, eps, if groupSize < 0 then width(in) else groupSize, out), out)

    def linear(in: Int, weight: String, outWidth: Int, bias: Option[String] = None): Int =
      val out = value(outWidth)
      emit(Op.Linear(in, weight, bias, out), out)

    def rope(in: Int, heads: Int, theta: Float, pairing: RopePairing = RopePairing.Adjacent): Int =
      val out = value(width(in))
      emit(Op.Rope(in, heads, theta, pairing, out), out)

    def attention(q: Int, k: Int, v: Int, heads: Int, kvHeads: Int): Int =
      val out = value(width(q))
      emit(Op.Attention(q, k, v, heads, kvHeads, out), out)

    def add(a: Int, b: Int): Int =
      val out = value(width(a))
      emit(Op.Add(a, b, out), out)

    def gated(gate: Int, up: Int, activation: Activation = Activation.Silu): Int =
      val out = value(width(gate))
      emit(Op.Gated(gate, up, activation, out), out)

    def logits(in: Int, weight: String): Unit =
      ops += Op.Logits(in, weight)

    def result: ModelGraph = ModelGraph(name, vocabSize, widths, ops.result())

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
        case Op.Attention(q, k, v, heads, kvHeads, out) =>
          line("attention", "q" -> q, "k" -> k, "v" -> v, "heads" -> heads, "kvheads" -> kvHeads, "out" -> out)
        case Op.Add(a, b, out)                   => line("add", "a" -> a, "b" -> b, "out" -> out)
        case Op.Gated(gate, up, activation, out) => line("gated", "gate" -> gate, "up" -> up, "activation" -> activation, "out" -> out)
        case Op.Logits(in, weight)               => line("logits", "in" -> in, "weight" -> weight)
      (Seq(Header, s"name ${graph.name}", s"vocab ${graph.vocabSize}", s"widths ${graph.widths.mkString(",")}") ++ lines).mkString("\n")

    def read(text: String): ModelGraph =
      val lines = text.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
      require(lines.headOption.contains(Header), s"not a graph file: expected '$Header'")
      def header(key: String): String =
        lines.find(_.startsWith(key + " ")).map(_.drop(key.length + 1)).getOrElse(throw IllegalArgumentException(s"missing '$key'"))
      val ops = lines
        .drop(1)
        .filterNot(l => Seq("name ", "vocab ", "widths ").exists(l.startsWith))
        .map: l =>
          val parts = l.split(' ')
          val f = parts.tail.map(p => p.take(p.indexOf('=')) -> p.drop(p.indexOf('=') + 1)).toMap
          def int(key: String): Int = f(key).toInt
          parts.head match
            case "embedding" => Op.Embedding(f("table"), f("scale").toFloat, int("out"))
            case "rmsnorm"   => Op.RmsNorm(int("in"), f("weight"), f("eps").toFloat, int("group"), int("out"))
            case "linear"    => Op.Linear(int("in"), f("weight"), f.get("bias"), int("out"))
            case "rope"      => Op.Rope(int("in"), int("heads"), f("theta").toFloat, RopePairing.valueOf(f("pairing")), int("out"))
            case "attention" => Op.Attention(int("q"), int("k"), int("v"), int("heads"), int("kvheads"), int("out"))
            case "add"       => Op.Add(int("a"), int("b"), int("out"))
            case "gated"     => Op.Gated(int("gate"), int("up"), Activation.valueOf(f("activation")), int("out"))
            case "logits"    => Op.Logits(int("in"), f("weight"))
            case other       => throw IllegalArgumentException(s"unknown op '$other'")
      ModelGraph(header("name"), header("vocab").toInt, header("widths").split(',').map(_.toInt).toVector, ops)
