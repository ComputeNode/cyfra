package io.computenode.cyfra.llama.graph

import io.computenode.cyfra.dsl.{*, given}

import scala.collection.mutable

/** A scalar formula over the inputs of an element-wise kernel.
  *
  * A formula is plain data. It can be written in Scala with ordinary operators, stored in a graph file, compared, and composed by substitution. It
  * has three meanings, each a fold over the same tree: GPU code ([[emit]]), a CPU value ([[evaluate]]) and text (`toString`, [[Formula.parse]]).
  * Because the GPU and CPU meanings come from one definition, every formula can be tested against itself.
  */
enum Formula:
  case Input(index: Int)
  case Const(value: Float)
  case Unary(function: Formula.Function, x: Formula)
  case Binary(operator: Formula.Operator, a: Formula, b: Formula)

  import Formula.{Function, Operator}

  def +(that: Formula): Formula = Binary(Operator.Add, this, that)
  def -(that: Formula): Formula = Binary(Operator.Sub, this, that)
  def *(that: Formula): Formula = Binary(Operator.Mul, this, that)
  def /(that: Formula): Formula = Binary(Operator.Div, this, that)
  def unary_- : Formula = Unary(Function.Neg, this)

  /** Number of inputs the formula refers to. */
  def arity: Int = this match
    case Input(index)    => index + 1
    case Const(_)        => 0
    case Unary(_, x)     => x.arity
    case Binary(_, a, b) => math.max(a.arity, b.arity)

  /** Replaces every input by a formula. Composing two element-wise steps is this substitution. */
  def substitute(inputs: Int => Formula): Formula = this match
    case Input(index)           => inputs(index)
    case Const(_)               => this
    case Unary(function, x)     => Unary(function, x.substitute(inputs))
    case Binary(operator, a, b) => Binary(operator, a.substitute(inputs), b.substitute(inputs))

  /** CPU meaning. */
  def evaluate(inputs: IndexedSeq[Double]): Double = this match
    case Input(index)       => inputs(index)
    case Const(value)       => value.toDouble
    case Unary(function, x) =>
      val v = x.evaluate(inputs)
      function match
        case Function.Neg  => -v
        case Function.Exp  => math.exp(v)
        case Function.Sqrt => math.sqrt(v)
        case Function.Abs  => math.abs(v)
    case Binary(operator, a, b) =>
      val (l, r) = (a.evaluate(inputs), b.evaluate(inputs))
      operator match
        case Operator.Add => l + r
        case Operator.Sub => l - r
        case Operator.Mul => l * r
        case Operator.Div => l / r
        case Operator.Max => math.max(l, r)
        case Operator.Min => math.min(l, r)

  /** GPU meaning: single-precision code for one element. Equal sub-formulas are computed once. */
  def emit(inputs: IndexedSeq[Float32])(using GIO): Float32 =
    val known = mutable.Map[Formula, Float32]()
    def go(formula: Formula): Float32 = known.get(formula) match
      case Some(value) => value
      case None        =>
        val value: Float32 = formula match
          case Input(index)       => inputs(index)
          case Const(value)       => Float32(value)
          case Unary(function, x) =>
            val v = go(x)
            GIO.eval(function match
              case Function.Neg  => -v
              case Function.Exp  => exp(v)
              case Function.Sqrt => sqrt(v)
              case Function.Abs  => abs(v))
          case Binary(operator, a, b) =>
            val (l, r) = (go(a), go(b))
            GIO.eval(operator match
              case Operator.Add => l + r
              case Operator.Sub => l - r
              case Operator.Mul => l * r
              case Operator.Div => l / r
              case Operator.Max => max(l, r)
              case Operator.Min => min(l, r))
        known(formula) = value
        value
    go(this)

  override def toString: String = this match
    case Input(index)           => s"x$index"
    case Const(value)           => value.toString
    case Unary(function, x)     => s"${function.toString.toLowerCase}($x)"
    case Binary(operator, a, b) => s"${operator.toString.toLowerCase}($a,$b)"

object Formula:
  enum Function:
    case Neg, Exp, Sqrt, Abs

  enum Operator:
    case Add, Sub, Mul, Div, Max, Min

  given Conversion[Float, Formula] = Const(_)

  def x(index: Int): Formula = Input(index)
  def exp(v: Formula): Formula = Unary(Function.Exp, v)
  def sqrt(v: Formula): Formula = Unary(Function.Sqrt, v)
  def abs(v: Formula): Formula = Unary(Function.Abs, v)
  def max(a: Formula, b: Formula): Formula = Binary(Operator.Max, a, b)
  def min(a: Formula, b: Formula): Formula = Binary(Operator.Min, a, b)

  /** `1 - 2 / (exp(2v) + 1)`, which stays finite when the exponential overflows. */
  def tanh(v: Formula): Formula = Const(1.0f) - Const(2.0f) / (exp(v * Const(2.0f)) + Const(1.0f))
  def sigmoid(v: Formula): Formula = Const(1.0f) / (Const(1.0f) + exp(-v))
  def silu(v: Formula): Formula = v * sigmoid(v)

  /** GELU, tanh approximation. */
  def gelu(v: Formula): Formula =
    Const(0.5f) * v * (Const(1.0f) + tanh(Const(0.7978845608f) * (v + Const(0.044715f) * v * v * v)))

  /** Parses the text form, for example `mul(x0,add(1.0,exp(neg(x1))))`. */
  def parse(text: String): Formula =
    var position = 0
    def fail(expected: String): Nothing =
      throw IllegalArgumentException(s"formula '$text': expected $expected at offset $position")
    def expect(char: Char): Unit =
      if position < text.length && text(position) == char then position += 1 else fail(s"'$char'")
    def formula(): Formula =
      val start = position
      while position < text.length && !"(),".contains(text(position)) do position += 1
      val word = text.substring(start, position)
      if position < text.length && text(position) == '(' then
        position += 1
        val first = formula()
        val result =
          if position < text.length && text(position) == ',' then
            position += 1
            val operator = Operator.values.find(_.toString.toLowerCase == word).getOrElse(fail(s"a binary operator, found '$word'"))
            Binary(operator, first, formula())
          else
            val function = Function.values.find(_.toString.toLowerCase == word).getOrElse(fail(s"a function, found '$word'"))
            Unary(function, first)
        expect(')')
        result
      else if word.startsWith("x") && word.length > 1 && word.drop(1).forall(_.isDigit) then Input(word.drop(1).toInt)
      else word.toFloatOption.map(Const(_)).getOrElse(fail(s"a number, an input or a call, found '$word'"))
    val result = formula()
    if position != text.length then fail("end of formula")
    result
