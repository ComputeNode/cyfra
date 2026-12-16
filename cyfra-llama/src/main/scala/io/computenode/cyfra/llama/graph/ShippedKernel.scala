package io.computenode.cyfra.llama.graph

import io.computenode.cyfra.compiler.Compiler
import io.computenode.cyfra.core.{ExpressionProgram, GProgram, Layout}
import io.computenode.cyfra.core.GProgram.{InitProgramLayout, StaticDispatch}
import io.computenode.cyfra.core.memory.{BufferRef, GBinding, UniformRef}
import io.computenode.cyfra.dsl.{*, given}
import io.computenode.cyfra.llama.graph.ModelGraph.{Size, Storage}
import io.computenode.cyfra.runtime.SpirvProgram
import io.computenode.cyfra.spirvtools.SpirvToolsRunner

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Path}

/** What the engine tells a shipped kernel at run time. Everything the model fixes is compiled into the kernel; this holds only what the engine
  * decides: where in the sequence the current rows are, how many rows there are, and the sequence limit that sizes per-position buffers.
  */
case class KernelContext(seqLen: Int32, startPos: Int32, rows: Int32, maxSeq: Int32) derives Value

object KernelContext:
  val Bytes = 16

/** A compute kernel that travels with a model: SPIR-V plus the interface the engine needs to bind and dispatch it.
  *
  * The engine never sees the kernel's source. It allocates one binding per entry of `bindings`, in descriptor order, and dispatches `dispatch`
  * workgroups. One kernel serves every row count, so unlike the built-in kernels it is compiled once per model.
  */
final case class ShippedKernel(
  name: String,
  workgroup: (Int, Int, Int),
  dispatch: (Size, Size, Size),
  bindings: Vector[ShippedKernel.Binding],
  spirv: Array[Byte],
)

object ShippedKernel:
  final case class Binding(storage: Storage, size: Size, written: Boolean)

  /** Engine-chosen values that sizes and dispatch counts may depend on. */
  final case class Shape(rows: Int, maxSeq: Int)

  /** Bindings of a shipped kernel, in descriptor order. */
  final case class Args(bindings: IndexedSeq[GBinding[?]])

  /** Loads a shipped kernel as a program the runtime can execute. Uses only the manifest and the SPIR-V bytes. */
  def program(kernel: ShippedKernel): SpirvProgram[Shape, Args] =
    given Layout[Args] with
      def fromBindings(bindings: Seq[GBinding[?]]): Args = Args(bindings.toIndexedSeq)
      def toBindings(layout: Args): Seq[GBinding[?]] = layout.bindings
      val layoutRef: Args = Args(kernel.bindings.zipWithIndex.map: (binding, index) =>
        binding.storage match
          case Storage.Half    => BufferRef[RuntimeArray[Float16]](index)
          case Storage.Single  => BufferRef[RuntimeArray[Float32]](index)
          case Storage.Int     => BufferRef[RuntimeArray[Int32]](index)
          case Storage.Context => UniformRef[KernelContext](index))

    def declare(shape: Shape)(using InitProgramLayout): Args =
      Args(kernel.bindings.map: binding =>
        val length = binding.size(shape.rows, shape.maxSeq)
        binding.storage match
          case Storage.Half    => GBuffer[RuntimeArray[Float16]](length)
          case Storage.Single  => GBuffer[RuntimeArray[Float32]](length)
          case Storage.Int     => GBuffer[RuntimeArray[Int32]](length)
          case Storage.Context => GUniform[KernelContext]())

    val code = ByteBuffer.allocateDirect(kernel.spirv.length).order(ByteOrder.nativeOrder())
    code.put(kernel.spirv).flip()
    val (x, y, z) = kernel.dispatch
    SpirvProgram.fromCompiled[Shape, Args](
      layout = init => shape => declare(shape)(using init),
      dispatch = (_, s) => StaticDispatch((x(s.rows, s.maxSeq), y(s.rows, s.maxSeq), z(s.rows, s.maxSeq))),
      code = code,
      writtenBindingIndices = kernel.bindings.zipWithIndex.collect { case (binding, index) if binding.written => index }.toSet,
      name = kernel.name,
      workgroupSize = kernel.workgroup,
    )

  /** Author side: compiles a kernel written in the Cyfra DSL to its shipped form. Needs no GPU.
    *
    * The program's own layout sizes and dispatch are ignored, since they would need engine-chosen values; `sizes` (one per binding) and `dispatch`
    * state them symbolically instead.
    */
  def compile[P, L: Layout](name: String, program: GProgram[P, L], dispatch: (Size, Size, Size), sizes: Seq[Size]): ShippedKernel =
    val expression = program match
      case p: ExpressionProgram[P, L] @unchecked => p
      case other                                 => throw IllegalArgumentException(s"$name: cannot ship a ${other.getClass.getSimpleName}")
    val compiled = SpirvProgram.compile(expression, new Compiler(), SpirvToolsRunner())
    val declared = compiled.shaderBindings(Layout[L].layoutRef).flatten
    require(declared.length == sizes.length, s"$name: ${declared.length} bindings but ${sizes.length} sizes")
    val bindings = declared
      .zip(sizes)
      .map: (binding, size) =>
        val tag = binding.binding.v.tag
        val storage =
          if tag =:= summon[Value[RuntimeArray[Float16]]].tag then Storage.Half
          else if tag =:= summon[Value[RuntimeArray[Float32]]].tag then Storage.Single
          else if tag =:= summon[Value[RuntimeArray[Int32]]].tag then Storage.Int
          else if tag =:= summon[Value[KernelContext]].tag then Storage.Context
          else throw IllegalArgumentException(s"$name: bindings of type ${tag.tag} cannot be shipped")
        Binding(storage, size, binding.operation != SpirvProgram.Operation.Read)
    val bytes = new Array[Byte](compiled.code.remaining())
    compiled.code.duplicate().get(bytes)
    ShippedKernel(name, compiled.workgroupSize, dispatch, bindings.toVector, bytes)

/** A model's computation as files: the graph and the kernels it brings. Together with a weight file this is everything the engine needs.
  *
  * On disk, `model.graph` holds the graph text followed by one `kernel` line per shipped kernel, and each kernel's SPIR-V is stored next to it as
  * `<name>.spv`.
  */
final case class ModelPackage(graph: ModelGraph, kernels: Vector[ShippedKernel])

object ModelPackage:
  val GraphFile = "model.graph"

  def write(pkg: ModelPackage, directory: Path): Unit =
    Files.createDirectories(directory)
    val manifest = pkg.kernels.map: kernel =>
      val bindings = kernel.bindings.map(b => s"${b.storage}:${b.size}:${if b.written then "w" else "r"}")
      Seq(
        "kernel",
        s"name=${kernel.name}",
        s"workgroup=${kernel.workgroup.toList.mkString(",")}",
        s"dispatch=${kernel.dispatch.toList.mkString(",")}",
        s"bindings=${bindings.mkString(",")}",
      ).mkString(" ")
    Files.writeString(directory.resolve(GraphFile), (ModelGraph.Text.write(pkg.graph) +: manifest).mkString("\n"))
    pkg.kernels.foreach(kernel => Files.write(directory.resolve(kernel.name + ".spv"), kernel.spirv))

  def read(directory: Path): ModelPackage =
    val text = Files.readString(directory.resolve(GraphFile))
    val kernels = text.linesIterator
      .map(_.trim)
      .filter(_.startsWith("kernel "))
      .map: line =>
        val f = ModelGraph.Text.fields(line)._2
        def triple[T](key: String)(parse: String => T): (T, T, T) =
          f(key).split(',').toList.map(parse) match
            case List(a, b, c) => (a, b, c)
            case _             => throw IllegalArgumentException(s"kernel ${f("name")}: '$key' needs three components")
        val bindings = f("bindings")
          .split(',')
          .map: binding =>
            binding.split(':') match
              case Array(storage, size, access) => ShippedKernel.Binding(Storage.valueOf(storage), Size.parse(size), access == "w")
              case _                            => throw IllegalArgumentException(s"kernel ${f("name")}: malformed binding '$binding'")
        ShippedKernel(
          f("name"),
          triple("workgroup")(_.toInt),
          triple("dispatch")(Size.parse),
          bindings.toVector,
          Files.readAllBytes(directory.resolve(f("name") + ".spv")),
        )
      .toVector
    ModelPackage(ModelGraph.Text.read(text), kernels)
