package io.computenode.cyfra.runtime

import io.computenode.cyfra.compiler.Compiler
import io.computenode.cyfra.core.{ExpressionProgram, GProgram, Layout}
import io.computenode.cyfra.core.expression.Expression
import io.computenode.cyfra.core.memory.BindingRef
import io.computenode.cyfra.spirvtools.SpirvToolsRunner
import io.computenode.cyfra.core.GProgram.{InitProgramLayout, ProgramDispatch, WorkDimensions}
import io.computenode.cyfra.runtime.SpirvProgram.Operation.{Read, ReadWrite, Write}
import io.computenode.cyfra.runtime.SpirvProgram.{Binding, ShaderLayout}
import io.computenode.cyfra.core.memory.GBinding
import io.computenode.cyfra.core.expression.Value
import izumi.reflect.Tag

import java.io.{File, FileInputStream}
import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.file.Path
import java.security.MessageDigest
import java.util.Objects
import scala.util.{Try, Using}
import scala.util.chaining.*

case class SpirvProgram[Params, L: Layout] private (
  layout: InitProgramLayout => Params => L,
  dispatch: (L, Params) => ProgramDispatch,
  workgroupSize: WorkDimensions,
  code: ByteBuffer,
  entryPoint: String,
  shaderBindings: L => ShaderLayout,
  name: String = "SpirvProgram",
) extends GProgram[Params, L]:

  /** A hash of the shader code, entry point, workgroup size, and layout bindings. Layout and dispatch are not taken into account.
    */
  lazy val shaderHash: (Long, Long) =
    val md = MessageDigest.getInstance("SHA-256")
    md.update(code)
    code.rewind()
    md.update(entryPoint.getBytes)
    md.update(
      workgroupSize.toList
        .flatMap(BigInt(_).toByteArray)
        .toArray,
    )
    val layout = shaderBindings(Layout[L].layoutRef)
    layout.flatten.foreach: binding =>
      md.update(binding.binding.v.tag.toString.getBytes)
      md.update(binding.operation.toString.getBytes)
    val digest = md.digest()
    val bb = java.nio.ByteBuffer.wrap(digest)
    (bb.getLong(), bb.getLong())

object SpirvProgram:
  type ShaderLayout = Seq[Seq[Binding]]
  case class Binding(binding: GBinding[?], operation: Operation)
  enum Operation:
    case Read
    case Write
    case ReadWrite

  def fromFile[Params, L: Layout](
    layout: InitProgramLayout ?=> Params => L,
    dispatch: (L, Params) => ProgramDispatch,
    path: Path,
  ): SpirvProgram[Params, L] =
    Using.resource(new FileInputStream(path.toFile)): fis =>
      val fc = fis.getChannel
      val size = fc.size().toInt
      val bb = ByteBuffer.allocateDirect(size)
      fc.read(bb)
      bb.flip()
      SpirvProgram(layout, dispatch, bb)

  def apply[Params, L: Layout](
    layout: InitProgramLayout ?=> Params => L,
    dispatch: (L, Params) => ProgramDispatch,
    code: ByteBuffer,
  ): SpirvProgram[Params, L] =
    fromCompiled((il: InitProgramLayout) => layout(using il), dispatch, code, Set.empty, "SpirvProgram", (128, 1, 1))

  /** Create a SpirvProgram with explicit write tracking for smarter barrier insertion.
    *
    * @param writtenBindingIndices
    *   Set of binding indices (layoutOffset) that are written to by this shader. Bindings not in this set are treated as read-only.
    * @param name
    *   Name for profiling/debugging
    */
  def fromCompiled[Params, L: Layout](
    layout: InitProgramLayout => Params => L,
    dispatch: (L, Params) => ProgramDispatch,
    code: ByteBuffer,
    writtenBindingIndices: Set[Int],
    name: String,
    workgroupSize: WorkDimensions,
  ): SpirvProgram[Params, L] =
    val main = "main"
    val f: L => ShaderLayout = layout =>
      Layout[L]
        .toBindings(layout)
        .zipWithIndex
        .map: (binding, i) =>
          val op =
            if writtenBindingIndices.isEmpty then ReadWrite // Fallback for legacy code
            else if writtenBindingIndices.contains(i) then Write
            else Read
          Binding(binding, op)
        .pipe(Seq(_))
    new SpirvProgram[Params, L](layout, dispatch, workgroupSize, code, main, f, name)

  /** Compiles a DSL program to SPIR-V. Needs no Vulkan device, so it can run ahead of time. */
  def compile[Params, L: Layout](program: ExpressionProgram[Params, L], compiler: Compiler, tools: SpirvToolsRunner): SpirvProgram[Params, L] =
    val ExpressionProgram(body, layout, dispatch, workgroupSize, programName) = program
    val bindings = Layout[L].toBindings(Layout[L].layoutRef).toList
    val expressions = body(Layout[L].layoutRef)
    val compiled = compiler.compile(expressions, Compiler.Compute(bindings, workgroupSize))
    val shaderCode = tools.processShaderCodeWithSpirvTools(compiled)
    val writtenBindingIndices = expressions
      .traverse(
        {
          case Expression.Write(binding: BindingRef[?], _, _) => Some(binding.layoutOffset)
          case _                                              => None
        },
        enterFunctions = true,
      )
      .flatten
      .toSet
    fromCompiled(layout, dispatch, shaderCode, writtenBindingIndices, programName, workgroupSize)
