package io.computenode.cyfra.llama.graph.models

import io.computenode.cyfra.llama.gguf.GGUFReader.GGUFFile
import io.computenode.cyfra.llama.graph.ModelGraph

import java.nio.file.{Files, Path}

/** Model definitions bundled with this module, keyed by the GGUF architecture name.
  *
  * These stand in for graphs that a model author would publish with the weights. The engine itself only consumes [[ModelGraph]].
  */
object Models:
  val bundled: Map[String, Hyper => ModelGraph] = Map("llama" -> Llama.graph, "qwen2" -> Qwen2.graph, "qwen3" -> Qwen3.graph, "gemma3" -> Gemma3.graph)

  def graphFor(gguf: GGUFFile): ModelGraph =
    val arch = gguf.getString("general.architecture").getOrElse("unknown")
    val build = bundled.getOrElse(arch, throw IllegalArgumentException(s"no bundled graph for architecture '$arch'; supply a graph file"))
    build(Hyper.read(gguf))

  /** Writes the graph of a GGUF model as text: `ExportGraph <model.gguf> <out.graph>`. */
  @main def ExportGraph(model: String, out: String): Unit =
    val gguf = io.computenode.cyfra.llama.gguf.GGUFReader.read(Path.of(model))
    try
      val graph = graphFor(gguf)
      Files.writeString(Path.of(out), ModelGraph.Text.write(graph))
      println(s"wrote ${graph.ops.length} ops to $out")
    finally gguf.close()
