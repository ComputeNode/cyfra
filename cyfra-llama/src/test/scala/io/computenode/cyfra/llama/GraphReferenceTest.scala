package io.computenode.cyfra.llama

import io.computenode.cyfra.llama.gguf.GGUFReader
import io.computenode.cyfra.llama.graph.{GgufWeights, GraphSession, ModelGraph}
import io.computenode.cyfra.llama.graph.models.Models
import io.computenode.cyfra.runtime.VkCyfraRuntime
import munit.FunSuite

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Path, Paths}
import scala.concurrent.duration.*

/** Runs a model through the graph engine and compares with a llama.cpp reference.
  *
  * Inputs (environment):
  *   - LLAMA_MODEL_PATH: GGUF file with F16 weights
  *   - LLAMA_REF_JSON: llama.cpp output with `"prompt_tokens": [...]` and `"greedy": [...]`; `<name>.logits.f32` next to it holds the reference
  *     logits after the prompt
  *   - LLAMA_GRAPH: optional graph text file; when absent the graph is built from the GGUF metadata
  *   - LLAMA_MAX_SEQ_LEN: optional (default 64)
  */
class GraphReferenceTest extends FunSuite:
  override def munitTimeout: Duration = 60.minutes

  private val modelPath = sys.env.getOrElse("LLAMA_MODEL_PATH", "")
  private val refPath = sys.env.getOrElse("LLAMA_REF_JSON", "")
  private val maxSeqLen = sys.env.get("LLAMA_MAX_SEQ_LEN").map(_.toInt).getOrElse(64)

  private def intArray(json: String, key: String): Array[Int] =
    val pattern = ("\"" + key + "\"\\s*:\\s*\\[([^\\]]*)\\]").r
    pattern.findFirstMatchIn(json).map(_.group(1).split(",").map(_.trim).filter(_.nonEmpty).map(_.toInt)).getOrElse(Array.empty)

  private def readFloats(path: Path): Array[Float] =
    val bytes = ByteBuffer.wrap(Files.readAllBytes(path)).order(ByteOrder.LITTLE_ENDIAN)
    val out = new Array[Float](bytes.remaining() / 4)
    bytes.asFloatBuffer().get(out)
    out

  test("graph engine matches llama.cpp reference"):
    assume(modelPath.nonEmpty && Files.exists(Paths.get(modelPath)), "LLAMA_MODEL_PATH not set")
    assume(refPath.nonEmpty && Files.exists(Paths.get(refPath)), "LLAMA_REF_JSON not set")
    val json = Files.readString(Paths.get(refPath))
    val promptTokens = intArray(json, "prompt_tokens")
    val expected = intArray(json, "greedy")
    val referenceLogits = readFloats(Paths.get(refPath.stripSuffix(".json") + ".logits.f32"))

    val gguf = GGUFReader.read(Paths.get(modelPath))
    try
      val graph = sys.env.get("LLAMA_GRAPH") match
        case Some(file) => ModelGraph.Text.read(Files.readString(Paths.get(file)))
        case None       => Models.graphFor(gguf)
      println(s"graph '${graph.name}': ${graph.ops.length} ops, ${graph.widths.length} values")

      VkCyfraRuntime.using:
        summon[VkCyfraRuntime].withAllocation: allocation =>
          given io.computenode.cyfra.core.Allocation = allocation
          val session = GraphSession(graph, GgufWeights(gguf), maxSeqLen)

          val t0 = System.nanoTime()
          val logits = session.forward(promptTokens)
          val prefillMs = (System.nanoTime() - t0) / 1e6
          val maxDiff = logits.indices.map(i => math.abs(logits(i) - referenceLogits(i))).max
          val scale = referenceLogits.map(math.abs).max
          println(f"prefill ${promptTokens.length} tokens: $prefillMs%.0f ms (includes shader compilation)")
          println(f"logits after prompt: max |diff| $maxDiff%.4f, reference max |logit| $scale%.2f")
          println(s"top-5 engine   : ${logits.zipWithIndex.sortBy(-_._1).take(5).map(_._2).mkString(" ")}")
          println(s"top-5 reference: ${referenceLogits.zipWithIndex.sortBy(-_._1).take(5).map(_._2).mkString(" ")}")

          session.reset()
          val warm = System.nanoTime()
          session.forward(promptTokens)
          println(f"prefill again (shaders cached): ${(System.nanoTime() - warm) / 1e6}%.0f ms")
          session.reset()

          val start = System.nanoTime()
          var decodeStart = 0L
          var produced = 0
          val generated = session.generate(
            promptTokens,
            expected.length,
            _ =>
              if produced == 0 then decodeStart = System.nanoTime()
              produced += 1,
          )
          val seconds = (System.nanoTime() - start) / 1e9
          val decodeSeconds = (System.nanoTime() - decodeStart) / 1e9
          val matching = generated.zip(expected).takeWhile(_ == _).length
          println(s"expected : ${expected.mkString(" ")}")
          println(s"generated: ${generated.mkString(" ")}")
          println(s"matching prefix: $matching / ${expected.length}")
          println(
            f"generation: ${expected.length / seconds}%.2f tok/s including prefill, decode only ${(expected.length - 1) / decodeSeconds}%.2f tok/s",
          )
          val decode = session.pipelineFor(1)
          println(
            s"decode pipeline: ${decode.dispatches} dispatches, ${decode.slots.length} bindings; distinct shaders: ${session.compiler.kernelCount}",
          )
          assertEquals(generated.toSeq, expected.toSeq)
    finally gguf.close()
