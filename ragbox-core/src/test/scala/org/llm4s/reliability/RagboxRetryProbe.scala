package org.llm4s.reliability

import org.llm4s.error._
import org.llm4s.llmconnect.LLMClient
import org.llm4s.llmconnect.model.{
  AssistantMessage,
  Completion,
  CompletionOptions,
  Conversation,
  StreamedChunk,
  UserMessage
}
import org.llm4s.metrics.{ Metric, MetricsCollector }
import org.llm4s.types.ProviderModelTypes.{ ModelName, ProviderId }
import org.llm4s.types.Result
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant
import scala.collection.mutable.ListBuffer
import scala.concurrent.duration._
import scala.util.Try

/**
 * What an attempt's outcome does to the circuit and to the retry: a throw during a half-open probe (#3916), a
 * caller-side error (#3921) and a server's `Retry-After` longer than the client will wait (#3925).
 */
class RagboxRetryProbe extends AnyFlatSpec with Matchers {

  private val provider     = ProviderId("test")
  private val conversation = Conversation(List(UserMessage("test")))
  private val completion =
    Completion("id", Instant.EPOCH, ModelName("m"), AssistantMessage(content = "ok", toolCalls = List.empty))

  final private class Scripted(var behavior: () => Result[Completion]) extends LLMClient {
    var calls = 0
    override def complete(conversation: Conversation, options: CompletionOptions): Result[Completion] = {
      calls += 1
      behavior()
    }
    override def streamComplete(conversation: Conversation, options: CompletionOptions)(
      onChunk: StreamedChunk => Unit
    ): Result[Completion] = complete(conversation, options)
    override def contextWindow: Int       = 4096
    override def reserveCompletion: Int   = 512
    override def validate(): Result[Unit] = Right(())
    override def close(): Unit            = ()
  }


  "Ragbox defaults" should "record the waits on 429" in {
    for (error <- List(RateLimitError(provider), RateLimitError(provider, 3.seconds))) {
      val scripted = new Scripted(() => Left(error))
      var now = Instant.EPOCH
      val waits = ListBuffer.empty[FiniteDuration]
      val client = ReliableClient(scripted, "test", ReliabilityConfig.default)
        .withClock(() => now).withSleep(d => { waits += d; now = now.plusMillis(d.toMillis) })
      client.complete(conversation).isLeft shouldBe true
      println(s"PROBE header=${error.retryAfter} calls=${scripted.calls} waits=$waits elapsed=${now.toEpochMilli}")
      scripted.calls shouldBe 3
      waits.toList shouldBe List.fill(2)(error.retryAfter.getOrElse(30.seconds))
    }
  }
}
