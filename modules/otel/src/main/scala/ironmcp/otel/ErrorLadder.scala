package ironmcp
package otel

import io.circe.Json
import ironmcp.protocol.{CallToolResult, ContentBlock, JsonRpcMessage}

enum ErrorRung(val wire: String):
  case Ok extends ErrorRung("ok")
  case DudSuspect extends ErrorRung("dud_suspect")
  case ToolError extends ErrorRung("tool_error")
  case Protocol extends ErrorRung("protocol")

object ErrorLadder:
  /** Classifies the outcome of a `tools/call` request into its exact [[ErrorRung]]
    * according to priority order:
    * `Protocol` > `ToolError` (exception or `isError = true`) > `Ok` (`input_required`) > `DudSuspect` > `Ok`.
    */
  def classify(
      outcome: Either[Throwable, Option[JsonRpcMessage]],
      toolName: Option[String],
      dudDetector: DudDetector
  ): ErrorRung =
    outcome match
      case Right(Some(JsonRpcMessage.Failure(_, _))) => ErrorRung.Protocol
      case Left(_)                                   => ErrorRung.ToolError
      case Right(Some(JsonRpcMessage.Success(_, resultJson))) =>
        classifySuccess(resultJson, toolName, dudDetector)
      case Right(_) => ErrorRung.Ok

  /** Classifies a successful JSON-RPC `tools/call` result payload into its [[ErrorRung]]. */
  def classifySuccess(
      resultJson: Json,
      toolName: Option[String],
      dudDetector: DudDetector
  ): ErrorRung =
    if resultJson.hcursor.get[Boolean]("isError").getOrElse(false) then ErrorRung.ToolError
    else if resultJson.hcursor.get[String]("resultType").toOption.contains("input_required") then ErrorRung.Ok
    else
      resultJson.as[CallToolResult].toOption match
        case Some(callResult) if toolName.exists(t => dudDetector.isDud(t, callResult)) => ErrorRung.DudSuspect
        case _                                                                          => ErrorRung.Ok

trait DudDetector:
  def isDud(toolName: String, result: CallToolResult): Boolean

  def orElse(other: DudDetector): DudDetector =
    (toolName: String, result: CallToolResult) => this.isDud(toolName, result) || other.isDud(toolName, result)

object DudDetector:
  val never: DudDetector  = (_, _) => false
  val always: DudDetector = (_, _) => true

  /** Default dud heuristic: empty content blocks or explicit '(no matches)' text. */
  val default: DudDetector = (_, result) =>
    result.content.isEmpty || result.content.forall {
      case ContentBlock.Text(text, _, _) =>
        val trimmed = (text: String).trim
        trimmed == "(no matches)" || trimmed == "(empty)" || trimmed == "[]" || trimmed.isEmpty
      case _ => false
    }

  def matching(targetTool: String)(predicate: CallToolResult => Boolean): DudDetector =
    (name, result) => if name == targetTool then predicate(result) else false

  def apply(f: (String, CallToolResult) => Boolean): DudDetector =
    (name, result) => f(name, result)
