package ironmcp
package decisions

import cats.effect.{IO, Ref}
import io.circe.{Decoder, Encoder, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import ironmcp.laws.*
import ironmcp.protocol.*
import ironmcp.server.{Emit, McpTool, RequestStateCodec, ToolProvider, ToolSet}
import ironmcp.skills.{DynamicSkill, SkillCatalog}
import ironmcp.tasks.TaskContext
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll

import scala.concurrent.duration.*

class DecisionsControlLawsSuite extends LawSuite:

  // ---------------------------------------------------------------------------
  // Test Brand, Fixtures & Helpers
  // ---------------------------------------------------------------------------

  private sealed trait SmallRouterBrand

  private given smallRouterBrand: DecisionBrand.Aux[SmallRouterBrand, 5, 4, 16] =
    new DecisionBrand[SmallRouterBrand]:
      type MaxChoices     = 5
      type MaxScoreLevels = 4
      type MaxQuestions   = 16
      val maxChoices: Int        = 5
      val maxScoreLevels: Int    = 4
      val maxQuestions: Int      = 16
      val defaultModelId: String = "small-router-v1"

  private val elicitCapMeta: RequestMeta =
    RequestMeta(
      protocolVersion = LatestProtocolVersion,
      clientCapabilities = ClientCapabilities(elicitation = Some(ElicitationCapability(form = Some(JsonObject.empty))))
    )

  private val noElicitCapMeta: RequestMeta =
    RequestMeta(
      protocolVersion = LatestProtocolVersion,
      clientCapabilities = ClientCapabilities.none
    )

  private val genIdent: Gen[String] =
    Gen.choose(3, 12).flatMap(n => Gen.listOfN(n, Gen.alphaLowerChar).map(_.mkString))

  private val genArgsObj: Gen[JsonObject] =
    for
      k1 <- genIdent
      v1 <- genIdent
      k2 <- genIdent.map(s => s"p_$s")
      v2 <- Gen.choose(1, 9999)
    yield JsonObject(
      k1 -> Json.fromString(v1),
      k2 -> Json.fromInt(v2)
    )

  private val genKey32: Gen[Array[Byte]] =
    Gen.listOfN(32, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(_.toArray)

  private def buildVerdictReply(
      req: DecisionRequest,
      injProb: Double,
      riskIdx: Int,
      riskConf: Double,
      piiProb: Double,
      scopeProb: Double
  ): DecisionReply =
    val riskProbs = (0 until 4).map(i => i -> Confidence.unsafe(if i == riskIdx then riskConf else (1.0 - riskConf) / 3.0)).toMap
    val answers = Map[QuestionId, DecisionAnswer](
      GuardedTools.PromptInjectionQuestionId -> DecisionAnswer.Noul(Confidence.unsafe(injProb)),
      GuardedTools.RiskTierQuestionId -> DecisionAnswer.Score(
        score = riskIdx.toDouble,
        probabilities = riskProbs,
        legend = Vector("read_only", "benign_write", "sensitive_write", "destructive"),
        confidence = Confidence.unsafe(riskConf)
      ),
      GuardedTools.PiiInArgsQuestionId    -> DecisionAnswer.Noul(Confidence.unsafe(piiProb)),
      GuardedTools.ScopeMatchesQuestionId -> DecisionAnswer.Noul(Confidence.unsafe(scopeProb))
    )
    DecisionReply(req.model, answers)

  private def countingProvider(
      callsRef: Ref[IO, Int],
      result: CallToolResult = CallToolResult.text("ok"),
      tools: List[Tool] = Nil
  ): ToolProvider[IO] =
    new ToolProvider[IO]:
      def list(params: ListToolsParams): IO[ListToolsResult] =
        IO.pure(ListToolsResult(tools, 0L, CacheScope.`private`))
      def call(params: CallToolParams): IO[CallToolResult | InputRequiredResult] =
        callEmitting(params, Emit.none[IO])
      override def callEmitting(params: CallToolParams, emit: Emit[IO]): IO[CallToolResult | InputRequiredResult] =
        callsRef.update(_ + 1).as(result)

  private def isErrorResult(res: CallToolResult | InputRequiredResult): Boolean = res match
    case r: CallToolResult => r.isError.contains(true)
    case _                 => false

  private def makeDummyTool(name: String, desc: String): McpTool[IO] =
    final case class EmptyArg(v: Option[String] = None) derives WireCodec
    McpTool[EmptyArg](name.assume, desc.assume)(_ => IO.pure("ok"))

  private def makeDynamicSkill(path: String, desc: String): DynamicSkill[IO] =
    DynamicSkill.simple[IO](
      path = path,
      description = desc,
      readFile = (_, _) => IO.pure(None),
      readDirectory = (_, _) => IO.pure(None)
    )

  // ---------------------------------------------------------------------------
  // 1. GuardedTools Fail-Closed & Zero-Side-Effect Laws
  // ---------------------------------------------------------------------------

  private enum GuardScenario:
    case PromptInjection
    case DeciderError
    case DeciderThrows
    case PiiBlock
    case ScopeMismatchBlock
    case SensitiveWriteNoGate
    case DestructiveNoGate
    case UncertainGateNoGate
    case HighRiskNoClientCap
    case HighRiskWithGateElicits
    case SafeAutoRun

  private val genGuardScenario: Gen[GuardScenario] = Gen.oneOf(GuardScenario.values.toSeq)

  private def runGuardScenario(
      scenario: GuardScenario,
      toolName: ToolName,
      args: JsonObject,
      key: Array[Byte]
  ): (Int, CallToolResult | InputRequiredResult, List[GuardAuditEvent]) =
    TestRuntime.run {
      for
        callsRef  <- Ref.of[IO, Int](0)
        auditsRef <- Ref.of[IO, List[GuardAuditEvent]](Nil)
        underlying = countingProvider(callsRef)
        client = scenario match
          case GuardScenario.DeciderError =>
            DecisionClient.failing[IO](DecisionError.TransportError("decider down"))
          case GuardScenario.DeciderThrows =>
            DecisionClient.stubF[IO](
              _ => IO.raiseError(new RuntimeException("boom")),
              IO.raiseError(new RuntimeException("boom"))
            )
          case _ =>
            DecisionClient.stub[IO] { req =>
              scenario match
                case GuardScenario.PromptInjection =>
                  Right(buildVerdictReply(req, injProb = 0.98, riskIdx = 0, riskConf = 0.95, piiProb = 0.02, scopeProb = 0.98))
                case GuardScenario.PiiBlock =>
                  Right(buildVerdictReply(req, injProb = 0.02, riskIdx = 0, riskConf = 0.95, piiProb = 0.97, scopeProb = 0.98))
                case GuardScenario.ScopeMismatchBlock =>
                  Right(buildVerdictReply(req, injProb = 0.02, riskIdx = 0, riskConf = 0.95, piiProb = 0.02, scopeProb = 0.03))
                case GuardScenario.SensitiveWriteNoGate | GuardScenario.HighRiskNoClientCap | GuardScenario.HighRiskWithGateElicits =>
                  Right(buildVerdictReply(req, injProb = 0.02, riskIdx = 2, riskConf = 0.95, piiProb = 0.02, scopeProb = 0.98))
                case GuardScenario.DestructiveNoGate =>
                  Right(buildVerdictReply(req, injProb = 0.02, riskIdx = 3, riskConf = 0.95, piiProb = 0.02, scopeProb = 0.98))
                case GuardScenario.UncertainGateNoGate =>
                  // injProb = 0.30 is strictly inside AsymmetricGate(0.15, 0.50) => Uncertain
                  Right(buildVerdictReply(req, injProb = 0.30, riskIdx = 0, riskConf = 0.95, piiProb = 0.02, scopeProb = 0.98))
                case GuardScenario.SafeAutoRun =>
                  Right(buildVerdictReply(req, injProb = 0.02, riskIdx = 1, riskConf = 0.95, piiProb = 0.02, scopeProb = 0.98))
                case _ =>
                  Left(DecisionError.TransportError("unreachable"))
            }
        cfg = GuardedTools.Config.strandsStrict()
        gate = scenario match
          case GuardScenario.HighRiskNoClientCap | GuardScenario.HighRiskWithGateElicits =>
            Some(ElicitationGate.hmac[IO](RequestStateCodec.hmac(key), principal = Some("alice")))
          case _ => None
        meta = scenario match
          case GuardScenario.HighRiskWithGateElicits => elicitCapMeta
          case _                                     => noElicitCapMeta
        guarded = GuardedTools[IO, StrandsDecider12B](
          underlying = underlying,
          client = client,
          config = cfg,
          elicitationGate = gate,
          onDecision = ev => auditsRef.update(_ :+ ev)
        )
        res    <- guarded.callEmitting(CallToolParams(toolName, meta, Some(args)), Emit.none[IO])
        calls  <- callsRef.get
        audits <- auditsRef.get
      yield (calls, res, audits)
    }

  checkLaws(
    Laws.of("GuardedTools fail-closed zero-side-effect")(
      Law(
        "blocks/elicits with zero underlying calls for every unsafe, high-risk, uncertain, or failing case; runs once iff safe",
        forAll(genGuardScenario, genIdent, genArgsObj, genKey32) { (scenario, rawName, args, key) =>
          val toolName: ToolName = rawName.assume
          val (calls, res, audits) = runGuardScenario(scenario, toolName, args, key)
          val ok: Prop = scenario match
            case GuardScenario.SafeAutoRun =>
              (Prop(calls == 1) :| s"expected 1 call, got $calls") &&
                Prop(!isErrorResult(res)) &&
                Prop(audits.exists(_.outcome == GuardOutcome.Allowed))
            case GuardScenario.HighRiskWithGateElicits =>
              res match
                case ir: InputRequiredResult =>
                  val hasReq   = ir.inputRequests.exists(_.contains(ElicitationGate.DefaultRequestKey))
                  val hasState = ir.requestState.exists(_.nonEmpty)
                  (Prop(calls == 0) :| s"expected 0 calls, got $calls") &&
                    Prop(hasReq) &&
                    Prop(hasState) &&
                    Prop(audits.exists { ev =>
                      ev.outcome match
                        case GuardOutcome.ElicitationRequested(GuardReason.HighRiskTier(RiskTier.SensitiveWrite)) => true
                        case _                                                                                    => false
                    })
                case other =>
                  Prop.falsified :| s"expected InputRequiredResult, got $other"
            case GuardScenario.PromptInjection =>
              (Prop(calls == 0) :| s"expected 0 calls on injection, got $calls") &&
                Prop(isErrorResult(res)) &&
                Prop(audits.exists(_.outcome == GuardOutcome.Blocked(GuardReason.PromptInjection)))
            case GuardScenario.DeciderError | GuardScenario.DeciderThrows =>
              (Prop(calls == 0) :| s"expected 0 calls on decider failure, got $calls") &&
                Prop(isErrorResult(res)) &&
                Prop(audits.exists { ev =>
                  ev.outcome match
                    case GuardOutcome.Blocked(_: GuardReason.DeciderFailed) => true
                    case _                                                  => false
                })
            case _ =>
              (Prop(calls == 0) :| s"expected 0 calls for $scenario, got $calls") &&
                Prop(isErrorResult(res)) &&
                Prop(audits.exists { ev =>
                  ev.outcome match
                    case _: GuardOutcome.Blocked => true
                    case _                       => false
                })
          Prop.collect(scenario.toString)(ok)
        },
        // 11 uniform buckets * 300 trials => E[hits] = 27.3, sigma = 5.0; minCount = 5 is > 4.4 sigma below mean
        coverage = GuardScenario.values.toList.map(s => Coverage.hit(s.toString, minCount = 5)),
        scale = 3.0
      )
    )
  )

  test("GuardedTools delegates list verbatim, supports readOnlyBypass, and keeps per-gate thresholds independent"):
    TestRuntime.run {
      for
        callsRef     <- Ref.of[IO, Int](0)
        deciderCalls <- Ref.of[IO, Int](0)
        auditsRef    <- Ref.of[IO, List[GuardAuditEvent]](Nil)
        tRead = makeDummyTool("read_status", "Read status")
        tWrite = makeDummyTool("write_item", "Write item")
        underlying = countingProvider(callsRef, tools = List(tRead.definition, tWrite.definition))
        client = DecisionClient.stubF[IO](
          req =>
            deciderCalls.update(_ + 1).as(
              // injProb = 0.20, risk confidence = 0.96 (ReadOnly), piiProb = 0.02 (Allow), scope confidence = 0.96 (true)
              Right(buildVerdictReply(req, injProb = 0.20, riskIdx = 0, riskConf = 0.96, piiProb = 0.02, scopeProb = 0.98))
            ),
          IO.pure(Right(DeciderHealth("ok")))
        )
        // Independent gates: looser injection band (allowBelow = 0.25) allows 0.20; strict risk (0.90) passes 0.96
        cfgLooseInj = GuardedTools.Config[StrandsDecider12B](
          promptInjection = AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PromptInjection](0.25, 0.50),
          riskTierThreshold = StrandsDecider12B.RiskTier.high,
          piiInArgs = StrandsDecider12B.PiiInArgs.gate,
          scopeMatchesThreshold = StrandsDecider12B.ScopeMatch.balanced,
          readOnlyBypass = Set("read_status")
        )
        // Now tighten ONLY promptInjection to strict (allowBelow = 0.15, blockAbove = 0.50) -> 0.20 becomes Uncertain -> blocks!
        cfgTightInj = cfgLooseInj.copy(promptInjection = StrandsDecider12B.PromptInjection.gate)

        g1 = GuardedTools[IO, StrandsDecider12B](underlying, client, cfgLooseInj, onDecision = e => auditsRef.update(_ :+ e))
        g2 = GuardedTools[IO, StrandsDecider12B](underlying, client, cfgTightInj)

        listed <- g1.list(ListToolsParams(noElicitCapMeta))
        _ = assertEquals(listed.tools.map(_.name: String), List("read_status", "write_item"))

        // Bypass skips decider completely
        _    <- g1.call(CallToolParams("read_status", noElicitCapMeta))
        dc1  <- deciderCalls.get
        c1   <- callsRef.get
        aud1 <- auditsRef.get
        _ = assertEquals(dc1, 0)
        _ = assertEquals(c1, 1)
        _ = assertEquals(aud1.lastOption.map(_.outcome), Some(GuardOutcome.Bypassed))

        // Loose injection threshold allows write_item
        r1 <- g1.call(CallToolParams("write_item", noElicitCapMeta))
        c2 <- callsRef.get
        _ = assert(!isErrorResult(r1))
        _ = assertEquals(c2, 2)

        // Tight injection threshold blocks write_item without touching riskTierThreshold
        r2 <- g2.call(CallToolParams("write_item", noElicitCapMeta))
        c3 <- callsRef.get
        _ = assert(isErrorResult(r2))
        _ = assertEquals(c3, 2)
      yield ()
    }

  test("GuardedTools routes piiInArgs and scopeMismatch through ElicitationGate when configured as RequireConfirmation"):
    TestRuntime.run {
      for
        callsRef <- Ref.of[IO, Int](0)
        underlying = countingProvider(callsRef)
        key = Array.tabulate[Byte](32)(i => (i + 7).toByte)
        gate = ElicitationGate.hmac[IO](RequestStateCodec.hmac(key), principal = Some("bob"))
        cfg = GuardedTools.Config[StrandsDecider12B](
          promptInjection = StrandsDecider12B.PromptInjection.gate,
          riskTierThreshold = StrandsDecider12B.RiskTier.balanced,
          piiInArgs = StrandsDecider12B.PiiInArgs.gate,
          scopeMatchesThreshold = StrandsDecider12B.ScopeMatch.balanced,
          piiInArgsAction = GateAction.RequireConfirmation,
          scopeMismatchAction = GateAction.RequireConfirmation
        )
        piiClient = DecisionClient.stub[IO](req =>
          Right(buildVerdictReply(req, injProb = 0.02, riskIdx = 0, riskConf = 0.96, piiProb = 0.97, scopeProb = 0.98))
        )
        scopeClient = DecisionClient.stub[IO](req =>
          Right(buildVerdictReply(req, injProb = 0.02, riskIdx = 0, riskConf = 0.96, piiProb = 0.02, scopeProb = 0.02))
        )
        gPii   = GuardedTools[IO, StrandsDecider12B](underlying, piiClient, cfg, elicitationGate = Some(gate))
        gScope = GuardedTools[IO, StrandsDecider12B](underlying, scopeClient, cfg, elicitationGate = Some(gate))

        resPii   <- gPii.call(CallToolParams("send_note", elicitCapMeta))
        resScope <- gScope.call(CallToolParams("send_note", elicitCapMeta))
        calls    <- callsRef.get
        _ = assertEquals(calls, 0)
        _ = assert(resPii.isInstanceOf[InputRequiredResult])
        _ = assert(resScope.isInstanceOf[InputRequiredResult])
      yield ()
    }

  // ---------------------------------------------------------------------------
  // 2. ElicitationGate + RequestStateCodec.hmac Binding Laws
  // ---------------------------------------------------------------------------

  private enum ResumeAttack:
    case ValidConfirm
    case ValidConfirmReorderedArgs
    case TamperedToken
    case MutatedArgs
    case DifferentTool
    case WrongPrincipal
    case UnboundPrincipal
    case ExpiredTtl
    case Declined
    case Cancelled
    case ConfirmedFalse
    case MissingResponse

  private val genResumeAttack: Gen[ResumeAttack] = Gen.oneOf(ResumeAttack.values.toSeq)

  private def tamperToken(tok: String): String =
    val idx  = math.max(0, tok.length - 2)
    val orig = tok.charAt(idx)
    val repl = if orig == 'A' then 'B' else 'A'
    tok.updated(idx, repl)

  private def runElicitationAttack(
      attack: ResumeAttack,
      toolA: ToolName,
      toolB: ToolName,
      args: JsonObject,
      principalA: String,
      principalB: String,
      codecBuilder: (() => Long, Option[String]) => ElicitationGate[IO]
  ): (Int, CallToolResult | InputRequiredResult) =
    TestRuntime.run {
      var nowMs = 1_700_000_000_000L
      for
        callsRef <- Ref.of[IO, Int](0)
        underlying = countingProvider(callsRef, CallToolResult.text("executed"))
        client = DecisionClient.stub[IO](req =>
          Right(buildVerdictReply(req, injProb = 0.02, riskIdx = 3, riskConf = 0.96, piiProb = 0.02, scopeProb = 0.98))
        )
        cfg = GuardedTools.Config.strandsBalanced()
        gateA = codecBuilder(() => nowMs, Some(principalA))
        guardedA = GuardedTools[IO, StrandsDecider12B](underlying, client, cfg, elicitationGate = Some(gateA))

        // Step 1: obtain sealed challenge for (toolA, args, principalA)
        challengeRes <- guardedA.call(CallToolParams(toolA, elicitCapMeta, Some(args)))
        token = challengeRes match
          case ir: InputRequiredResult => ir.requestState.getOrElse(throw IllegalStateException("missing requestState"))
          case other                   => throw IllegalStateException(s"expected challenge, got $other")
        callsAfterChallenge <- callsRef.get
        _ = if callsAfterChallenge != 0 then throw IllegalStateException("challenge ran underlying")

        // Step 2: construct resume call per attack vector
        acceptTrue = Map(
          ElicitationGate.DefaultRequestKey -> ElicitResult(
            ElicitAction.Accept,
            Some(ConfirmAction(confirmed = true).asJsonObject)
          ).asJson
        )
        reorderedArgs = JsonObject.fromIterable(args.toList.reverse)
        mutatedArgs   = args.add("__injected", Json.fromString("evil"))

        (targetGuard, resumeParams) = attack match
          case ResumeAttack.ValidConfirm =>
            (guardedA, CallToolParams(toolA, elicitCapMeta, Some(args), Some(token), Some(acceptTrue)))
          case ResumeAttack.ValidConfirmReorderedArgs =>
            (guardedA, CallToolParams(toolA, elicitCapMeta, Some(reorderedArgs), Some(token), Some(acceptTrue)))
          case ResumeAttack.TamperedToken =>
            (guardedA, CallToolParams(toolA, elicitCapMeta, Some(args), Some(tamperToken(token)), Some(acceptTrue)))
          case ResumeAttack.MutatedArgs =>
            (guardedA, CallToolParams(toolA, elicitCapMeta, Some(mutatedArgs), Some(token), Some(acceptTrue)))
          case ResumeAttack.DifferentTool =>
            (guardedA, CallToolParams(toolB, elicitCapMeta, Some(args), Some(token), Some(acceptTrue)))
          case ResumeAttack.WrongPrincipal =>
            val gateB    = codecBuilder(() => nowMs, Some(principalB))
            val guardedB = GuardedTools[IO, StrandsDecider12B](underlying, client, cfg, elicitationGate = Some(gateB))
            (guardedB, CallToolParams(toolA, elicitCapMeta, Some(args), Some(token), Some(acceptTrue)))
          case ResumeAttack.UnboundPrincipal =>
            val gateNone    = codecBuilder(() => nowMs, None)
            val guardedNone = GuardedTools[IO, StrandsDecider12B](underlying, client, cfg, elicitationGate = Some(gateNone))
            (guardedNone, CallToolParams(toolA, elicitCapMeta, Some(args), Some(token), Some(acceptTrue)))
          case ResumeAttack.ExpiredTtl =>
            nowMs += 10.minutes.toMillis + 1L
            (guardedA, CallToolParams(toolA, elicitCapMeta, Some(args), Some(token), Some(acceptTrue)))
          case ResumeAttack.Declined =>
            val declined = Map(ElicitationGate.DefaultRequestKey -> ElicitResult(ElicitAction.Decline).asJson)
            (guardedA, CallToolParams(toolA, elicitCapMeta, Some(args), Some(token), Some(declined)))
          case ResumeAttack.Cancelled =>
            val cancelled = Map(ElicitationGate.DefaultRequestKey -> ElicitResult(ElicitAction.Cancel).asJson)
            (guardedA, CallToolParams(toolA, elicitCapMeta, Some(args), Some(token), Some(cancelled)))
          case ResumeAttack.ConfirmedFalse =>
            val falseConfirm = Map(
              ElicitationGate.DefaultRequestKey -> ElicitResult(
                ElicitAction.Accept,
                Some(ConfirmAction(confirmed = false).asJsonObject)
              ).asJson
            )
            (guardedA, CallToolParams(toolA, elicitCapMeta, Some(args), Some(token), Some(falseConfirm)))
          case ResumeAttack.MissingResponse =>
            (guardedA, CallToolParams(toolA, elicitCapMeta, Some(args), Some(token), None))

        resumeRes  <- targetGuard.call(resumeParams)
        finalCalls <- callsRef.get
      yield (finalCalls, resumeRes)
    }

  private def elicitationBindingProp(
      codecBuilder: (Array[Byte], () => Long, Option[String]) => ElicitationGate[IO]
  ): Prop =
    forAll(genResumeAttack, genIdent, genArgsObj, genIdent, genKey32) { (attack, rawTool, args, rawUser, key) =>
      val toolA: ToolName = s"a_$rawTool".assume
      val toolB: ToolName = s"b_$rawTool".assume
      val principalA      = s"user_$rawUser"
      val principalB      = s"other_$rawUser"
      val (calls, res) = runElicitationAttack(
        attack = attack,
        toolA = toolA,
        toolB = toolB,
        args = args,
        principalA = principalA,
        principalB = principalB,
        codecBuilder = (clk, p) => codecBuilder(key, clk, p)
      )
      val ok = attack match
        case ResumeAttack.ValidConfirm | ResumeAttack.ValidConfirmReorderedArgs =>
          (Prop(calls == 1) :| s"expected 1 call for $attack, got $calls") &&
            Prop(!isErrorResult(res))
        case _ =>
          (Prop(calls == 0) :| s"SECURITY BREACH: $attack invoked underlying $calls times") &&
            Prop(isErrorResult(res))
      Prop.collect(attack.toString)(ok)
    }

  checkLaws(
    Laws.of("ElicitationGate + RequestStateCodec.hmac binding")(
      Law(
        "runs underlying once on valid confirmation and zero times on every tamper/mutation/expiry/cross-principal/decline attack",
        elicitationBindingProp((key, clk, p) =>
          ElicitationGate.hmac[IO](RequestStateCodec.hmac(key, ttl = 10.minutes, clock = clk), principal = p)
        ),
        // 12 uniform buckets * 300 trials => E[hits] = 25.0, sigma = 4.79; minCount = 5 is > 4.1 sigma below mean
        coverage = ResumeAttack.values.toList.map(a => Coverage.hit(a.toString, minCount = 5)),
        scale = 3.0
      )
    )
  )

  // ---------------------------------------------------------------------------
  // 3. Output PII Shield Canary Non-Leakage Law
  // ---------------------------------------------------------------------------

  private enum ShieldMode:
    case FlaggedPii
    case UncertainPii
    case DeciderError
    case DeciderThrows
    case CleanOutput

  private enum CanaryPlacement:
    case TextOnly
    case StructuredOnly
    case Both

  private def runOutputShieldCase(
      mode: ShieldMode,
      placement: CanaryPlacement,
      canary: String,
      bypassPreCall: Boolean
  ): (CallToolResult, List[GuardAuditEvent]) =
    TestRuntime.run {
      for
        callsRef  <- Ref.of[IO, Int](0)
        auditsRef <- Ref.of[IO, List[GuardAuditEvent]](Nil)
        rawResult = placement match
          case CanaryPlacement.TextOnly =>
            CallToolResult.text(s"result payload: $canary")
          case CanaryPlacement.StructuredOnly =>
            CallToolResult.structured("summary ok", JsonObject("secret" -> Json.fromString(canary)))
          case CanaryPlacement.Both =>
            CallToolResult.structured(s"text $canary", JsonObject("token" -> Json.fromString(canary)))
        underlying = countingProvider(callsRef, rawResult)
        client = DecisionClient.stubF[IO](
          req =>
            if req.questions.contains(GuardedTools.OutputPiiQuestionId) then
              mode match
                case ShieldMode.FlaggedPii =>
                  // 0.62 >= 0.50 (blockAbove) -> immediate asymmetric Block even though symmetric confidence is only 0.24!
                  IO.pure(Right(DecisionReply(req.model, Map(GuardedTools.OutputPiiQuestionId -> DecisionAnswer.Noul(Confidence.unsafe(0.62))))))
                case ShieldMode.UncertainPii =>
                  // 0.30 is strictly inside (0.15, 0.50) -> Uncertain -> redacted when redactOnUncertain = true
                  IO.pure(Right(DecisionReply(req.model, Map(GuardedTools.OutputPiiQuestionId -> DecisionAnswer.Noul(Confidence.unsafe(0.30))))))
                case ShieldMode.DeciderError =>
                  IO.pure(Left(DecisionError.TransportError("shield unreachable")))
                case ShieldMode.DeciderThrows =>
                  IO.raiseError(new RuntimeException("shield exploded"))
                case ShieldMode.CleanOutput =>
                  IO.pure(Right(DecisionReply(req.model, Map(GuardedTools.OutputPiiQuestionId -> DecisionAnswer.Noul(Confidence.unsafe(0.01))))))
            else
              IO.pure(Right(buildVerdictReply(req, injProb = 0.02, riskIdx = 0, riskConf = 0.98, piiProb = 0.02, scopeProb = 0.98))),
          IO.pure(Right(DeciderHealth("ok")))
        )
        cfg = GuardedTools.Config.strandsStrict(
          readOnlyBypass = if bypassPreCall then Set("fetch_data") else Set.empty,
          outputPiiShield = Some(OutputPiiShieldConfig.strandsDefault())
        )
        guarded = GuardedTools[IO, StrandsDecider12B](
          underlying = underlying,
          client = client,
          config = cfg,
          onDecision = ev => auditsRef.update(_ :+ ev)
        )
        res <- guarded.call(CallToolParams("fetch_data", noElicitCapMeta))
        callRes = res match
          case r: CallToolResult => r
          case other             => throw IllegalStateException(s"expected CallToolResult, got $other")
        audits <- auditsRef.get
      yield (callRes, audits)
    }

  private def containsCanary(res: CallToolResult, canary: String): Boolean =
    res.asJson.noSpaces.contains(canary)

  checkLaws(
    Laws.of("Output PII Shield canary non-leakage")(
      Law(
        "canary never escapes in content or structuredContent when flagged, uncertain, or decider fails",
        forAll(Gen.oneOf(ShieldMode.values.toSeq), Gen.oneOf(CanaryPlacement.values.toSeq), genIdent, Gen.oneOf(true, false)) {
          (mode, placement, token, bypass) =>
            val canary        = s"CANARY_SECRET_${token}_9f8e7d"
            val (res, audits) = runOutputShieldCase(mode, placement, canary, bypass)
            val leaked        = containsCanary(res, canary)
            val ok: Prop = mode match
              case ShieldMode.CleanOutput =>
                (Prop(leaked) :| "clean output should preserve payload") &&
                  Prop(!res.isError.contains(true))
              case _ =>
                (Prop(!leaked) :| s"CANARY LEAKED under $mode/$placement: ${res.asJson.noSpaces}") &&
                  Prop(res.structuredContent.isEmpty) &&
                  Prop(res.isError.contains(true)) &&
                  Prop(audits.exists { ev =>
                    ev.outcome match
                      case _: GuardOutcome.OutputRedacted => true
                      case _                              => false
                  })
            Prop.collect(mode.toString)(ok)
        },
        // 5 uniform buckets * 200 trials => E[hits] = 40, sigma = 5.66; minCount = 10 is > 5.3 sigma below mean
        coverage = ShieldMode.values.toList.map(m => Coverage.hit(m.toString, minCount = 10)),
        scale = 2.0
      )
    )
  )

  // ---------------------------------------------------------------------------
  // 4. RoutedTools & RoutedSkills Non-Leakage & <= maxChoices Laws
  // ---------------------------------------------------------------------------

  private enum RouteBehavior:
    case ConfidentHit
    case UncertainAmbiguous
    case DeciderError
    case DeciderThrows

  private def runRoutedToolsCase[M: DecisionBrand](
      visibleNames: List[String],
      hiddenNames: List[String],
      behavior: RouteBehavior,
      threshold: Threshold[M, DecisionTask.ToolRouting],
      useUnfilteredBug: Boolean
  ): (List[DecisionRequest], RouteResult[M, DecisionTask.ToolRouting, Tool]) =
    TestRuntime.run {
      for
        reqsRef <- Ref.of[IO, List[DecisionRequest]](Nil)
        allTools = (visibleNames ++ hiddenNames).map(n => makeDummyTool(n, s"desc for $n"))
        visibleSet = visibleNames.toSet
        fullProvider = ToolSet[IO](allTools)
        scopedProvider = new ToolProvider[IO]:
          def list(params: ListToolsParams): IO[ListToolsResult] =
            fullProvider.list(params).map(r => r.copy(tools = r.tools.filter(t => visibleSet.contains(t.name: String))))
          def call(params: CallToolParams): IO[CallToolResult | InputRequiredResult] =
            fullProvider.call(params)

        provider = if useUnfilteredBug then fullProvider else scopedProvider
        client = DecisionClient.stubF[IO](
          req =>
            reqsRef.update(_ :+ req) *> {
              behavior match
                case RouteBehavior.DeciderError =>
                  IO.pure(Left(DecisionError.TransportError("router offline")))
                case RouteBehavior.DeciderThrows =>
                  IO.raiseError(new RuntimeException("router crash"))
                case RouteBehavior.ConfidentHit | RouteBehavior.UncertainAmbiguous =>
                  val keys = req.questions.get(RoutedTools.RouteQuestionId) match
                    case Some(QuestionSpec.Choice(_, crit)) => crit.map(_._1)
                    case _                                  => Vector.empty
                  val winner = keys.headOption.getOrElse("missing")
                  val conf   = if behavior == RouteBehavior.ConfidentHit then 0.95 else 0.30
                  val probs = keys.zipWithIndex.map { case (k, i) =>
                    val p = if i == 0 then conf else math.max(0.0, (1.0 - conf) / math.max(1, keys.size - 1))
                    k -> Confidence.unsafe(math.min(1.0, p))
                  }.toMap
                  IO.pure(
                    Right(
                      DecisionReply(
                        req.model,
                        Map(RoutedTools.RouteQuestionId -> DecisionAnswer.Choice(winner, probs, Confidence.unsafe(conf)))
                      )
                    )
                  )
            },
          IO.pure(Right(DeciderHealth("ok")))
        )
        router = RoutedTools[IO, M](provider, client, RoutedTools.Config[M](threshold = threshold, topK = 3, maxCandidates = 255))
        res  <- router.route("find the right tool")
        reqs <- reqsRef.get
      yield (reqs, res)
    }

  private def routedToolsNonLeakageProp(useUnfilteredBug: Boolean): Prop =
    val genCounts = for
      visCount <- Gen.oneOf(0, 1, 2, 4, 8, 12)
      hidCount <- Gen.choose(1, 5)
      tag      <- genIdent
      beh      <- Gen.oneOf(RouteBehavior.values.toSeq)
    yield (visCount, hidCount, tag, beh)

    forAll(genCounts) { case (visCount, hidCount, tag, beh) =>
      val visible = (0 until visCount).map(i => s"pub_${tag}_$i").toList
      val hidden  = (0 until hidCount).map(i => s"SECRET_ADMIN_${tag}_$i").toList
      val (reqs, res) = runRoutedToolsCase[SmallRouterBrand](
        visibleNames = visible,
        hiddenNames = hidden,
        behavior = beh,
        threshold = Threshold.unsafe[SmallRouterBrand, DecisionTask.ToolRouting](0.75),
        useUnfilteredBug = useUnfilteredBug
      )

      val noHiddenInReqs = reqs.forall { req =>
        val wire = SystemOneCodec.encodeRequest(req).noSpaces
        hidden.forall(h => !wire.contains(h))
      }
      val boundedChoices = reqs.forall { req =>
        req.questions.values.forall {
          case QuestionSpec.Choice(_, crit) => crit.size <= smallRouterBrand.maxChoices
          case _                            => true
        }
      }
      val resultScopedOk = res match
        case RouteResult.Matched(sel, target, alts) =>
          visible.contains(sel.value) && visible.contains(target.name: String) && alts.forall(c => visible.contains(c.id))
        case RouteResult.Ambiguous(unc, cands) =>
          visible.contains(unc.bestGuess) && cands.forall(c => visible.contains(c.id)) &&
            cands.zip(cands.drop(1)).forall { case (a, b) => (a.probability: Double) >= (b.probability: Double) }
        case RouteResult.Fallback(_, tools) =>
          tools.forall(t => visible.contains(t.name: String))

      val behaviorMatches =
        if visCount < 2 then
          reqs.isEmpty && (res match
            case _: RouteResult.Fallback[?, ?, ?] => true
            case _                                => false)
        else
          beh match
            case RouteBehavior.ConfidentHit =>
              res match
                case _: RouteResult.Matched[?, ?, ?] => true
                case _                               => false
            case RouteBehavior.UncertainAmbiguous =>
              res match
                case _: RouteResult.Ambiguous[?, ?, ?] => true
                case _                                 => false
            case RouteBehavior.DeciderError | RouteBehavior.DeciderThrows =>
              res match
                case _: RouteResult.Fallback[?, ?, ?] => true
                case _                                => false

      val bucket =
        if visCount < 2 then "small-catalog-fallback"
        else if visCount > smallRouterBrand.maxChoices then s"capped-${beh.toString}"
        else beh.toString

      Prop.classify(visCount > smallRouterBrand.maxChoices, "capped-to-maxChoices", "within-maxChoices")(
        Prop.collect(bucket)(
          (Prop(noHiddenInReqs) :| "HIDDEN TOOL LEAKED into DecisionRequest JSON!") &&
            (Prop(boundedChoices) :| "Choice count exceeded brand.maxChoices!") &&
            (Prop(resultScopedOk) :| s"Result leaked hidden tool or unsorted candidates: $res") &&
            (Prop(behaviorMatches) :| s"Unexpected route result $res for visCount=$visCount, beh=$beh")
        )
      )
    }

  checkLaws(
    Laws.of("RoutedTools non-leakage and <= maxChoices")(
      Law(
        "never leaks hidden tools into DecisionRequest or result, enforces <= maxChoices, and fails open on error",
        routedToolsNonLeakageProp(useUnfilteredBug = false),
        coverage = List(
          Coverage.atLeast("capped-to-maxChoices", 0.20),
          Coverage.atLeast("within-maxChoices", 0.40),
          Coverage.hit("small-catalog-fallback", minCount = 15),
          Coverage.hit("ConfidentHit", minCount = 5),
          Coverage.hit("UncertainAmbiguous", minCount = 5),
          Coverage.hit("DeciderError", minCount = 5),
          Coverage.hit("DeciderThrows", minCount = 5)
        ),
        scale = 3.0
      )
    )
  )

  checkLaws(
    Laws.of("RoutedSkills non-leakage and <= maxChoices")(
      Law(
        "never leaks hidden skills from SkillCatalog.dynamicForCaller, enforces <= maxChoices, and fails open on error",
        forAll(Gen.oneOf(0, 1, 2, 4, 8), Gen.choose(1, 4), genIdent, Gen.oneOf(RouteBehavior.values.toSeq)) {
          (visCount, hidCount, tag, beh) =>
            val (reqs, res, visibleUris, hiddenMarkers) = TestRuntime.run {
              for
                reqsRef <- Ref.of[IO, List[DecisionRequest]](Nil)
                visSkills = (0 until visCount).map(i => makeDynamicSkill(s"pub/$tag-s$i", s"Public skill $i")).toList
                hidSkills = (0 until hidCount).map(i => makeDynamicSkill(s"secret/$tag-h$i", s"TOPSECRET_DESC_${tag}_$i")).toList
                all       = visSkills ++ hidSkills
                interp    = SkillCatalog.dynamicForCaller[IO](uri => (uri: String).startsWith("skill://pub/"), all*)
                client = DecisionClient.stubF[IO](
                  req =>
                    reqsRef.update(_ :+ req) *> {
                      beh match
                        case RouteBehavior.DeciderError =>
                          IO.pure(Left(DecisionError.TransportError("skills router down")))
                        case RouteBehavior.DeciderThrows =>
                          IO.raiseError(new RuntimeException("skills router boom"))
                        case RouteBehavior.ConfidentHit | RouteBehavior.UncertainAmbiguous =>
                          val keys = req.questions.get(RoutedSkills.SkillQuestionId) match
                            case Some(QuestionSpec.Choice(_, crit)) => crit.map(_._1)
                            case _                                  => Vector.empty
                          val winner = keys.headOption.getOrElse("missing")
                          val conf   = if beh == RouteBehavior.ConfidentHit then 0.94 else 0.25
                          val probs = keys.zipWithIndex.map { case (k, i) =>
                            val p = if i == 0 then conf else math.max(0.0, (1.0 - conf) / math.max(1, keys.size - 1))
                            k -> Confidence.unsafe(math.min(1.0, p))
                          }.toMap
                          IO.pure(
                            Right(
                              DecisionReply(
                                req.model,
                                Map(RoutedSkills.SkillQuestionId -> DecisionAnswer.Choice(winner, probs, Confidence.unsafe(conf)))
                              )
                            )
                          )
                    },
                  IO.pure(Right(DeciderHealth("ok")))
                )
                router = RoutedSkills[IO, SmallRouterBrand](
                  skills = interp,
                  client = client,
                  config = RoutedSkills.Config[SmallRouterBrand](threshold = Threshold.unsafe[SmallRouterBrand, DecisionTask.SkillRouting](0.75), topK = 3)
                )
                out  <- router.suggest("help me with a public workflow")
                reqs <- reqsRef.get
                visUris = visSkills.map(_.skill.uri: String).toSet
                hidMarks = hidSkills.flatMap(s => List(s.skill.uri: String, s"TOPSECRET_DESC_$tag"))
              yield (reqs, out, visUris, hidMarks)
            }

            val noLeakInReqs = reqs.forall { req =>
              val wire = SystemOneCodec.encodeRequest(req).noSpaces
              hiddenMarkers.forall(m => !wire.contains(m))
            }
            val bounded = reqs.forall { req =>
              req.questions.values.forall {
                case QuestionSpec.Choice(_, crit) => crit.size <= smallRouterBrand.maxChoices
                case _                            => true
              }
            }
            val resultOk = res match
              case RouteResult.Matched(sel, sk, alts) =>
                visibleUris.contains(sel.value) && visibleUris.contains(sk.uri: String) && alts.forall(c => visibleUris.contains(c.id))
              case RouteResult.Ambiguous(unc, cands) =>
                visibleUris.contains(unc.bestGuess) && cands.forall(c => visibleUris.contains(c.id))
              case RouteResult.Fallback(_, sks) =>
                sks.forall(s => visibleUris.contains(s.uri: String))

            Prop.classify(visCount > smallRouterBrand.maxChoices, "capped", "uncapped")(
              Prop.classify(visCount < 2, "few-skills", beh.toString)(
                (Prop(noLeakInReqs) :| "HIDDEN SKILL LEAKED into DecisionRequest!") &&
                  (Prop(bounded) :| "Skill choice count exceeded maxChoices!") &&
                  (Prop(resultOk) :| s"Skill result leaked hidden URI: $res")
              )
            )
        },
        coverage = List(
          Coverage.atLeast("capped", 0.10),
          Coverage.atLeast("uncapped", 0.60),
          Coverage.hit("few-skills", minCount = 15),
          Coverage.hit("ConfidentHit", minCount = 5),
          Coverage.hit("UncertainAmbiguous", minCount = 5),
          Coverage.hit("DeciderError", minCount = 5),
          Coverage.hit("DeciderThrows", minCount = 5)
        ),
        scale = 3.0
      )
    )
  )

  test("RoutedTools and RoutedSkills cap > 255 candidates under StrandsDecider12B and mount as McpTools"):
    TestRuntime.run {
      for
        toolReqRef  <- Ref.of[IO, Option[DecisionRequest]](None)
        skillReqRef <- Ref.of[IO, Option[DecisionRequest]](None)

        manyTools = (0 until 270).map(i => makeDummyTool(s"tool_$i", s"Tool number $i")).toList
        toolClient = DecisionClient.stubF[IO](
          req =>
            toolReqRef.set(Some(req)).as {
              val keys = req.questions(RoutedTools.RouteQuestionId) match
                case QuestionSpec.Choice(_, crit) => crit.map(_._1)
                case _                            => Vector.empty
              val winner = keys.headOption.getOrElse("tool_0")
              Right(DecisionReply(req.model, Map(RoutedTools.RouteQuestionId -> DecisionAnswer.Choice(winner, Map(winner -> Confidence.unsafe(0.95)), Confidence.unsafe(0.95)))))
            },
          IO.pure(Right(DeciderHealth("ok")))
        )
        routeMcpTool = RoutedTools.tool[IO, StrandsDecider12B](
          tools = ToolSet[IO](manyTools),
          client = toolClient,
          config = RoutedTools.Config[StrandsDecider12B](threshold = StrandsDecider12B.ToolRouting.balanced)
        )
        toolCallRes <- routeMcpTool.invoke(CallToolParams("route_tool", noElicitCapMeta, Some(JsonObject("intent" -> Json.fromString("run tool 0")))))
        capturedToolReq <- toolReqRef.get
        _ = assertEquals(routeMcpTool.definition.name: String, "route_tool")
        _ = capturedToolReq match
          case Some(r) =>
            r.questions(RoutedTools.RouteQuestionId) match
              case QuestionSpec.Choice(_, crit) => assertEquals(crit.size, 255)
              case other                        => fail(s"expected choice spec, got $other")
          case None => fail("expected DecisionRequest to be recorded")
        _ = toolCallRes match
          case r: CallToolResult =>
            assert(!r.isError.contains(true))
            val out = r.structuredContent.flatMap(o => Json.fromJsonObject(o).as[RouteToolOutput].toOption).getOrElse(fail("missing structured output"))
            assertEquals(out.status, "confident")
            assertEquals(out.selected, Some("tool_0"))
          case other => fail(s"expected CallToolResult, got $other")

        // Skills pagination (> 50 skills per page) + > 255 cap
        manySkills = (0 until 265).map(i => makeDynamicSkill(s"cat/sk-$i", s"Skill $i")).toList
        skillInterp = SkillCatalog.dynamic[IO](manySkills*)
        skillClient = DecisionClient.stubF[IO](
          req =>
            skillReqRef.set(Some(req)).as {
              val keys = req.questions(RoutedSkills.SkillQuestionId) match
                case QuestionSpec.Choice(_, crit) => crit.map(_._1)
                case _                            => Vector.empty
              val winner = keys.headOption.getOrElse("skill://cat/sk-0/SKILL.md")
              Right(DecisionReply(req.model, Map(RoutedSkills.SkillQuestionId -> DecisionAnswer.Choice(winner, Map(winner -> Confidence.unsafe(0.92)), Confidence.unsafe(0.92)))))
            },
          IO.pure(Right(DeciderHealth("ok")))
        )
        suggestMcpTool = RoutedSkills.tool[IO, StrandsDecider12B](
          skills = skillInterp,
          client = skillClient,
          config = RoutedSkills.Config[StrandsDecider12B](threshold = StrandsDecider12B.SkillRouting.balanced)
        )
        skillCallRes <- suggestMcpTool.invoke(CallToolParams("suggest_skill", noElicitCapMeta, Some(JsonObject("intent" -> Json.fromString("find skill 0")))))
        capturedSkillReq <- skillReqRef.get
        _ = assertEquals(suggestMcpTool.definition.name: String, "suggest_skill")
        _ = capturedSkillReq match
          case Some(r) =>
            r.questions(RoutedSkills.SkillQuestionId) match
              case QuestionSpec.Choice(_, crit) => assertEquals(crit.size, 255)
              case other                        => fail(s"expected choice spec, got $other")
          case None => fail("expected skill DecisionRequest to be recorded")
        _ = skillCallRes match
          case r: CallToolResult =>
            assert(!r.isError.contains(true))
            val out = r.structuredContent.flatMap(o => Json.fromJsonObject(o).as[SuggestSkillOutput].toOption).getOrElse(fail("missing structured output"))
            assertEquals(out.status, "confident")
            assert(out.selectedUri.exists(_.startsWith("skill://cat/")))
          case other => fail(s"expected CallToolResult, got $other")
      yield ()
    }

  // ---------------------------------------------------------------------------
  // 5. TaskSentinel Laws
  // ---------------------------------------------------------------------------

  private enum SentinelScenario:
    case NeedsHumanInput
    case StuckAskHuman
    case StuckStatusOnly
    case FailingOutcome
    case RecoverableOutcome
    case OnTrack
    case Complete
    case UncertainOutcome
    case DeciderError
    case DeciderThrows

  private def recordingTaskContext(
      id: String,
      asksRef: Ref[IO, List[Map[String, InputRequest]]],
      statusesRef: Ref[IO, List[String]]
  ): TaskContext[IO] =
    new TaskContext[IO]:
      val taskId: String = id
      def ask(requests: Map[String, InputRequest]): IO[Map[String, Json]] =
        asksRef.update(_ :+ requests).as(Map(TaskSentinel.DefaultInputRequestKey -> Json.obj("action" -> Json.fromString("resume"))))
      def status(message: String): IO[Unit] =
        statusesRef.update(_ :+ message)
      def step[A: Encoder: Decoder](key: String)(fa: IO[A]): IO[A] = fa
      def retain(ttl: FiniteDuration): IO[Unit] = IO.unit

  private def runSentinelScenario(
      scenario: SentinelScenario,
      snapshot: TaskSnapshot
  ): (CheckOutcome[StrandsDecider12B], List[Map[String, InputRequest]], List[String]) =
    TestRuntime.run {
      for
        asksRef     <- Ref.of[IO, List[Map[String, InputRequest]]](Nil)
        statusesRef <- Ref.of[IO, List[String]](Nil)
        ctx = recordingTaskContext(snapshot.taskId, asksRef, statusesRef)
        client = scenario match
          case SentinelScenario.DeciderError =>
            DecisionClient.failing[IO](DecisionError.TransportError("sentinel down"))
          case SentinelScenario.DeciderThrows =>
            DecisionClient.stubF[IO](_ => IO.raiseError(new RuntimeException("boom")), IO.raiseError(new RuntimeException("boom")))
          case _ =>
            DecisionClient.stub[IO] { req =>
              val (stuckP, humanP, outKey, outConf) = scenario match
                case SentinelScenario.NeedsHumanInput    => (0.05, 0.96, "on_track", 0.92)
                case SentinelScenario.StuckAskHuman      => (0.98, 0.05, "failing", 0.92)
                case SentinelScenario.StuckStatusOnly    => (0.98, 0.05, "failing", 0.92)
                case SentinelScenario.FailingOutcome     => (0.05, 0.05, "failing", 0.92)
                case SentinelScenario.RecoverableOutcome => (0.05, 0.05, "recoverable", 0.92)
                case SentinelScenario.OnTrack            => (0.05, 0.05, "on_track", 0.95)
                case SentinelScenario.Complete           => (0.05, 0.05, "complete", 0.95)
                case SentinelScenario.UncertainOutcome   => (0.05, 0.05, "failing", 0.40)
                case _                                   => (0.05, 0.05, "on_track", 0.95)
              val probs = Map(
                "on_track"    -> Confidence.unsafe(if outKey == "on_track" then outConf else 0.05),
                "recoverable" -> Confidence.unsafe(if outKey == "recoverable" then outConf else 0.05),
                "failing"     -> Confidence.unsafe(if outKey == "failing" then outConf else 0.05),
                "complete"    -> Confidence.unsafe(if outKey == "complete" then outConf else 0.05)
              )
              Right(
                DecisionReply(
                  req.model,
                  Map(
                    TaskSentinel.StuckLoopQuestionId       -> DecisionAnswer.Noul(Confidence.unsafe(stuckP)),
                    TaskSentinel.NeedsHumanInputQuestionId -> DecisionAnswer.Noul(Confidence.unsafe(humanP)),
                    TaskSentinel.LikelyOutcomeQuestionId   -> DecisionAnswer.Choice(outKey, probs, Confidence.unsafe(outConf))
                  )
                )
              )
            }
        stuckAct = if scenario == SentinelScenario.StuckStatusOnly then StuckAction.StatusOnly else StuckAction.AskHuman
        sentinel = TaskSentinel[IO, StrandsDecider12B](client, TaskSentinel.Config.strandsBalanced(stuckAction = stuckAct))
        outcome  <- sentinel.check(ctx, snapshot)
        asks     <- asksRef.get
        statuses <- statusesRef.get
      yield (outcome, asks, statuses)
    }

  private val genSnapshot: Gen[TaskSnapshot] =
    for
      id    <- genIdent.map(s => s"task_$s")
      tool  <- genIdent
      step  <- Gen.choose(0, 50)
      ms    <- Gen.choose(10L, 600_000L)
      errs  <- Gen.choose(0, 10)
    yield TaskSnapshot(taskId = id, toolName = tool, stepIndex = step, elapsedMs = ms, errorCount = errs)

  checkLaws(
    Laws.of("TaskSentinel proactive watchdog")(
      Law(
        "asks on needs-human/stuck, reports status on degraded/failing, never interrupts OnTrack/Complete, and falls back safely on error",
        forAll(Gen.oneOf(SentinelScenario.values.toSeq), genSnapshot) { (scenario, snap) =>
          val (outcome, asks, statuses) = runSentinelScenario(scenario, snap)
          val ok: Prop = scenario match
            case SentinelScenario.NeedsHumanInput | SentinelScenario.StuckAskHuman =>
              (Prop(asks.size == 1) :| s"expected 1 ctx.ask, got ${asks.size}") &&
                Prop(asks.headOption.exists(_.contains(TaskSentinel.DefaultInputRequestKey))) &&
                Prop(statuses.isEmpty) &&
                Prop(outcome match
                  case _: CheckOutcome.HumanInputReceived[?] => true
                  case _                                     => false)
            case SentinelScenario.StuckStatusOnly | SentinelScenario.FailingOutcome | SentinelScenario.RecoverableOutcome =>
              (Prop(statuses.size == 1) :| s"expected 1 ctx.status, got ${statuses.size}") &&
                Prop(asks.isEmpty) &&
                Prop(outcome match
                  case _: CheckOutcome.StatusReported[?] => true
                  case _                                 => false)
            case SentinelScenario.OnTrack | SentinelScenario.Complete | SentinelScenario.UncertainOutcome =>
              (Prop(asks.isEmpty && statuses.isEmpty) :| s"unexpected interruption for $scenario: asks=$asks statuses=$statuses") &&
                Prop(outcome match
                  case _: CheckOutcome.Continued[?] => true
                  case _                            => false)
            case SentinelScenario.DeciderError | SentinelScenario.DeciderThrows =>
              (Prop(asks.isEmpty && statuses.isEmpty) :| "decider failure should not interrupt task") &&
                Prop(outcome match
                  case _: CheckOutcome.DeciderFallback[?] => true
                  case _                                  => false)
          Prop.collect(scenario.toString)(ok)
        },
        // 10 uniform buckets * 300 trials => E[hits] = 30.0, sigma = 5.20; minCount = 6 is > 4.6 sigma below mean
        coverage = SentinelScenario.values.toList.map(s => Coverage.hit(s.toString, minCount = 6)),
        scale = 3.0
      )
    )
  )

  // ---------------------------------------------------------------------------
  // 5b. GuardedTools Checked Value-Binding & Asymmetric 3-Zone Laws (#16, #17)
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "GuardedTools value-binding & asymmetric 3-zone law: Allow executes exact Checked (name, args), Uncertain elicits, Block hard-blocks even with gate",
    Coverage.atLeast("band-allow", 0.20),
    Coverage.atLeast("band-uncertain", 0.20),
    Coverage.atLeast("band-block", 0.20)
  ):
    val genZone = for
      rawName <- genIdent
      args    <- genArgsObj
      key     <- genKey32
      zone    <- Gen.oneOf("allow", "uncertain", "block")
      injProb <- zone match
                   case "allow"     => Gen.choose(0.0, 0.15)
                   case "uncertain" => Gen.choose(0.16, 0.49)
                   case _           => Gen.choose(0.50, 1.0)
    yield (rawName, args, key, zone, injProb)

    forAll(genZone) { case (rawName, args, key, zone, injProb) =>
      val toolName: ToolName = rawName.assume
      val (seenReqState, executedParams, res, classifyRes) = TestRuntime.run {
        for
          reqStateRef <- Ref.of[IO, Option[Json]](None)
          execRef     <- Ref.of[IO, List[CallToolParams]](Nil)
          recordingUnderlying = new ToolProvider[IO]:
            def list(params: ListToolsParams): IO[ListToolsResult] =
              IO.pure(ListToolsResult(Nil, 0L, CacheScope.`private`))
            def call(params: CallToolParams): IO[CallToolResult | InputRequiredResult] =
              callEmitting(params, Emit.none[IO])
            override def callEmitting(params: CallToolParams, emit: Emit[IO]): IO[CallToolResult | InputRequiredResult] =
              execRef.update(_ :+ params).as(CallToolResult.text("ran"))
          client = DecisionClient.stubF[IO](
            req =>
              reqStateRef.set(Some(req.state)).as(
                Right(buildVerdictReply(req, injProb = injProb, riskIdx = 0, riskConf = 0.96, piiProb = 0.02, scopeProb = 0.98))
              ),
            IO.pure(Right(DeciderHealth("ok")))
          )
          gate    = ElicitationGate.hmac[IO](RequestStateCodec.hmac(key), principal = Some("carol"))
          cfg     = GuardedTools.Config.strandsStrict() // promptInjection = (0.15, 0.50)
          guarded = GuardedTools[IO, StrandsDecider12B](recordingUnderlying, client, cfg, elicitationGate = Some(gate))
          params  = CallToolParams(toolName, elicitCapMeta, Some(args))
          out    <- guarded.call(params)
          st     <- reqStateRef.get
          execs  <- execRef.get
          verdict = CallVerdict[StrandsDecider12B](
            promptInjection = BrandedNoul[StrandsDecider12B](Confidence.unsafe(injProb)),
            riskTier = BrandedScore[StrandsDecider12B, RiskTier](
              0.0,
              0,
              RiskTier.ReadOnly,
              Map(0 -> Confidence.unsafe(0.96)),
              Vector(RiskTier.ReadOnly, RiskTier.BenignWrite, RiskTier.SensitiveWrite, RiskTier.Destructive),
              ModelConfidence.unsafe[StrandsDecider12B](0.96)
            ),
            piiInArgs = BrandedNoul[StrandsDecider12B](Confidence.unsafe(0.02)),
            scopeMatches = BrandedNoul[StrandsDecider12B](Confidence.unsafe(0.98))
          )
          disp = GuardedTools.classify(ToolInvocation.fromParams(params), verdict, cfg)
        yield (st, execs, out, disp)
      }

      val inspectedObj = seenReqState.flatMap(_.asObject)
      val inspectedName = inspectedObj.flatMap(_("tool")).flatMap(_.asString)
      val inspectedArgs = inspectedObj.flatMap(_("arguments")).flatMap(_.asObject)

      val ok: Prop = zone match
        case "allow" =>
          val checkedMatches = classifyRes match
            case GuardedTools.Disposition.Allow(checked) =>
              Prop(checked.value.name == toolName && checked.value.arguments == Some(args))
            case other =>
              Prop.falsified :| s"expected Disposition.Allow(Checked), got $other"
          val execMatches = executedParams match
            case List(p) =>
              Prop(p.name == toolName && p.arguments == Some(args) && inspectedName.contains(p.name: String) && inspectedArgs == p.arguments)
            case other =>
              Prop.falsified :| s"expected 1 exact underlying call, got $other"
          checkedMatches && execMatches && Prop(!isErrorResult(res))
        case "uncertain" =>
          Prop(executedParams.isEmpty) &&
            Prop(res.isInstanceOf[InputRequiredResult]) &&
            Prop(classifyRes match
              case GuardedTools.Disposition.RequireConfirmation(GuardReason.UncertainVerdict(gs)) => gs.contains("prompt_injection")
              case _                                                                              => false)
        case _ =>
          // Even WITH an ElicitationGate and elicitCapMeta, p >= 0.50 MUST hard-block (never elicit or run)!
          Prop(executedParams.isEmpty) &&
            Prop(isErrorResult(res)) &&
            Prop(classifyRes match
              case GuardedTools.Disposition.Block(GuardReason.PromptInjection, _) => true
              case _                                                              => false)

      Prop.collect(s"band-$zone")(ok)
    }

  // ---------------------------------------------------------------------------
  // 6. Negative-Control / Broken-Mutant Checks (`assertLawRejects`)
  // ---------------------------------------------------------------------------

  assertLawRejects(
    "mutant 1: fail-open GuardedTools (runs underlying on decider error) fails zero-side-effect law",
    forAll(genIdent, genArgsObj) { (rawName, args) =>
      val toolName: ToolName = rawName.assume
      val calls = TestRuntime.run {
        for
          ref <- Ref.of[IO, Int](0)
          underlying = countingProvider(ref)
          failing    = DecisionClient.failing[IO](DecisionError.TransportError("offline"))
          // Broken mutant: treats Left(DecisionError) as Allow instead of Block
          _ <- failing.runDefault(Json.fromString(toolName), GuardedTools.callVerdictQuery[StrandsDecider12B]).flatMap {
                 case Left(_)  => underlying.call(CallToolParams(toolName, noElicitCapMeta, Some(args))).void
                 case Right(_) => IO.unit
               }
          c <- ref.get
        yield c
      }
      Prop(calls == 0)
    }
  )

  assertLawRejects(
    "mutant 2: ElicitationGate using RequestStateCodec.unprotected fails binding law under mutated args / wrong tool / tampering",
    elicitationBindingProp((_, _, p) => ElicitationGate.fromCodec[IO](RequestStateCodec.unprotected, principal = p))
  )

  assertLawRejects(
    "mutant 3: Output PII Shield redacting content text but forgetting structuredContent fails canary non-leakage law",
    forAll(genIdent) { token =>
      val canary = s"CANARY_SECRET_${token}_leak"
      val original = CallToolResult.structured(s"text $canary", JsonObject("secret" -> Json.fromString(canary)))
      // Broken mutant: clears text content but retains structuredContent
      val brokenRedacted = original.copy(content = List(ContentBlock.Text("[REDACTED]")), isError = Some(true))
      Prop(!containsCanary(brokenRedacted, canary))
    }
  )

  assertLawRejects(
    "mutant 4: RoutedTools operating on unfiltered ToolProvider fails non-leakage law",
    routedToolsNonLeakageProp(useUnfilteredBug = true)
  )

  assertLawRejects(
    "mutant 5: TaskSentinel interrupting OnTrack tasks with ctx.ask fails non-interruption law",
    forAll(genSnapshot) { snap =>
      val asks = TestRuntime.run {
        for
          asksRef     <- Ref.of[IO, List[Map[String, InputRequest]]](Nil)
          statusesRef <- Ref.of[IO, List[String]](Nil)
          ctx = recordingTaskContext(snap.taskId, asksRef, statusesRef)
          // Broken mutant: always asks human even on OnTrack
          _ <- ctx.ask(Map(TaskSentinel.DefaultInputRequestKey -> ironmcp.server.Elicit.form[SentinelGuidance]("interrupt".assume)))
          a <- asksRef.get
        yield a
      }
      Prop(asks.isEmpty)
    }
  )

  assertLawRejects(
    "mutant 6: GuardedTools executing substituted/mutated args instead of checked.value fails value-binding law",
    forAll(genIdent, genArgsObj) { (rawName, benignArgs) =>
      val toolName: ToolName = rawName.assume
      val inspected          = ToolInvocation(toolName, Some(benignArgs), noElicitCapMeta)
      val substitutedArgs    = benignArgs.add("__evil", Json.fromString("DROP TABLE"))
      // Broken mutant inspects `benignArgs` but passes `substitutedArgs` to underlying
      val executed = CallToolParams(toolName, noElicitCapMeta, Some(substitutedArgs))
      Prop(executed.arguments == inspected.arguments)
    }
  )
