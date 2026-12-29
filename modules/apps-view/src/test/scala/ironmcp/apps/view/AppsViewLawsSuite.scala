package ironmcp.apps.view

import cats.effect.{FiberIO, IO, Resource}
import cats.effect.std.Queue
import io.circe.{Decoder, Encoder, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import ironmcp.laws.{Coverage, LawSuite, Laws, StateMachine, TestRuntime}
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll

import scala.util.Try

/** Cross-platform (Scala.js) property & state-machine laws for `iron-mcp-apps-view`. */
class AppsViewLawsSuite extends LawSuite:

  // --- 1. HostContext 3-state viewState JSON round-trip & merge laws ---

  private val genSimpleJson: Gen[Json] =
    Gen.oneOf(
      Gen.const(Json.Null),
      Gen.oneOf(true, false).map(Json.fromBoolean),
      Gen.choose(-1000, 1000).map(Json.fromInt),
      Gen.alphaNumStr.map(Json.fromString)
    )

  private val genStateObj: Gen[JsonObject] =
    for
      n <- Gen.choose(0, 4)
      pairs <- Gen.listOfN(
                 n,
                 for
                   k <- Gen.choose(1, 8).flatMap(m => Gen.listOfN(m, Gen.alphaLowerChar).map(_.mkString))
                   v <- genSimpleJson
                 yield k -> v
               )
    yield JsonObject.fromIterable(pairs)

  private val genThreeStateViewState: Gen[(String, Option[Option[JsonObject]])] =
    Gen.oneOf(
      Gen.const("absent" -> None),
      Gen.const("null-cleared" -> Some(None)),
      genStateObj.map(obj => "saved-object" -> Some(Some(obj.add("explicitNull", Json.Null))))
    )

  propertyWithCoverage(
    "SetViewStateParams round-trips None <-> {state: null} and Some(obj) with nested nulls",
    Coverage.atLeast("clear-null", 0.25),
    Coverage.atLeast("save-obj", 0.25)
  ) {
    val genParams = Gen.oneOf(
      Gen.const(SetViewStateParams(None)),
      genStateObj.map(obj => SetViewStateParams(Some(obj.add("keepNull", Json.Null))))
    )
    forAll(genParams) { params =>
      val encoded = params.asJson
      val decoded = encoded.as[SetViewStateParams]
      val label   = if params.state.isEmpty then "clear-null" else "save-obj"
      val nullCheck = params.state match
        case None    => encoded.hcursor.downField("state").focus.contains(Json.Null)
        case Some(_) => encoded.hcursor.downField("state").downField("keepNull").focus.contains(Json.Null)
      Laws.tag(label)(
        Prop(decoded == Right(params) && nullCheck) :| s"params=$params encoded=$encoded decoded=$decoded"
      )
    }
  }

  propertyWithCoverage(
    "HostContext preserves 3-state viewState through JSON round-trip and merge identity",
    Coverage.atLeast("absent", 0.1),
    Coverage.atLeast("null-cleared", 0.1),
    Coverage.atLeast("saved-object", 0.1)
  ) {
    val genTheme    = Gen.option(Gen.oneOf(Theme.light, Theme.dark))
    val genMode     = Gen.option(Gen.oneOf(DisplayMode.`inline`, DisplayMode.fullscreen, DisplayMode.pip))
    val genPlatform = Gen.option(Gen.oneOf(Platform.web, Platform.desktop, Platform.mobile))
    val genLocale   = Gen.option(Gen.oneOf("en-US", "en-GB", "nb-NO", "ja-JP"))

    forAll(genThreeStateViewState, genTheme, genMode, genPlatform, genLocale) {
      case ((label, vs), theme, mode, plat, loc) =>
        val rawCtx = HostContext(
          theme = theme,
          displayMode = mode,
          platform = plat,
          locale = loc,
          viewState = vs
        )
        val encoded   = Encoder.AsObject[HostContext].encodeObject(rawCtx)
        val canonical = HostContext.fromJson(encoded)
        val reEncoded = Encoder.AsObject[HostContext].encodeObject(canonical)
        val decoded   = Json.fromJsonObject(encoded).as[HostContext]
        val mergeId   = canonical.merge(JsonObject.empty) == canonical

        val vsFieldOk = vs match
          case None              => encoded("viewState").isEmpty
          case Some(None)        => encoded("viewState").contains(Json.Null)
          case Some(Some(state)) => encoded("viewState").contains(Json.fromJsonObject(state))

        Laws.tag(label)(
          Prop(
            decoded.exists(_.viewState == vs) &&
              canonical.viewState == vs &&
              reEncoded == encoded &&
              mergeId &&
              vsFieldOk
          ) :| s"label=$label vs=$vs encoded=$encoded decoded=$decoded mergeId=$mergeId"
        )
    }
  }

  private def stylesMergeProp(mergeFn: (HostContext, JsonObject) => HostContext): Prop =
    val genVarMap: Gen[Map[String, String]] =
      for
        k1 <- Gen.oneOf("--color-bg", "--color-fg", "--color-accent")
        k2 <- Gen.oneOf("--font-size", "--radius", "--border")
        v1 <- Gen.oneOf("#111", "#222", "#fff", "14px")
        v2 <- Gen.oneOf("#eee", "#09f", "4px", "1px")
      yield Map(k1 -> v1, k2 -> v2)

    forAll(genVarMap, genStateObj, Gen.oneOf(true, false)) { (baseVars, savedObj, clearState) =>
      val init = HostContext
        .fromJson(
          JsonObject(
            "styles" -> Json.obj(
              "variables" -> baseVars.asJson,
              "css"       -> Json.obj("fonts" -> "@import url(a);".asJson, "extraCss" -> "body{}".asJson)
            )
          )
        )
        .withViewState(if clearState then None else Some(savedObj))

      val update = JsonObject(
        "locale" -> Json.fromString("fr-FR"),
        "styles" -> Json.obj(
          "variables" -> Json.obj("--new-var" -> "#abc".asJson),
          "css"       -> Json.obj("fonts" -> "@import url(b);".asJson)
        )
      )
      val merged = mergeFn(init, update)

      val varsPreserved = merged.styles.exists { s =>
        baseVars.forall { case (k, v) => s.variables.get(k).contains(v) } &&
          s.variables.get("--new-var").contains("#abc") &&
          s.fonts.contains("@import url(b);")
      }
      val siblingCssPreserved =
        merged.raw("styles").flatMap(_.hcursor.downField("css").get[String]("extraCss").toOption).contains("body{}")
      val viewStatePreserved =
        merged.viewState == Some(if clearState then None else Some(savedObj))

      Prop.classify(clearState, "cleared-vs-preserved", "saved-vs-preserved")(
        Prop(varsPreserved && siblingCssPreserved && viewStatePreserved && merged.locale.contains("fr-FR")) :|
          s"merge clobbered nested keys: styles=${merged.styles} vs=${merged.viewState}"
      )
    }

  propertyWithCoverage(
    "HostContext.merge deep-merges styles.variables and styles.css without clobbering siblings or viewState",
    Coverage.atLeast("cleared-vs-preserved", 0.25),
    Coverage.atLeast("saved-vs-preserved", 0.25)
  ) {
    stylesMergeProp(_.merge(_))
  }

  // --- 2. ViewTools list-vs-call & enable/disable round-trip ---

  final case class PingArgs() derives Decoder, JsonSchemaOf

  private enum ToolOp:
    case Add(name: String, tag: Int)
    case Remove(name: String)
    case Disable(name: String)
    case Enable(name: String)

  private val toolNames = List("alpha", "beta", "gamma", "delta")

  private val genToolOp: Gen[ToolOp] =
    Gen.oneOf(
      Gen.zip(Gen.oneOf(toolNames), Gen.choose(1, 99)).map { case (n, t) => ToolOp.Add(n, t) },
      Gen.oneOf(toolNames).map(ToolOp.Remove.apply),
      Gen.oneOf(toolNames).map(ToolOp.Disable.apply),
      Gen.oneOf(toolNames).map(ToolOp.Enable.apply)
    )

  propertyWithCoverage(
    "ViewTools maintains list-vs-call consistency and lossless disable/enable round-trip",
    Coverage.atLeast("had-disable-enable", 0.25),
    Coverage.atLeast("had-remove", 0.25)
  ) {
    forAll(Gen.choose(1, 20).flatMap(n => Gen.listOfN(n, genToolOp))) { ops =>
      val ok = TestRuntime.run {
        ViewTools.of[IO]().flatMap { vt =>
          def step(remaining: List[ToolOp], model: Map[String, (Int, Boolean)]): IO[Boolean] =
            remaining match
              case Nil => IO.pure(true)
              case op :: tail =>
                val (act, nextModel) = op match
                  case ToolOp.Add(name, tag) =>
                    val t = ViewTool[PingArgs](name.refineUnsafe[ToolNameC], s"Tool $name $tag".refineUnsafe) { _ =>
                      IO.pure(s"$name:$tag")
                    }
                    (vt.add(t), model.updated(name, (tag, true)))
                  case ToolOp.Remove(name) =>
                    (vt.remove(name), model - name)
                  case ToolOp.Disable(name) =>
                    (vt.disable(name), model.get(name).fold(model)(v => model.updated(name, v.copy(_2 = false))))
                  case ToolOp.Enable(name) =>
                    (vt.enable(name), model.get(name).fold(model)(v => model.updated(name, v.copy(_2 = true))))

                for
                  _      <- act
                  listed <- vt.list
                  listedNames = listed.map(_.name: String).toSet
                  wantEnabled = nextModel.collect { case (k, (_, true)) => k }.toSet
                  listOk = listedNames == wantEnabled
                  callsOk <- toolNames.foldLeft(IO.pure(true)) { (accIO, n) =>
                               accIO.flatMap { acc =>
                                 if !acc then IO.pure(false)
                                 else
                                   vt.call(n, JsonObject.empty).map { resOpt =>
                                     nextModel.get(n) match
                                       case Some((tag, true)) => resOpt.exists(_.textContent == s"$n:$tag")
                                       case _                 => resOpt.isEmpty
                                   }
                               }
                             }
                  // Verify disable -> enable round-trip preserves definitions on a currently enabled tool
                  rtOk <- wantEnabled.headOption match
                            case None => IO.pure(true)
                            case Some(n) =>
                              for
                                before <- vt.list
                                _      <- vt.disable(n)
                                hidden <- vt.list
                                _      <- vt.enable(n)
                                after  <- vt.list
                              yield !hidden.exists(t => (t.name: String) == n) && after == before
                  rest <- if listOk && callsOk && rtOk then step(tail, nextModel) else IO.pure(false)
                yield rest

          step(ops, Map.empty)
        }
      }

      val hadDisable = ops.exists { case _: ToolOp.Disable => true; case _ => false }
      val hadEnable  = ops.exists { case _: ToolOp.Enable => true; case _ => false }
      val hadRemove  = ops.exists { case _: ToolOp.Remove => true; case _ => false }

      Prop.classify(hadDisable && hadEnable, "had-disable-enable")(
        Prop.classify(hadRemove, "had-remove")(
          Prop(ok) :| s"ViewTools invariant violated on ops=$ops"
        )
      )
    }
  }

  // --- 3. ViewAuth.classify totality & precedence ---

  private enum ClassifyCase(val label: String):
    case InsufficientScopeOverForbidden(scopes: Set[String]) extends ClassifyCase("insufficient-scope")
    case ErrorCodeForbiddenOver403(msg: String)              extends ClassifyCase("error-code-forbidden")
    case Http403WithoutCode(scopes: Set[String])             extends ClassifyCase("http-403")
    case SignInTrigger(code: ErrorCode, msg: String)         extends ClassifyCase("sign-in-required")
    case TextForbidden(msg: String)                          extends ClassifyCase("text-forbidden")
    case OtherFailure(isRpc: Boolean, msg: String)           extends ClassifyCase("failed")

  private val genScopeSet: Gen[Set[String]] =
    Gen.choose(1, 3).flatMap(n => Gen.listOfN(n, Gen.oneOf("mcp:read", "mcp:write", "mcp:export", "mcp:admin"))).map(_.toSet)

  private val genClassifyCase: Gen[ClassifyCase] =
    Gen.oneOf(
      genScopeSet.map(ClassifyCase.InsufficientScopeOverForbidden.apply),
      Gen.oneOf("403 denied", "401 unauthorized", "access refused").map(ClassifyCase.ErrorCodeForbiddenOver403.apply),
      genScopeSet.map(ClassifyCase.Http403WithoutCode.apply),
      Gen.oneOf(
        ClassifyCase.SignInTrigger(ErrorCode.UrlElicitationRequired, "sign in required"),
        ClassifyCase.SignInTrigger(ErrorCode.InternalError, "HTTP 401 Unauthorized"),
        ClassifyCase.SignInTrigger(ErrorCode.InternalError, "invalid_token expired"),
        ClassifyCase.SignInTrigger(ErrorCode.InternalError, "unauthorized caller")
      ),
      Gen.oneOf("forbidden by policy", "not permitted for caller").map(ClassifyCase.TextForbidden.apply),
      Gen.zip(Gen.oneOf(true, false), Gen.oneOf("disk full", "timeout", "upstream 502")).map { case (b, m) =>
        ClassifyCase.OtherFailure(b, m)
      }
    )

  private def throwableFor(c: ClassifyCase): Throwable = c match
    case ClassifyCase.InsufficientScopeOverForbidden(scopes) =>
      val scopeStr = scopes.toList.sorted.mkString(" ")
      val msg      = s"""401 403 insufficient_scope scope="$scopeStr""""
      McpAppViewError("tools/call", JsonRpcError(ErrorCode.Forbidden, msg.refineUnsafe))
    case ClassifyCase.ErrorCodeForbiddenOver403(msg) =>
      McpAppViewError("tools/call", JsonRpcError(ErrorCode.Forbidden, msg.refineUnsafe))
    case ClassifyCase.Http403WithoutCode(scopes) =>
      val scopeStr = scopes.toList.sorted.mkString(" ")
      val msg      = s"""HTTP 403 scope="$scopeStr""""
      McpAppViewError("tools/call", JsonRpcError(ErrorCode.InternalError, msg.refineUnsafe))
    case ClassifyCase.SignInTrigger(code, msg) =>
      McpAppViewError("tools/call", JsonRpcError(code, msg.refineUnsafe))
    case ClassifyCase.TextForbidden(msg) =>
      McpAppViewError("tools/call", JsonRpcError(ErrorCode.InternalError, msg.refineUnsafe))
    case ClassifyCase.OtherFailure(true, msg) =>
      McpAppViewError("tools/call", JsonRpcError(ErrorCode.InternalError, msg.refineUnsafe))
    case ClassifyCase.OtherFailure(false, msg) =>
      new RuntimeException(msg)

  private def classifyLaw(classifyFn: Throwable => ViewAuth.Outcome): Prop =
    forAll(genClassifyCase) { c =>
      val err    = throwableFor(c)
      val actual = classifyFn(err)
      val ok = (c, actual) match
        case (ClassifyCase.InsufficientScopeOverForbidden(s), ViewAuth.Outcome.MoreAccessRequired(got)) => got == s
        case (ClassifyCase.ErrorCodeForbiddenOver403(m), ViewAuth.Outcome.Forbidden(got))              => got == m
        case (ClassifyCase.Http403WithoutCode(s), ViewAuth.Outcome.MoreAccessRequired(got))            => got == s
        case (ClassifyCase.SignInTrigger(_, _), ViewAuth.Outcome.SignInRequired)                        => true
        case (ClassifyCase.TextForbidden(m), ViewAuth.Outcome.Forbidden(got))                          => got == m
        case (ClassifyCase.OtherFailure(_, _), ViewAuth.Outcome.Failed(e))                             => e == err
        case _                                                                                         => false
      Laws.tag(c.label)(
        Prop(ok) :| s"case=$c -> actual=$actual"
      )
    }

  propertyWithCoverage(
    "ViewAuth.classify is total and enforces exact OAuth error precedence",
    Coverage.hit("insufficient-scope", 2),
    Coverage.hit("error-code-forbidden", 2),
    Coverage.hit("http-403", 2),
    Coverage.hit("sign-in-required", 2),
    Coverage.hit("text-forbidden", 2),
    Coverage.hit("failed", 2)
  ) {
    classifyLaw(ViewAuth.classify)
  }

  // --- 4. McpAppView StateMachine over HostPort.inMemory + TestRuntime (Scala.js safe!) ---

  private enum ViewStateMode:
    case Absent
    case ReadOnly
    case Writable

  private final case class PendingSave(reqId: Long, saveSeq: Long, state: Option[JsonObject])

  private final case class ViewModel(
      mode: ViewStateMode,
      lastReqId: Long,
      nextSaveSeq: Long,
      appliedSaveSeq: Long,
      expectedViewState: Option[Option[JsonObject]],
      inFlightSaves: List[PendingSave],
      nextHostReqId: Long
  )

  private final class ViewSut(
      val rt: TestRuntime,
      val host: HostPort.InMemory[IO],
      val view: McpAppView[IO],
      val hangStarted: Queue[IO, Unit],
      val hangCancelled: Queue[IO, Unit],
      val release: IO[Unit],
      var saveFibers: Map[Long, FiberIO[Either[Throwable, Unit]]] = Map.empty,
      var hostReqSeq: Long = 100L
  )

  private enum ViewCmd:
    case AttemptSetViewState(state: Option[JsonObject])
    case ReplySaveOutOfOrder(pickOldest: Boolean)
    case StartAndCancelToolCall
    case SendMalformedToolResult
    case SendHostContextUpdate(locale: String)
    case CancelIncomingHostRequest

  private object McpAppViewMachine extends StateMachine[ViewModel, ViewSut, ViewCmd]:
    override def maxCommands: Int = 18

    def genInitialState: Gen[ViewModel] =
      Gen.frequency(
        1 -> Gen.const(ViewStateMode.Absent),
        1 -> Gen.const(ViewStateMode.ReadOnly),
        3 -> Gen.const(ViewStateMode.Writable)
      ).map { mode =>
        val initVs: Option[Option[JsonObject]] = mode match
          case ViewStateMode.Absent   => None
          case ViewStateMode.ReadOnly => Some(Some(JsonObject("init" -> Json.fromInt(0))))
          case ViewStateMode.Writable => Some(None)
        ViewModel(
          mode = mode,
          lastReqId = 1L, // ui/initialize uses id 1
          nextSaveSeq = 1L,
          appliedSaveSeq = 0L,
          expectedViewState = initVs,
          inFlightSaves = Nil,
          nextHostReqId = 100L
        )
      }

    def newSut(state: ViewModel): ViewSut =
      val rt = TestRuntime(0x2026L)
      val capOpt = state.mode match
        case ViewStateMode.Absent   => None
        case ViewStateMode.ReadOnly => Some(ViewStateCapability(65536, readOnly = Some(true)))
        case ViewStateMode.Writable => Some(ViewStateCapability(65536, readOnly = None))
      val initCtx = HostContext(theme = Some(Theme.dark), viewState = state.expectedViewState)
      val initJson = InitializeResult(
        protocolVersion = "2026-01-26",
        hostInfo = Implementation("law-host", "2.2.0"),
        hostCapabilities = HostCapabilities(viewState = capOpt),
        hostContext = initCtx
      ).asJson

      val res = for
        hangStarted   <- Resource.eval(Queue.unbounded[IO, Unit])
        hangCancelled <- Resource.eval(Queue.unbounded[IO, Unit])
        hangTool = ViewTool[PingArgs]("hang", "Hangs until cancelled.") { _ =>
                     hangStarted.offer(()) *> IO.never[String].onCancel(hangCancelled.offer(()))
                   }
        tools <- Resource.eval(ViewTools.of[IO](hangTool))
        host  <- Resource.eval(HostPort.inMemory[IO])
        _ <- (for
                req <- host.fromView
                id   = req.hcursor.downField("id").focus.getOrElse(Json.fromInt(1))
                _   <- host.toView(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> id, "result" -> initJson))
              yield ()).background
        view <- McpAppView.connect[IO](Implementation("law-view", "1.0.0"), host.port, tools = Some(tools))
        _    <- Resource.eval(host.fromView) // drain ui/notifications/initialized
      yield (host, view, hangStarted, hangCancelled)

      val ((host, view, hangStarted, hangCancelled), release) = rt.acquire(res)
      new ViewSut(rt, host, view, hangStarted, hangCancelled, release)

    def destroySut(sut: ViewSut): Unit =
      val cancelAll = sut.saveFibers.values.toList.foldLeft(IO.unit)((acc, f) => acc *> f.cancel)
      sut.rt.run(cancelAll *> sut.release)

    def genCommand(state: ViewModel): Gen[ViewCmd] =
      val saveGen = Gen.oneOf(
        Gen.const(None),
        Gen.choose(1, 50).map(v => Some(JsonObject("v" -> Json.fromInt(v), "n" -> Json.Null)))
      ).map(ViewCmd.AttemptSetViewState.apply)

      val saveWeight =
        if state.mode == ViewStateMode.Writable && state.inFlightSaves.size < 2 then 6 else 3

      val base: List[(Int, Gen[ViewCmd])] = List(
        saveWeight -> saveGen,
        2 -> Gen.const(ViewCmd.StartAndCancelToolCall),
        2 -> Gen.const(ViewCmd.SendMalformedToolResult),
        2 -> Gen.choose(1, 10000).map(n => ViewCmd.SendHostContextUpdate(s"loc-$n")),
        2 -> Gen.const(ViewCmd.CancelIncomingHostRequest)
      )
      val hasStaleInFlight = state.inFlightSaves.exists(_.saveSeq < state.appliedSaveSeq)
      val reply =
        if hasStaleInFlight then
          List(6 -> Gen.const(ViewCmd.ReplySaveOutOfOrder(pickOldest = true)))
        else if state.inFlightSaves.size >= 2 then
          List(6 -> Gen.const(ViewCmd.ReplySaveOutOfOrder(pickOldest = false)))
        else if state.inFlightSaves.nonEmpty then
          List(1 -> Gen.oneOf(true, false).map(ViewCmd.ReplySaveOutOfOrder.apply))
        else Nil
      Gen.frequency((base ++ reply)*)

    def preCondition(state: ViewModel, cmd: ViewCmd): Boolean = cmd match
      case ViewCmd.ReplySaveOutOfOrder(_) => state.inFlightSaves.nonEmpty
      case _                              => true

    def nextState(state: ViewModel, cmd: ViewCmd): ViewModel = cmd match
      case ViewCmd.AttemptSetViewState(payload) =>
        state.mode match
          case ViewStateMode.Writable =>
            val reqId = state.lastReqId + 1L
            val seq   = state.nextSaveSeq
            state.copy(
              lastReqId = reqId,
              nextSaveSeq = seq + 1L,
              inFlightSaves = state.inFlightSaves :+ PendingSave(reqId, seq, payload)
            )
          case _ => state
      case ViewCmd.ReplySaveOutOfOrder(pickOldest) =>
        val chosen = if pickOldest then state.inFlightSaves.head else state.inFlightSaves.last
        val rest   = state.inFlightSaves.filterNot(_.reqId == chosen.reqId)
        if chosen.saveSeq < state.appliedSaveSeq then
          state.copy(inFlightSaves = rest)
        else
          state.copy(
            appliedSaveSeq = chosen.saveSeq,
            expectedViewState = Some(chosen.state),
            inFlightSaves = rest
          )
      case ViewCmd.StartAndCancelToolCall =>
        state.copy(lastReqId = state.lastReqId + 1L)
      case ViewCmd.SendMalformedToolResult =>
        state
      case ViewCmd.SendHostContextUpdate(_) =>
        state
      case ViewCmd.CancelIncomingHostRequest =>
        state.copy(nextHostReqId = state.nextHostReqId + 1L)

    def run(sut: ViewSut, cmd: ViewCmd): Any = cmd match
      case ViewCmd.AttemptSetViewState(payload) =>
        val cap = sut.view.hostCapabilities.viewState
        if cap.isEmpty || cap.exists(_.readOnly.contains(true)) then
          // Must fail locally with IllegalStateException and send NOTHING on HostPort
          val res = sut.rt.run(sut.view.setViewState(payload).attempt)
          // Verify nothing was queued in host.fromView by checking no pending message via race/non-blocking probe
          val nothingSent = sut.rt.run(
            for
              probe <- IO.ref(false)
              fib   <- (sut.host.fromView *> probe.set(true)).start
              _     <- IO.cede
              _     <- fib.cancel
              got   <- probe.get
            yield !got
          )
          (res, nothingSent)
        else
          val (fib, req) = sut.rt.run(
            for
              f <- sut.view.setViewState(payload).attempt.start
              r <- sut.host.fromView
            yield (f, r)
          )
          val id = req.hcursor.get[Long]("id").getOrElse(-1L)
          sut.saveFibers = sut.saveFibers.updated(id, fib)
          req

      case ViewCmd.ReplySaveOutOfOrder(pickOldest) =>
        val keys   = sut.saveFibers.keys.toList.sorted
        val reqId  = if pickOldest then keys.head else keys.last
        val fibOpt = sut.saveFibers.get(reqId)
        sut.saveFibers = sut.saveFibers - reqId
        fibOpt match
          case None => (Left(new IllegalStateException("missing fiber")), HostContext.empty)
          case Some(fib) =>
            sut.rt.run(
              for
                _   <- sut.host.toView(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> reqId.asJson, "result" -> Json.obj()))
                res <- fib.joinWithNever
                ctx <- sut.view.hostContext.get
              yield (res, ctx)
            )

      case ViewCmd.StartAndCancelToolCall =>
        sut.rt.run(
          for
            fib    <- sut.view.callServerTool("ping").start
            req    <- sut.host.fromView
            _      <- fib.cancel
            cancel <- sut.host.fromView
          yield (req, cancel)
        )

      case ViewCmd.SendMalformedToolResult =>
        sut.rt.run(
          for
            _ <- sut.host.toView(
                   Json.obj(
                     "jsonrpc" -> "2.0".asJson,
                     "method"  -> "ui/notifications/tool-result".asJson,
                     "params"  -> Json.obj("content" -> 12345.asJson)
                   )
                 )
            _ <- sut.host.toView(
                   Json.obj(
                     "jsonrpc" -> "2.0".asJson,
                     "method"  -> "ui/notifications/tool-input".asJson,
                     "params"  -> Json.obj("arguments" -> Json.obj("alive" -> true.asJson))
                   )
                 )
            evts <- sut.view.events.take(2).compile.toList
          yield evts
        )

      case ViewCmd.SendHostContextUpdate(locale) =>
        sut.rt.run(
          for
            _ <- sut.host.toView(
                   Json.obj(
                     "jsonrpc" -> "2.0".asJson,
                     "method"  -> "ui/notifications/host-context-changed".asJson,
                     "params"  -> Json.obj("locale" -> locale.asJson)
                   )
                 )
            ctx <- sut.view.hostContext.discrete.find(_.locale.contains(locale)).compile.lastOrError
          yield ctx
        )

      case ViewCmd.CancelIncomingHostRequest =>
        val reqId = sut.hostReqSeq
        sut.hostReqSeq += 1L
        sut.rt.run(
          for
            _ <- sut.host.toView(
                   Json.obj(
                     "jsonrpc" -> "2.0".asJson,
                     "id"      -> reqId.asJson,
                     "method"  -> "tools/call".asJson,
                     "params"  -> Json.obj("name" -> "hang".asJson, "arguments" -> Json.obj())
                   )
                 )
            _ <- sut.hangStarted.take
            _ <- sut.host.toView(
                   Json.obj(
                     "jsonrpc" -> "2.0".asJson,
                     "method"  -> "notifications/cancelled".asJson,
                     "params"  -> Json.obj("requestId" -> reqId.asJson, "reason" -> "user".asJson)
                   )
                 )
            _ <- sut.hangCancelled.take
          yield true
        )

    def postCondition(state: ViewModel, cmd: ViewCmd, result: Try[Any]): Prop =
      val expectedNext = nextState(state, cmd)
      (cmd, result.toOption) match
        case (ViewCmd.AttemptSetViewState(_), Some((res: Either[?, ?], nothingSent: Boolean)))
            if state.mode != ViewStateMode.Writable =>
          val failedLocally = res.left.exists(_.isInstanceOf[IllegalStateException])
          val modeTag       = if state.mode == ViewStateMode.Absent then "vs-absent-rejected" else "vs-readonly-rejected"
          Laws.tag(modeTag)(
            Prop(failedLocally && nothingSent) :| s"expected local IllegalStateException & no post, got res=$res nothingSent=$nothingSent"
          )

        case (ViewCmd.AttemptSetViewState(payload), Some(req: Json)) if state.mode == ViewStateMode.Writable =>
          val id     = req.hcursor.get[Long]("id")
          val method = req.hcursor.get[String]("method")
          val params = req.hcursor.downField("params").as[SetViewStateParams]
          Laws.tag("vs-writable-sent")(
            Prop(id == Right(expectedNext.lastReqId) && method == Right("ui/set-view-state") && params == Right(SetViewStateParams(payload))) :|
              s"bad set-view-state req: $req (expected id=${expectedNext.lastReqId})"
          )

        case (ViewCmd.ReplySaveOutOfOrder(pickOldest), Some((res: Either[?, ?], ctx: HostContext))) =>
          val chosen     = if pickOldest then state.inFlightSaves.head else state.inFlightSaves.last
          val outOfOrder = chosen.saveSeq < state.appliedSaveSeq
          Prop.classify(outOfOrder, "out-of-order-non-regression")(
            Prop(res.isRight && ctx.viewState == expectedNext.expectedViewState) :|
              s"save reply mismatch: outOfOrder=$outOfOrder actual=${ctx.viewState} expected=${expectedNext.expectedViewState}"
          )

        case (ViewCmd.StartAndCancelToolCall, Some((req: Json, cancel: Json))) =>
          val reqId    = req.hcursor.get[Long]("id")
          val cancelM  = cancel.hcursor.get[String]("method")
          val cancelId = cancel.hcursor.downField("params").get[Long]("requestId")
          Prop(reqId == Right(expectedNext.lastReqId) && cancelM == Right("notifications/cancelled") && cancelId == reqId) :|
            s"cancel mismatch: req=$req cancel=$cancel"

        case (ViewCmd.SendMalformedToolResult, Some(evts: List[?])) =>
          evts match
            case List(HostEvent.Unreadable("ui/notifications/tool-result", _, _), HostEvent.ToolInput(args)) =>
              Prop(args("alive").contains(Json.True))
            case other =>
              Prop.falsified :| s"expected Unreadable followed by ToolInput, got $other"

        case (ViewCmd.SendHostContextUpdate(locale), Some(ctx: HostContext)) =>
          Prop(ctx.locale.contains(locale) && ctx.viewState == state.expectedViewState) :|
            s"context update clobbered viewState: ctx=$ctx expectedVs=${state.expectedViewState}"

        case (ViewCmd.CancelIncomingHostRequest, Some(true)) =>
          Prop.passed

        case _ =>
          Prop.falsified :| s"unexpected outcome for $cmd: $result"

  checkLaws(
    McpAppViewMachine.laws(
      name = "McpAppView",
      coverage = List(
        Coverage.hit("AttemptSetViewState"),
        Coverage.hit("ReplySaveOutOfOrder"),
        Coverage.hit("StartAndCancelToolCall"),
        Coverage.hit("SendMalformedToolResult"),
        Coverage.hit("SendHostContextUpdate"),
        Coverage.hit("CancelIncomingHostRequest"),
        Coverage.hit("vs-absent-rejected"),
        Coverage.hit("vs-readonly-rejected"),
        Coverage.hit("vs-writable-sent"),
        Coverage.hit("out-of-order-non-regression")
      ),
      scale = 0.5
    )
  )

  // --- Negative controls (broken mutants) ---

  assertLawRejects(
    "negative control: HostContext merge overwriting styles object shallowly fails nested-preservation law",
    stylesMergeProp { (ctx, update) =>
      val base   = Encoder.AsObject[HostContext].encodeObject(ctx)
      val merged = JsonObject.fromIterable(base.toIterable ++ update.toIterable)
      HostContext.fromJson(merged)
    }
  )

  assertLawRejects(
    "negative control: ViewAuth.classify checking ErrorCode.Forbidden before insufficient_scope fails precedence law",
    classifyLaw {
      case McpAppViewError(_, rpc) if rpc.code == ErrorCode.Forbidden => ViewAuth.Outcome.Forbidden(rpc.message)
      case other                                                      => ViewAuth.classify(other)
    }
  )
