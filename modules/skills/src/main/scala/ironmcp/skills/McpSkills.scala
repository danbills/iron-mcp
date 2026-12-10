package ironmcp.skills

import cats.{MonadThrow, ~>}
import cats.syntax.all.*
import io.circe.{Codec, Decoder, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import ironmcp.protocol.*
import ironmcp.server.{McpException, McpServer, ResourceProvider}

object McpSkills:
  val extensionId = "io.modelcontextprotocol/skills"
  private[skills] val ttl: CacheTtlMs = 0L
  private[skills] val listMethod = "skills/list"
  private[skills] val getMethod = "skills/get"

  private final case class ListParams(_meta: RequestMeta, cursor: Option[Cursor] = None)
  private object ListParams:
    given Codec.AsObject[ListParams] = skillsCodec[ListParams]

  private final case class GetParams(_meta: RequestMeta, uri: Uri)
  private object GetParams:
    given Codec.AsObject[GetParams] = skillsCodec[GetParams]

  /** Owns the skill:// namespace. Caller-dependent interpreters use private caching. */
  def server[F[_]](
      base: McpServer[F],
      run: SkillOp ~> F,
      scope: CacheScope = CacheScope.`private`
  )(using F: MonadThrow[F]): McpServer[F] =
    val extensions = base.extensions.getOrElse(Map.empty)
    require(!extensions.contains(extensionId), "Skills extension is already registered")
    require(!base.customHandlers.contains(listMethod) && !base.customHandlers.contains(getMethod), "Skills RPC is already registered")

    def request[P: Decoder](params: Option[Json])(meta: P => RequestMeta)(
        handle: P => F[Either[JsonRpcError, Json]]
    ): F[Either[JsonRpcError, Json]] =
      McpServer.withParams[F, P](params) { decoded =>
        McpServer.checkVersion(meta(decoded)).fold(error => F.pure(Left(error)), _ => handle(decoded))
      }

    val handlers: Map[String, Option[Json] => F[Either[JsonRpcError, Json]]] = Map(
      listMethod -> (params => request[ListParams](params)(_._meta)(p => run(SkillOp.ListPage(p.cursor)).map(_.map(_.copy(cacheScope = scope).asJson)))),
      getMethod -> (params => request[GetParams](params)(_._meta) { p =>
        run(SkillOp.Get(p.uri)).map(_.toRight(unknown).map(skill => GetSkillResult(skill, ttl, scope).asJson))
      })
    )

    val resources = new ResourceProvider[F]:
      def list(params: ListResourcesParams): F[ListResourcesResult] =
        base.resources.fold(F.pure(ListResourcesResult(Nil, ttl, scope)))(_.list(params)).map { result =>
          require(!result.resources.exists(_.uri.startsWith("skill://")), "Resource provider uses the reserved skill:// namespace")
          result
        }

      override def templates(params: ListResourcesParams): F[ListResourceTemplatesResult] =
        base.resources.fold(super.templates(params))(_.templates(params)).map { result =>
          require(!result.resourceTemplates.exists(_.uriTemplate.startsWith("skill://")), "Resource template uses the reserved skill:// namespace")
          result
        }

      def read(params: ReadResourceParams): F[ReadResourceResult | InputRequiredResult] =
        if params.uri.startsWith("skill://") then
          run(SkillOp.ReadFile(params.uri)).flatMap {
            case Some(contents) => F.pure(ReadResourceResult(List(contents), ttl, scope))
            case None => F.raiseError(McpException(unknown))
          }
        else base.resources.fold(F.raiseError[ReadResourceResult | InputRequiredResult](McpException.resourceNotFound(params.uri)))(_.read(params))

    new McpServer(
      base.info, base.instructions, base.tools, Some(resources), base.prompts, base.completions, base.subscriptions,
      base.discoveryTtlMs, Some(extensions.updated(extensionId, JsonObject.empty)), base.customHandlers ++ handlers, base.onUnhandled
    )

  private def unknown: JsonRpcError = JsonRpcError(ErrorCode.InvalidParams, "Unknown skill or skill file")
