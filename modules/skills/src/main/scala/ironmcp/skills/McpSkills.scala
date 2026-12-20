package ironmcp.skills

import cats.{MonadThrow, ~>}
import cats.syntax.all.*
import io.circe.{Decoder, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.*
import ironmcp.server.{McpException, McpServer, ResourceProvider}

import java.util.Locale

object McpSkills:
  val extensionId: String         = "io.modelcontextprotocol/skills"
  val directoryMimeType: MimeType = "inode/directory"
  val listMethod: String          = "skills/list"
  val getMethod: String           = "skills/get"
  val directoryReadMethod: String = "resources/directory/read"
  private[skills] val ttl: CacheTtlMs = 0L

  /** Builds a `Resource` entry representing a subdirectory (`mimeType: "inode/directory"`). */
  def directoryResource(uri: Uri, name: NonEmptyString): Resource =
    Resource(uri = uri, name = name, mimeType = Some(directoryMimeType))

  /** Owns the skill:// namespace. Caller-dependent interpreters use private caching.
    *
    * When `directoryRead` is `true` (the default), the server implements
    * `resources/directory/read` and advertises `{"directoryRead": true}` under
    * `capabilities.extensions["io.modelcontextprotocol/skills"]`.
    */
  def server[F[_]](
      base: McpServer[F],
      run: SkillOp ~> F,
      scope: CacheScope = CacheScope.`private`,
      directoryRead: Boolean = true
  )(using F: MonadThrow[F]): McpServer[F] =
    val extensions = base.extensions.getOrElse(Map.empty)
    require(!extensions.contains(extensionId), "Skills extension is already registered")
    require(
      !base.customHandlers.contains(listMethod) &&
        !base.customHandlers.contains(getMethod) &&
        (!directoryRead || !base.customHandlers.contains(directoryReadMethod)),
      "Skills RPC is already registered"
    )

    def request[P: Decoder](params: Option[Json])(meta: P => RequestMeta)(
        handle: P => F[Either[JsonRpcError, Json]]
    ): F[Either[JsonRpcError, Json]] =
      McpServer.withParams[F, P](params) { decoded =>
        McpServer.checkVersion(meta(decoded)).fold(error => F.pure(Left(error)), _ => handle(decoded))
      }

    val baseHandlers: Map[String, Option[Json] => F[Either[JsonRpcError, Json]]] = Map(
      listMethod -> (params =>
        request[ListSkillsParams](params)(_._meta)(p => run(SkillOp.ListPage(p.cursor)).map(_.map(_.copy(cacheScope = scope).asJson)))
      ),
      getMethod -> (params =>
        request[GetSkillParams](params)(_._meta) { p =>
          if !isSafeUri(p.uri) then F.pure(Left(unknown))
          else run(SkillOp.Get(p.uri)).map(_.toRight(unknown).map(skill => GetSkillResult(skill, ttl, scope).asJson))
        }
      )
    )

    val dirHandlers: Map[String, Option[Json] => F[Either[JsonRpcError, Json]]] =
      if directoryRead then
        Map(
          directoryReadMethod -> (params =>
            request[ReadResourceDirectoryParams](params)(_._meta) { p =>
              if !isSafeDirectoryUri(p.uri) then F.pure(Left(invalidDirectoryUri))
              else run(SkillOp.ReadDirectory(p.uri, p.cursor)).map(_.map(_.copy(cacheScope = scope).asJson))
            }
          )
        )
      else Map.empty

    val handlers = baseHandlers ++ dirHandlers

    val capability =
      if directoryRead then SkillsCapabilities(directoryRead = Some(true)).asJsonObject
      else JsonObject.empty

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
          if !SkillCatalog.validSkillUri(params.uri) then F.raiseError(McpException(unknown))
          else
            run(SkillOp.ReadFile(params.uri)).flatMap {
              case Some(contents) => F.pure(ReadResourceResult(List(contents), ttl, scope))
              case None           => F.raiseError(McpException.resourceNotFound(params.uri))
            }
        else base.resources.fold(F.raiseError[ReadResourceResult | InputRequiredResult](McpException.resourceNotFound(params.uri)))(_.read(params))

    new McpServer(
      base.info, base.instructions, base.tools, Some(resources), base.prompts, base.completions, base.subscriptions,
      base.discoveryTtlMs, Some(extensions.updated(extensionId, capability)), base.customHandlers ++ handlers, base.onUnhandled
    )

  private val schemeRegex = "^[A-Za-z][A-Za-z0-9+.-]*$"

  private[skills] def isSafeUri(uri: String): Boolean =
    if uri.startsWith("skill://") then SkillCatalog.validSkillUri(uri)
    else isSafeGenericUri(uri)

  private[skills] def isSafeDirectoryUri(uri: String): Boolean =
    !uri.endsWith("/") && isSafeUri(uri)

  private def isSafeGenericUri(uri: String): Boolean =
    val sep = uri.indexOf("://")
    if sep <= 0 then false
    else
      val scheme = uri.substring(0, sep)
      val rest   = uri.substring(sep + 3)
      val lower  = rest.toLowerCase(Locale.ROOT)
      scheme.matches(schemeRegex) &&
        rest.nonEmpty &&
        !rest.endsWith("/") &&
        !rest.contains('\\') &&
        !rest.contains('\u0000') &&
        !rest.contains('?') &&
        !rest.contains('#') &&
        !lower.contains("%2e") &&
        !lower.contains("%2f") &&
        !lower.contains("%5c") &&
        rest.split("/", -1).forall(part => part.nonEmpty && part != "." && part != "..")

  private def unknown: JsonRpcError             = JsonRpcError(ErrorCode.InvalidParams, "Unknown skill or skill file")
  private def invalidDirectoryUri: JsonRpcError = JsonRpcError(ErrorCode.InvalidParams, "Invalid directory URI")
