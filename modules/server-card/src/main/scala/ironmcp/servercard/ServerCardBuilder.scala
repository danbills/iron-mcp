package ironmcp
package servercard

import cats.Functor
import cats.syntax.all.*
import io.circe.JsonObject
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.*
import ironmcp.server.{McpServer, ServerHandler}

/** Derives [[ServerCard]] documents from live MCP server metadata (`Implementation`,
  * [[McpServer]], [[DiscoverResult]], or any [[ServerHandler]]) so servers do not
  * hand-sync identity and protocol version metadata in two places.
  */
object ServerCardBuilder:

  /** Derives a [[ServerCard]] from an MCP [[Implementation]] and a list of [[Remote]] endpoints.
    *
    *   - `name` defaults to `info.name` (or `s"$namespace/${info.name}"` when `namespace` is supplied
    *     and `info.name` does not already contain `/`), validated against [[ServerNameC]].
    *   - `version` comes from `info.version`, validated against [[ServerVersionC]].
    *   - `description` defaults to `info.description`, validated against [[ServerDescriptionC]]
    *     (1..100 chars per the v1 Server Card schema).
    *   - `title`, `websiteUrl`, and `icons` are carried over from `info` unless overridden.
    */
  def fromImplementation(
      info: Implementation,
      remotes: List[Remote] = Nil,
      namespace: Option[String] = None,
      name: Option[ServerName] = None,
      description: Option[ServerDescription] = None,
      title: Option[ServerTitle] = None,
      repository: Option[Repository] = None,
      _meta: Option[MetaObject] = None
  ): Either[String, ServerCard] =
    val resolvedName: Either[String, ServerName] = name match
      case Some(explicit) => Right(explicit)
      case None =>
        val rawInfoName: String = info.name
        val candidate = namespace match
          case Some(ns) if !rawInfoName.contains('/') => s"$ns/$rawInfoName"
          case _                                      => rawInfoName
        candidate.refineEither[ServerNameC].left.map(err =>
          s"server name '$candidate' is not a valid reverse-DNS ServerName: $err"
        )

    val resolvedVersion: Either[String, ServerVersion] =
      (info.version: String).refineEither[ServerVersionC].left.map(err =>
        s"server version '${info.version: String}' is not a valid ServerVersion: $err"
      )

    val resolvedDescription: Either[String, ServerDescription] = description match
      case Some(explicit) => Right(explicit)
      case None =>
        info.description match
          case None =>
            Left("ServerCard requires a description (1..100 chars); set Implementation.description or pass description")
          case Some(raw) =>
            (raw: String).refineEither[ServerDescriptionC].left.map(err =>
              s"server description is not a valid ServerDescription (1..100 chars): $err"
            )

    val resolvedTitle: Either[String, Option[ServerTitle]] = title match
      case Some(explicit) => Right(Some(explicit))
      case None =>
        info.title match
          case None => Right(None)
          case Some(raw) =>
            (raw: String).refineEither[ServerTitleC].map(Some(_)).left.map(err =>
              s"server title is not a valid ServerTitle (1..100 chars): $err"
            )

    for
      cardName    <- resolvedName
      cardVersion <- resolvedVersion
      cardDesc    <- resolvedDescription
      cardTitle   <- resolvedTitle
    yield ServerCard(
      name = cardName,
      version = cardVersion,
      description = cardDesc,
      title = cardTitle,
      websiteUrl = info.websiteUrl,
      repository = repository,
      icons = info.icons,
      remotes = Option.when(remotes.nonEmpty)(remotes),
      _meta = _meta
    )

  /** Derives a [[ServerCard]] directly from an [[McpServer]] and its Streamable HTTP endpoint URL. */
  def fromServer[F[_]](
      server: McpServer[F],
      endpointUrl: RemoteUrl,
      headers: Option[List[KeyValueInput]] = None,
      variables: Option[Map[String, Input]] = None,
      extensionsInfo: Option[Map[ExtensionKey, JsonObject]] = None,
      namespace: Option[String] = None,
      name: Option[ServerName] = None,
      description: Option[ServerDescription] = None,
      title: Option[ServerTitle] = None,
      repository: Option[Repository] = None,
      _meta: Option[MetaObject] = None
  ): Either[String, ServerCard] =
    val remote = Remote.streamableHttp(
      url = endpointUrl,
      supportedProtocolVersions = List(ServerCardExtension.protocolVersionString(LatestProtocolVersion)),
      headers = headers,
      variables = variables,
      extensionsInfo = extensionsInfo
    )
    fromImplementation(
      info = server.info,
      remotes = List(remote),
      namespace = namespace,
      name = name,
      description = description,
      title = title,
      repository = repository,
      _meta = _meta
    )

  /** Derives a [[ServerCard]] from an [[McpServer]] and explicit [[Remote]] definitions. */
  def fromServerRemotes[F[_]](
      server: McpServer[F],
      remotes: List[Remote],
      namespace: Option[String] = None,
      name: Option[ServerName] = None,
      description: Option[ServerDescription] = None,
      title: Option[ServerTitle] = None,
      repository: Option[Repository] = None,
      _meta: Option[MetaObject] = None
  ): Either[String, ServerCard] =
    fromImplementation(
      info = server.info,
      remotes = remotes,
      namespace = namespace,
      name = name,
      description = description,
      title = title,
      repository = repository,
      _meta = _meta
    )

  /** Derives a [[ServerCard]] from a [[DiscoverResult]] (extracting `_meta.serverInfo` and
    * `supportedVersions` for the Streamable HTTP remote).
    */
  def fromDiscover(
      discover: DiscoverResult,
      endpointUrl: RemoteUrl,
      headers: Option[List[KeyValueInput]] = None,
      variables: Option[Map[String, Input]] = None,
      extensionsInfo: Option[Map[ExtensionKey, JsonObject]] = None,
      namespace: Option[String] = None,
      name: Option[ServerName] = None,
      description: Option[ServerDescription] = None,
      title: Option[ServerTitle] = None,
      repository: Option[Repository] = None,
      _meta: Option[MetaObject] = None
  ): Either[String, ServerCard] =
    discover._meta.flatMap(_.serverInfo) match
      case None =>
        Left("DiscoverResult does not include _meta['io.modelcontextprotocol/serverInfo']")
      case Some(info) =>
        val versions = discover.supportedVersions.map(ServerCardExtension.protocolVersionString)
        val remote = Remote.streamableHttp(
          url = endpointUrl,
          supportedProtocolVersions = versions,
          headers = headers,
          variables = variables,
          extensionsInfo = extensionsInfo
        )
        fromImplementation(
          info = info,
          remotes = List(remote),
          namespace = namespace,
          name = name,
          description = description,
          title = title,
          repository = repository,
          _meta = _meta
        )

  /** Queries `server/discover` on any [[ServerHandler]] (including wrapped handlers such as
    * `TaskServer` or `EventsServer`) and builds a consistent [[ServerCard]].
    */
  def fromHandler[F[_]: Functor](
      handler: ServerHandler[F],
      endpointUrl: RemoteUrl,
      headers: Option[List[KeyValueInput]] = None,
      variables: Option[Map[String, Input]] = None,
      extensionsInfo: Option[Map[ExtensionKey, JsonObject]] = None,
      namespace: Option[String] = None,
      name: Option[ServerName] = None,
      description: Option[ServerDescription] = None,
      title: Option[ServerTitle] = None,
      repository: Option[Repository] = None,
      _meta: Option[MetaObject] = None
  ): F[Either[String, ServerCard]] =
    val request = JsonRpcMessage.Request(
      id = RequestId.Num(1L),
      method = "server/discover",
      params = Some(
        DiscoverParams(
          _meta = RequestMeta(
            protocolVersion = LatestProtocolVersion,
            clientCapabilities = ClientCapabilities()
          )
        ).asJson
      )
    )
    handler.handle(request).map {
      case Some(JsonRpcMessage.Success(_, result)) =>
        result.as[DiscoverResult].left.map(e => s"failed to decode server/discover result: ${e.message}").flatMap { discover =>
          fromDiscover(
            discover = discover,
            endpointUrl = endpointUrl,
            headers = headers,
            variables = variables,
            extensionsInfo = extensionsInfo,
            namespace = namespace,
            name = name,
            description = description,
            title = title,
            repository = repository,
            _meta = _meta
          )
        }
      case Some(JsonRpcMessage.Failure(_, err)) =>
        Left(s"server/discover failed (${err.code}): ${err.message}")
      case other =>
        Left(s"server/discover returned unexpected message: $other")
    }

  /** Checks a [[ServerCard]] against a live runtime [[DiscoverResult]] per the
    * "Consistency with Runtime Behavior" section of the MCP Server Card discovery spec.
    *
    * Returns a list of human-readable discrepancies (empty when consistent).
    */
  def checkConsistency(card: ServerCard, discover: DiscoverResult): List[String] =
    val buf = List.newBuilder[String]

    discover._meta.flatMap(_.serverInfo).foreach { info =>
      val cardName: String = card.name
      val infoName: String = info.name
      if infoName.contains('/') && infoName != cardName then
        buf += s"name mismatch: card='$cardName', runtime='$infoName'"
      if (info.version: String) != (card.version: String) then
        buf += s"version mismatch: card='${card.version: String}', runtime='${info.version: String}'"
      info.title.foreach { runtimeTitle =>
        card.title.foreach { cardTitle =>
          if (runtimeTitle: String) != (cardTitle: String) then
            buf += s"title mismatch: card='${cardTitle: String}', runtime='${runtimeTitle: String}'"
        }
      }
      info.description.foreach { runtimeDesc =>
        if (runtimeDesc: String) != (card.description: String) then
          buf += s"description mismatch: card='${card.description: String}', runtime='${runtimeDesc: String}'"
      }
    }

    val runtimeVersions = discover.supportedVersions.map(v => v: String).toSet
    card.remotes.getOrElse(Nil).foreach { remote =>
      remote.supportedProtocolVersions.foreach { cardVersions =>
        val cardSet = cardVersions.map(v => v: String).toSet
        if cardSet.nonEmpty && runtimeVersions.nonEmpty && cardSet.intersect(runtimeVersions).isEmpty then
          buf += s"supportedProtocolVersions mismatch on remote '${remote.url: String}': card=${cardSet.mkString(",")}, runtime=${runtimeVersions.mkString(",")}"
      }
    }

    buf.result()
