// Both plugins publish for sbt 2 under the `_sbt2_3` suffix.
// Note: in sbt 2, cross-built deps use plain `%%` — `%%%` (sbt-platform-deps)
// is gone and has no sbt 2 build.
addSbtPlugin("org.scala-native"   % "sbt-scala-native"              % "0.5.12")
addSbtPlugin("org.portable-scala" % "sbt-scala-native-crossproject" % "1.4.0")

// Releases are cut locally, not from CI (which only builds and tests), so there is no sbt-ci-release here —
// only the two pieces it would have bundled. Uploading to the Central Portal
// is built into sbt 2 itself (`sonaUpload` / `sonaRelease`).
addSbtPlugin("com.github.sbt" % "sbt-dynver" % "5.1.1")  // version from the git tag
addSbtPlugin("com.github.sbt" % "sbt-pgp"    % "2.4.0")  // publishSigned

// Scala.js, for the wire types (`protocol`) and the MCP Apps View library (`appsView`).
addSbtPlugin("org.scala-js"       % "sbt-scalajs"              % "1.22.0")
addSbtPlugin("org.portable-scala" % "sbt-scalajs-crossproject" % "1.4.0")
addSbtPlugin("org.scoverage" % "sbt-scoverage" % "2.4.4") // coverage of coreJVM: scripts/coverage.sh

// Wart.OptionPartial makes `Option.get` a compile error (build.sbt): it throws.
addSbtPlugin("org.wartremover" % "sbt-wartremover" % "3.6.3")
addRemoteCachePlugin
