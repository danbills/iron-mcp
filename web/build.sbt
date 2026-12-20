enablePlugins(ScalaJSPlugin)

name := "iron-mcp-site"
scalaVersion := "3.9.0"
scalacOptions ++= Seq("-deprecation", "-feature", "-Werror")

scalaJSUseMainModuleInitializer := true

libraryDependencies += "org.scala-js" %% "scalajs-dom" % "2.8.1"
