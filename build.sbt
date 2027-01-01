import org.scalajs.linker.interface.ModuleSplitStyle
import sbtassembly.AssemblyPlugin.autoImport.*
import sbtassembly.MergeStrategy

lazy val scala3Version = "3.9.0"
lazy val http4sVersion = "0.23.39"
lazy val slf4jVersion = "2.0.20"
lazy val logbackVersion = "1.6.8"
lazy val tapirVersion = "1.14.2"
lazy val log4catsVersion = "2.8.0"
lazy val fastexcelVersion = "0.20.3"
lazy val circeVersion = "0.14.17"
lazy val projectScalacOptions = Seq(
  "-encoding",
  "utf-8",
  "-deprecation",
  "-feature",
  "-unchecked",
  "-language:strictEquality",
  "-Werror",
  "-Wunused:all",
  "-Yexplicit-nulls",
  "-Wsafe-init"
//  "-explain"
)
lazy val sharedDependencies = Seq(
  "io.circe" %% "circe-core" % circeVersion,
  "io.circe" %% "circe-generic" % circeVersion,
  "io.github.iltotore" %% "iron" % "3.4.1",
  "io.github.iltotore" %% "iron-cats" % "3.4.1",
  "org.scalactic" %% "scalactic" % "3.2.20",
  "org.scalatest" %% "scalatest" % "3.2.20" % "test",
  "org.scalacheck" %% "scalacheck" % "1.20.0" % "test",
  "org.scalatestplus" %% "scalacheck-1-17" % "3.2.18.0" % "test",
  "org.typelevel" %% "cats-core" % "2.13.0",
  "org.typelevel" %% "cats-kernel" % "2.13.0",
  "org.typelevel" %% "kittens" % "3.5.0",
  "dev.hnaderi" %% "edomata-core" % "0.13.2",
  "org.scala-graph" %% "graph-core" % "2.0.3",
  "dev.optics" %% "monocle-core" % "3.3.0",
  "dev.optics" %% "monocle-macro" % "3.3.0"
)

// ThisBuild / wartremoverErrors ++= Warts.unsafe
ThisBuild / autoAPIMappings := true

inThisBuild(
  List(
    scalaVersion := scala3Version,
    semanticdbEnabled := true,
    semanticdbVersion := scalafixSemanticdb.revision
  )
)



// ThisBuild / Compile / doc / scalacOptions ++= Seq(
//   "-project-version",
//   version.value,
//   "-siteroot",
//   (baseDirectory.value / "docs").getAbsolutePath,
// )

/**
 * The API DTOs and their circe codecs, shared by the backend and the SPA so the JSON contract is written once. The same sources
 * (`shared/src`) are compiled twice, for the JVM (`sharedJvm`, used by `service`) and for Scala.js (`sharedJs`, used by `frontend`). It
 * depends on circe only: no domain type crosses into it.
 */
lazy val sharedSettings = Seq(
  scalaVersion := scala3Version,
  scalacOptions ++= projectScalacOptions,
  Compile / unmanagedSourceDirectories += (ThisBuild / baseDirectory).value / "shared" / "src" / "main" / "scala",
  Test / unmanagedSourceDirectories += (ThisBuild / baseDirectory).value / "shared" / "src" / "test" / "scala",
  libraryDependencies ++= Seq(
    "io.circe" %% "circe-core" % circeVersion,
    "io.circe" %% "circe-generic" % circeVersion,
    "io.circe" %% "circe-parser" % circeVersion % Test,
    "org.scalatest" %% "scalatest" % "3.2.20" % Test,
  ),
)

lazy val sharedJvm = project
  .in(file("shared/.jvm"))
  .settings(sharedSettings)
  .settings(name := "rstmanager-shared")

lazy val sharedJs = project
  .in(file("shared/.js"))
  .enablePlugins(ScalaJSPlugin)
  .settings(sharedSettings)
  .settings(name := "rstmanager-shared-js")

lazy val domain = project
  .in(file("domain"))
  .settings(
    name := "rstmanager-domain",
    scalaVersion := scala3Version,
    scalacOptions ++= projectScalacOptions,
    libraryDependencies ++= Seq() ++ sharedDependencies
  )

lazy val service = project
  .in(file("service"))
  .dependsOn(domain % "compile->compile;test->test", sharedJvm)
  .settings(
    name := "rstmanager-service",
    scalaVersion := scala3Version,
    scalacOptions ++= projectScalacOptions,
    Compile / mainClass := Some("io.github.nicolasfara.rstmanager.planning.service.Main"),
    assembly / mainClass := Some("io.github.nicolasfara.rstmanager.planning.service.Main"),
    assembly / assemblyJarName := "rstmanager-service.jar",
    assembly / assemblyMergeStrategy := {
      case PathList("META-INF", "maven", "org.webjars", "swagger-ui", "pom.properties") => MergeStrategy.singleOrError
      case PathList("META-INF", "resources", "webjars", "swagger-ui", _*) => MergeStrategy.singleOrError
      case PathList("META-INF", "MANIFEST.MF") => MergeStrategy.discard
      case PathList("META-INF", "INDEX.LIST") => MergeStrategy.discard
      case PathList("META-INF", "DEPENDENCIES") => MergeStrategy.discard
      case PathList("META-INF", "LICENSE" | "LICENSE.txt" | "NOTICE" | "NOTICE.txt") => MergeStrategy.discard
      case PathList("META-INF", "versions", _, "module-info.class") => MergeStrategy.discard
      case PathList("META-INF", file) if file.endsWith(".SF") || file.endsWith(".DSA") || file.endsWith(".RSA") => MergeStrategy.discard
      case PathList("META-INF", "services", _*) => MergeStrategy.concat
      case "module-info.class" => MergeStrategy.discard
      case other => (assembly / assemblyMergeStrategy).value(other)
    },
    libraryDependencies ++= Seq(
      "io.github.iltotore" %% "iron-circe" % "3.4.1",
      "dev.hnaderi" %% "edomata-backend" % "0.13.2",
      "dev.hnaderi" %% "edomata-skunk-circe" % "0.13.1",
      "com.github.jwt-scala" %% "jwt-circe" % "12.0.0",
      "com.softwaremill.sttp.tapir" %% "tapir-http4s-server" % tapirVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-json-circe" % tapirVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-swagger-ui-bundle" % tapirVersion,
      "org.http4s" %% "http4s-ember-server" % http4sVersion,
      "org.http4s" %% "http4s-ember-client" % http4sVersion,
      "org.typelevel" %% "log4cats-slf4j" % log4catsVersion,
      "org.slf4j" % "slf4j-api" % slf4jVersion,
      // xlsx writer for the warehouse export (Apache-2.0; only depends on opczip) and reader for the material import (Apache-2.0; aalto-xml,
      // commons-compress); the tests also read back the written files with it.
      "org.dhatim" % "fastexcel" % fastexcelVersion,
      "org.dhatim" % "fastexcel-reader" % fastexcelVersion,
      "ch.qos.logback" % "logback-classic" % logbackVersion % Runtime
    ) ++ sharedDependencies
  )

lazy val frontend = project
  .in(file("frontend"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(sharedJs)
  .settings(
    name := "rstmanager",
    scalaVersion := scala3Version,
    scalacOptions ++= projectScalacOptions,
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= {
      _.withModuleKind(ModuleKind.ESModule)
    },
    // The frontend is a Scala.js module: under sbt 2 `%%` resolves to Scala.js (sjs1) artifacts here. It cannot depend on
    // the JVM `domain`/`service` code; the API DTOs come from `sharedJs`.
    libraryDependencies ++= Seq(
      "org.scala-js" %% "scalajs-dom" % "2.8.0",
      "com.raquo" %% "laminar" % "17.2.0",
      "io.circe" %% "circe-core" % circeVersion,
      "io.circe" %% "circe-generic" % circeVersion,
      "io.circe" %% "circe-parser" % circeVersion,
      "org.scalatest" %% "scalatest" % "3.2.20" % Test
    )
  )

lazy val root = project
  .in(file("."))
  .enablePlugins(ScalaUnidocPlugin)
  .aggregate(sharedJvm, sharedJs, domain, service, frontend)
  .settings(
    name := "rstmanager",
    ScalaUnidoc / unidoc / unidocProjectFilter := inAnyProject -- inProjects(frontend, sharedJs),
    ScalaUnidoc / unidoc / scalacOptions ++= Seq(
      "-project-version",
      version.value,
      // "-siteroot",
      // (baseDirectory.value / "docs").getAbsolutePath,
    ),
    publish / skip := true
  )
