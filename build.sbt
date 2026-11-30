import org.scalafmt.sbt.ScalafmtPlugin.autoImport._
import sbtcrossproject.CrossPlugin.autoImport.{crossProject, CrossType}

lazy val commonSettings = Seq(
    organization := "io.github.aimacode",
    version := "0.1.0-SNAPSHOT",
    scalaVersion := "2.13.1",
    scalafmtConfig := file(".scalafmt"),
    // the JVM and JS projects share their sources: formatting them on both compiles at once in CI lets one
    // formatter read a file while the other one rewrites it, and a source compiled empty loses its classes
    scalafmtOnCompile := !sys.env.contains("CI"),
    coverageEnabled := false,
    coverageMinimum := 70,
    coverageFailOnMinimum := false,
    autoCompilerPlugins := true
  )

lazy val aima = (project in file("."))
  .settings(commonSettings: _*)
  .settings(name := "aima-scala", skip in publish := true)
  .aggregate(core.jvm, core.js)

lazy val core = crossProject(JSPlatform, JVMPlatform)
  .crossType(CrossType.Pure)
  .in(file("core"))
  .settings(commonSettings: _*)
  .settings(name := "aima")
  .settings(dependencies.commonDependencies)
  .jsSettings(scalafmtOnCompile := false)
