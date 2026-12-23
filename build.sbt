ThisBuild / version      := "0.1.0"
ThisBuild / scalaVersion := "2.13.18"
ThisBuild / organization := "org.example"

val spinalVersion = "1.15.1"

lazy val spinaltest = (project in file("."))
  .settings(
    name := "spinaltest",
    Compile / scalaSource := baseDirectory.value / "hw" / "spinal",
    Test / scalaSource    := baseDirectory.value / "hw" / "test",
    libraryDependencies ++= Seq(
      "com.github.spinalhdl" %% "spinalhdl-core" % spinalVersion,
      "com.github.spinalhdl" %% "spinalhdl-lib"  % spinalVersion,
      "org.scalatest"        %% "scalatest"      % "3.2.20" % Test,
      compilerPlugin("com.github.spinalhdl" %% "spinalhdl-idsl-plugin" % spinalVersion)
    ),
    // SpinalHDL needs its own JVM, separate from sbt's
    fork := true,
    scalacOptions ++= Seq("-deprecation", "-feature", "-language:reflectiveCalls"),
    Test / parallelExecution := false
  )
