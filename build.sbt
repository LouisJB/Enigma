val scalaVer = "3.7.4"

lazy val root = project
  .in(file("."))
  .settings(
    name := "enigma",
    version := "0.1.0-SNAPSHOT",
    scalaVersion := scalaVer,
    scalacOptions ++= Seq(
      "-unchecked",
      "-deprecation",
      "-feature",
      "-language:implicitConversions",
      "-language:existentials",
      "-Werror",
    ),
    libraryDependencies +=
      "org.jline" % "jline" % "3.28.0"
  )
