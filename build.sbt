ThisBuild / scalaVersion := "3.8.0"

lazy val nostrademus = (project in file("."))
    .settings(
      libraryDependencies += "org.scala-lang" %% "scala3-staging" % scalaVersion.value,
      libraryDependencies += "org.scala-lang" %% "scala3-library" % scalaVersion.value,
      libraryDependencies += "org.scalameta"  %% "munit"          % "1.0.0" % Test
    )
