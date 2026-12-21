ThisBuild / scalaVersion      := "3.10.1"
ThisBuild / organization      := "org.channingwalton"
ThisBuild / version           := "0.1.0-SNAPSHOT"
ThisBuild / scalafmtOnCompile := true

lazy val commonSettings = Seq(
  libraryDependencies ++= Seq(
    "org.scalameta" %% "munit"             % "1.3.7" % Test,
    "org.typelevel" %% "munit-cats-effect" % "2.2.1" % Test
  )
)

lazy val root = (project in file("."))
  .aggregate(core, cats)
  .settings(
    name           := "treelog-direct-root",
    publish / skip := true
  )

lazy val core = (project in file("core"))
  .settings(
    commonSettings,
    name                                     := "treelog-direct-core",
    libraryDependencies += "org.scalameta" %% "munit-scalacheck" % "1.3.1" % Test
  )

lazy val cats = (project in file("cats"))
  .dependsOn(core)
  .settings(
    commonSettings,
    name := "treelog-direct-cats",
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-core"        % "2.13.0",
      "org.typelevel" %% "cats-laws"        % "2.13.0" % Test,
      "org.typelevel" %% "discipline-munit" % "2.0.0"  % Test
    )
  )

addCommandAlias("commitCheck", "clean;testFull")
