ThisBuild / scalaVersion := "2.13.14"

lazy val root = (project in file("."))
  .settings(
    name := "game-auction",
    libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.19" % Test
  )
