addSbtPlugin("org.scala-js" % "sbt-scalajs" % "1.23.0")

addSbtPlugin("com.github.sbt" % "sbt-ci-release" % "1.12.1")

addSbtPlugin("com.github.sbt" % "sbt-git" % "3.0.0")

addSbtPlugin("org.scalameta" % "sbt-scalafmt" % "2.6.2")

addSbtPlugin("com.raquo" % "sbt-buildkit" % "0.2.0")

addSbtPlugin("com.raquo" % "sbt-buildkit-scalajs" % "0.2.0")

addSbtPlugin("com.raquo" % "sbt-buildkit-dynver" % "0.2.0")

libraryDependencies += "org.scala-js" %% "scalajs-env-jsdom-nodejs" % "1.1.1"
