resolvers += "Sonatype Repository" at "https://oss.sonatype.org/content/groups/public"

// check latest updates for the dependencies
addSbtPlugin("com.timushev.sbt" % "sbt-updates" % "0.6.4")

// add Kotlin support
// Versions 3.1+ replace Scala compilation; keep support for this mixed-language project.
addSbtPlugin("org.jetbrains.scala" % "sbt-kotlin-plugin" % "3.0.4")

