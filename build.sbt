name := "quimera-q128-financial"
organization := "org.quimera.labs.financial"
version := sys.env.getOrElse("RELEASE_VERSION", "2.0.0-RELEASE")

scalaVersion := "2.12.18"

enablePlugins(JmhPlugin)

val sparkVersion = "3.5.1"

libraryDependencies ++= Seq(
  "org.apache.spark" %% "spark-core" % sparkVersion % "provided",
  "org.apache.spark" %% "spark-sql" % sparkVersion % "provided",
  "org.apache.spark" %% "spark-catalyst" % sparkVersion % "provided",
  "org.scalatest" %% "scalatest" % "3.2.18" % Test
)

Compile / run := Defaults.runTask(
  Compile / fullClasspath,
  Compile / run / mainClass,
  Compile / run / runner
).evaluated

Compile / runMain := Defaults.runMainTask(
  Compile / fullClasspath,
  Compile / run / runner
).evaluated

scalacOptions ++= Seq(
  "-deprecation",
  "-feature",
  "-unchecked",
  "-encoding", "utf-8",
  "-opt:l:inline",
  "-opt-inline-from:org.quimera.labs.financial.**",
  "-opt-inline-from:org.apache.spark.sql.catalyst.expressions.quimera.**"
)

Test / fork := true
Test / javaOptions ++= Seq(
  "--add-opens=java.base/java.lang=ALL-UNNAMED",
  "--add-opens=java.base/java.lang.invoke=ALL-UNNAMED",
  "--add-opens=java.base/java.lang.reflect=ALL-UNNAMED",
  "--add-opens=java.base/java.io=ALL-UNNAMED",
  "--add-opens=java.base/java.net=ALL-UNNAMED",
  "--add-opens=java.base/java.nio=ALL-UNNAMED",
  "--add-opens=java.base/java.util=ALL-UNNAMED",
  "--add-opens=java.base/java.util.concurrent=ALL-UNNAMED",
  "--add-opens=java.base/java.util.concurrent.atomic=ALL-UNNAMED",
  "--add-opens=java.base/sun.nio.ch=ALL-UNNAMED",
  "--add-opens=java.base/sun.nio.cs=ALL-UNNAMED",
  "--add-opens=java.base/sun.security.action=ALL-UNNAMED",
  "--add-opens=java.base/sun.util.calendar=ALL-UNNAMED",
  "--add-opens=java.security.jgss/sun.security.krb5=ALL-UNNAMED"
)

run / fork := true
run / javaOptions ++= (Test / javaOptions).value

// ============================================================================
// MAVEN REPOSITORY DEPLOYMENT CONFIGURATION (GitHub Packages & Maven Central)
// ============================================================================
publishMavenStyle := true
Test / publishArtifact := false
pomIncludeRepository := { _ => false }

homepage := Some(url("https://github.com/Quimera-Laboratory/quimera-q128-financial"))
licenses := Seq("Apache-2.0" -> url("https://www.apache.org/licenses/LICENSE-2.0.txt"))
scmInfo := Some(
  ScmInfo(
    url("https://github.com/Quimera-Laboratory/quimera-q128-financial"),
    "scm:git:git@github.com:Quimera-Laboratory/quimera-q128-financial.git",
    Some("scm:git:https://github.com/Quimera-Laboratory/quimera-q128-financial.git")
  )
)
developers := List(
  Developer(
    id = "Quimera-Laboratory",
    name = "Quimera Laboratory Financial Engineering",
    email = "contact@quimera.labs.org",
    url = url("https://github.com/Quimera-Laboratory")
  )
)

publishTo := {
  val customRepoUrl = sys.env.get("MAVEN_REPO_URL").filter(_.nonEmpty)
  val sonatypeUser  = sys.env.get("SONATYPE_USERNAME").filter(_.nonEmpty)
  val githubRepo    = "https://maven.pkg.github.com/Quimera-Laboratory/quimera-q128-financial"

  if (customRepoUrl.isDefined) {
    Some("Custom Maven Repository" at customRepoUrl.get)
  } else if (sonatypeUser.isDefined) {
    val nexus = "https://s01.oss.sonatype.org/"
    if (isSnapshot.value)
      Some("snapshots" at nexus + "content/repositories/snapshots")
    else
      Some("releases" at nexus + "service/local/staging/deploy/maven2")
  } else {
    Some("GitHub Packages Maven Repository" at githubRepo)
  }
}

credentials ++= {
  val ghToken = sys.env.get("GITHUB_TOKEN").orElse(sys.env.get("MAVEN_TOKEN")).filter(_.nonEmpty)
  val ghActor = sys.env.getOrElse("GITHUB_ACTOR", "Quimera-Laboratory")
  val ghCreds = ghToken.map { token =>
    Credentials(
      "GitHub Package Registry",
      "maven.pkg.github.com",
      ghActor,
      token
    )
  }.toSeq

  val sonatypeCreds = for {
    user <- sys.env.get("SONATYPE_USERNAME").filter(_.nonEmpty)
    pass <- sys.env.get("SONATYPE_PASSWORD").filter(_.nonEmpty)
  } yield Credentials(
    "Sonatype Nexus Repository Manager",
    "s01.oss.sonatype.org",
    user,
    pass
  )

  val customCreds = for {
    realm <- sys.env.get("MAVEN_REALM").orElse(Some("Maven Repository"))
    host  <- sys.env.get("MAVEN_HOST").filter(_.nonEmpty)
    user  <- sys.env.get("MAVEN_USERNAME").filter(_.nonEmpty)
    pass  <- sys.env.get("MAVEN_PASSWORD").filter(_.nonEmpty)
  } yield Credentials(realm, host, user, pass)

  val fileCreds = {
    val credFile = Path.userHome / ".sbt" / ".credentials"
    if (credFile.exists()) Seq(Credentials(credFile)) else Seq.empty
  }

  ghCreds ++ sonatypeCreds.toSeq ++ customCreds.toSeq ++ fileCreds
}

