// format: off
import FreeGen2.*
import sbt.librarymanagement.ModuleFilter

val catsVersion = "2.13.0"
val catsEffectVersion = "3.7.1"
val circeVersion = "0.14.17"
val fs2Version = "3.16.0"
val h2Version = "2.5.252"
val hikariVersion = "7.1.0"
val munitVersion = "1.3.7"
val mysqlVersion = "26.10.0"
val postgisVersion = "2025.1.1"
val postgresVersion = "42.7.15"
val scalatestVersion = "3.2.20"
val slf4jVersion = "2.0.20"
val weaverVersion = "0.8.4"
val zioInteropCats = "23.1.0.15"
val zioVersion = "2.1.27"

organization := "io.github.guymers"
homepage := Some(uri("https://github.com/guymers/foobie"))
licenses := Seq(License.MIT)
developers := List(
  Developer("guymers", "Sam Guymer", "@guymers", uri("https://github.com/guymers")),
)
ThisBuild / scmInfo := Some(ScmInfo(uri("https://github.com/guymers/foobie"), "git@github.com:guymers/foobie.git"))

scalaVersion := "3.3.9"
versionScheme := Some("pvp")

// need to stay on an LTS version (key referenced by name so the sbt-updates plugin doesn't need to be enabled)
SettingKey[ModuleFilter]("dependencyUpdatesFilter") := moduleFilter() - moduleFilter(organization = "org.scala-lang", name = "scala3-library")
Global / excludeLintKeys += SettingKey[ModuleFilter]("dependencyUpdatesFilter")

scalacOptions ++= Seq(
  "-deprecation",
  "-encoding", "UTF-8",
  "-explain",
  "-explain-types",
  "-feature",
  "-language:adhocExtensions",
  "-no-indent",
  "-release", "17",
  "-source:future",
  "-unchecked",
  "-Wconf:name=PatternMatchExhaustivity:error",
  "-Wnonunit-statement",
  "-Wunused:all",
  "-Wvalue-discard",
)

Compile / console / scalacOptions ~= filterScalacConsoleOpts
Test / console / scalacOptions ~= filterScalacConsoleOpts

// Maven Central requires a javadoc jar, but it does not need to have any content
Compile / packageDoc / mappings := Seq.empty

Compile / compile / wartremoverErrors := Warts.all
Compile / compile / wartremoverErrors --= Seq(
  Wart.Any,
  Wart.DefaultArguments,
  Wart.Equals,
  Wart.FinalCaseClass,
  Wart.ImplicitParameter,
  Wart.LeakingSealed,
  Wart.Nothing,
  Wart.Overloading,
  Wart.PublicInference,
)
Test / compile / wartremoverErrors := Seq(
  Wart.NonUnitStatements,
  Wart.Null,
  Wart.Return,
)

Global / excludeLintKeys += mimaPreviousArtifacts

lazy val noPublishSettings = Seq(
  publish / skip := true,
  mimaPreviousArtifacts := Set.empty,
)

def filterScalacConsoleOpts(options: Seq[String]) = {
  options.filterNot { opt =>
    opt == "-Xfatal-warnings" || opt.startsWith("-Xlint") || opt.startsWith("-W")
  }
}

def module(name: String) = Project(name, file(s"modules/$name"))
  .settings(moduleName := s"foobie-$name")
  .settings(
    mimaPreviousArtifacts := previousStableVersion.value.map(organization.value %% moduleName.value % _).toSet
  )

def moduleIT(name: String) = Project(s"$name-it", file(s"modules/$name-it"))
  .settings(moduleName := s"foobie-$name-it")
  .settings(
    publish / skip := true,
    Test / fork := true,
    Test / javaOptions += "-Xmx1000m",
  )
  .settings(Seq(
    Compile / javaSource := baseDirectory.value / ".." / name / "src" / "main-it" / "java",
    Compile / scalaSource := baseDirectory.value / ".." / name / "src" / "main-it" / "scala",
    Test / javaSource := baseDirectory.value / ".." / name / "src" / "it" / "java",
    Test / scalaSource := baseDirectory.value / ".." / name / "src" / "it" / "scala",
  ))
  .disablePlugins(MimaPlugin)

lazy val foobie = project.in(file("."))
  .settings(noPublishSettings)
  .settings(
    addCommandAlias("testUnit", ";modules/test"),
    addCommandAlias("testIntegration", ";integrationTests/test"),
  )
  .aggregate(
    modules, integrationTests,
    example, bench,
  )

lazy val modules = project.in(file("project/.root"))
  .settings(noPublishSettings)
  .aggregate(
    free, core,
    mysql,
    postgres, `postgres-circe`, postgis,
    hikari,
    munit, scalatest, weaver,
    zio,
  )
  .disablePlugins(MimaPlugin)

lazy val integrationTests = project.in(file("project/.root-integration"))
  .settings(noPublishSettings)
  .aggregate(`zio-it`)

lazy val free = module("free")
  .settings(freeGen2Settings)
  .settings(
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-core" % catsVersion,
      "org.typelevel" %% "cats-free" % catsVersion,
      "org.typelevel" %% "cats-effect-kernel" % catsEffectVersion,
    ),
    freeGen2Dir := (Compile / scalaSource).value / "doobie" / "free",
    freeGen2Package := "doobie.free",
    freeGen2Classes := List[Class[?]](
      classOf[java.sql.NClob],
      classOf[java.sql.Blob],
      classOf[java.sql.Clob],
      classOf[java.sql.DatabaseMetaData],
      classOf[java.sql.Driver],
      classOf[java.sql.Ref],
      classOf[java.sql.SQLData],
      classOf[java.sql.SQLInput],
      classOf[java.sql.SQLOutput],
      classOf[java.sql.Connection],
      classOf[java.sql.Statement],
      classOf[java.sql.PreparedStatement],
      classOf[java.sql.CallableStatement],
      classOf[java.sql.ResultSet]
    ),
  )

lazy val core = module("core")
  .settings(
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-core" % catsVersion,
      "org.typelevel" %% "cats-effect-kernel" % catsEffectVersion,
      "co.fs2" %% "fs2-core" % fs2Version,
      "org.tpolecat" %% "typename" % "1.1.2",

      "com.h2database" % "h2" % h2Version % Test,
      "dev.zio" %% "zio-interop-cats" % zioInteropCats % Test,
      "dev.zio" %% "zio-test" % zioVersion % Test,
      "dev.zio" %% "zio-test-sbt" % zioVersion % Test,
    ),
  )
  .dependsOn(free)

lazy val postgres = module("postgres")
  .settings(freeGen2Settings)
  .settings(
    libraryDependencies ++= Seq(
      "co.fs2" %% "fs2-core" % fs2Version,
      "org.postgresql" % "postgresql" % postgresVersion,

      "dev.zio" %% "zio-test" % zioVersion % Test,
      "dev.zio" %% "zio-test-sbt" % zioVersion % Test,
    ),
    freeGen2Dir := (Compile / scalaSource).value / "doobie" / "postgres" / "free",
    freeGen2Package := "doobie.postgres.free",
    freeGen2Classes := List[Class[?]](
      classOf[org.postgresql.copy.CopyIn],
      classOf[org.postgresql.copy.CopyManager],
      classOf[org.postgresql.copy.CopyOut],
      classOf[org.postgresql.largeobject.LargeObject],
      classOf[org.postgresql.largeobject.LargeObjectManager],
      classOf[org.postgresql.PGConnection]
    ),
    freeGen2Renames ++= Map(
      classOf[org.postgresql.copy.CopyDual] -> "PGCopyDual",
      classOf[org.postgresql.copy.CopyIn] -> "PGCopyIn",
      classOf[org.postgresql.copy.CopyManager] -> "PGCopyManager",
      classOf[org.postgresql.copy.CopyOut] -> "PGCopyOut",
    ),
  )
  .dependsOn(core % "compile->compile;test->test", zio % "test->compile")

lazy val postgis = module("postgis")
  .settings(
    libraryDependencies ++= Seq(
      "net.postgis" % "postgis-jdbc" % postgisVersion,
      "org.postgresql" % "postgresql" % postgresVersion,
    ),
  )
  .dependsOn(core, postgres % "test->test")

lazy val `postgres-circe` = module("postgres-circe")
  .settings(
    libraryDependencies ++= Seq(
      "io.circe" %% "circe-core" % circeVersion,
      "io.circe" %% "circe-parser" % circeVersion,
    ),
  )
  .dependsOn(core, postgres % "compile->compile;test->test")

lazy val mysql = module("mysql")
  .settings(
    libraryDependencies ++= Seq(
      "com.mysql" % "mysql-connector-j" % mysqlVersion,

      "dev.zio" %% "zio-test" % zioVersion % Test,
      "dev.zio" %% "zio-test-sbt" % zioVersion % Test,
    ),
  )
  .dependsOn(core % "compile->compile;test->test", zio % "test->compile")

lazy val hikari = module("hikari")
  .settings(
    libraryDependencies ++= Seq(
      "com.zaxxer" % "HikariCP" % hikariVersion,
      "org.slf4j" % "slf4j-api" % slf4jVersion,

      "org.slf4j" % "slf4j-nop" % slf4jVersion % Test,
      "dev.zio" %% "zio-test" % zioVersion % Test,
      "dev.zio" %% "zio-test-sbt" % zioVersion % Test,
    )
  )
  .dependsOn(core)

lazy val munit = module("munit")
  .settings(
    libraryDependencies ++= Seq(
      "org.scalameta" %% "munit" % munitVersion,

      "com.h2database" % "h2" % h2Version % Test,
    )
  )
  .dependsOn(core)

lazy val scalatest = module("scalatest")
  .settings(
    libraryDependencies ++= Seq(
      "org.scalatest" %% "scalatest" % scalatestVersion,

      "com.h2database" % "h2" % h2Version % Test,
    )
  )
  .dependsOn(core)

lazy val weaver = module("weaver")
  .settings(
    libraryDependencies ++= Seq(
      "com.disneystreaming" %% "weaver-cats" % weaverVersion,

      "com.h2database" % "h2" % h2Version % Test,
    ),
    testFrameworks += new TestFramework("weaver.framework.CatsEffect"),
  )
  .dependsOn(core)

lazy val zio = module("zio")
  .settings(moduleName := "zoobie")
  .settings(
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio" % zioVersion,
      "dev.zio" %% "zio-streams" % zioVersion,
      "dev.zio" %% "zio-interop-cats" % zioInteropCats,

      "dev.zio" %% "zio-test" % zioVersion % Optional,
      "com.mysql" % "mysql-connector-j" % mysqlVersion % Optional,
      "org.postgresql" % "postgresql" % postgresVersion % Optional,
      "net.postgis" % "postgis-jdbc" % postgisVersion % Optional,

      "dev.zio" %% "zio-test" % zioVersion % Test,
      "dev.zio" %% "zio-test-sbt" % zioVersion % Test,
    ),
  )
  .dependsOn(core)

lazy val `zio-it` = moduleIT("zio")
  .settings(moduleName := "zoobie-it")
  .settings(
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio-test" % zioVersion % Test,
      "dev.zio" %% "zio-test-sbt" % zioVersion % Test,
      "com.mysql" % "mysql-connector-j" % mysqlVersion % Test,
    ),
  )
  .dependsOn(zio, postgres)

lazy val example = project.in(file("modules/example"))
  .settings(noPublishSettings)
  .settings(Compile / compile / wartremoverErrors := Nil)
  .settings(Test / compile / wartremoverErrors := Nil)
  .settings(
    libraryDependencies ++= Seq(
      "co.fs2" %% "fs2-io" % fs2Version,
      "com.h2database" % "h2" % h2Version,
    )
  )
  .dependsOn(core, postgres, scalatest, hikari)

lazy val bench = project.in(file("modules/bench"))
  .settings(noPublishSettings)
  .settings(Compile / compile / wartremoverErrors := Nil)
  .settings(mimaPreviousArtifacts := Set.empty)
  .enablePlugins(JmhPlugin)
  .dependsOn(core, postgres)
