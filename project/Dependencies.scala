import sbt.*
import sbt.Keys.scalaVersion

/** Dependencies for reuse in different parts of the build */
object Dependencies {
  val scala212 = "2.12.21"
  val scala213 = "2.13.18"
  val scala3 = "3.9.0"

  val scalaVersions = Seq(scala212, scala213, scala3) // When updating these also update ci.yml and .mergify.yml

  val slf4j = "org.slf4j" % "slf4j-api" % "2.0.20"
  val typesafeConfig = "com.typesafe" % "config" % "1.4.10"
  val reactiveStreamsVersion = "1.0.4"
  val reactiveStreams = "org.reactivestreams" % "reactive-streams" % reactiveStreamsVersion
  val reactiveStreamsTCK = "org.reactivestreams" % "reactive-streams-tck" % reactiveStreamsVersion
  val scalaCollectionCompat = Def.setting {
    CrossVersion.partialVersion(scalaVersion.value) match {
      case Some((2, n)) if n == 12 =>
        Seq("org.scala-lang.modules" %% "scala-collection-compat" % "2.14.0")
      case _ =>
        Seq.empty
    }
  }
  val catsEffect = "org.typelevel" %% "cats-effect" % "3.7.1"
  // cats-laws must match the cats-core version pulled in by catsEffect
  val catsLaws = "org.typelevel" %% "cats-laws" % "2.13.0"
  val disciplineMunit = "org.typelevel" %% "discipline-munit" % "2.0.0"
  val fs2Core    = "co.fs2"        %% "fs2-core"    % "3.16.0"
  val munitCatsEffect = "org.typelevel" %% "munit-cats-effect" % "2.2.1"
  val scalatestplusTestNG = "org.scalatestplus" %% "testng-7-5" % "3.2.17.0"
  val zioVersion = "2.1.28"
  val zio = "dev.zio" %% "zio" % zioVersion
  val zioStreams = "dev.zio" %% "zio-streams" % zioVersion
  val zioInteropCats = "dev.zio" %% "zio-interop-cats" % "23.1.0.15"
  val zioTest = "dev.zio" %% "zio-test" % zioVersion
  val zioTestSbt = "dev.zio" %% "zio-test-sbt" % zioVersion

  def mainDependencies = Seq(slf4j, typesafeConfig, reactiveStreams, catsEffect, fs2Core)

  val junit = Seq(
    "junit" % "junit-dep" % "4.11",
    "com.github.sbt" % "junit-interface" % "0.13.3"
  )
  val logback = "ch.qos.logback" % "logback-classic" % "1.6.10"
  val hikariCP = "com.zaxxer" % "HikariCP" % "7.1.0"
  val dropwizardMetricsVersion = "4.2.40"
  val dropwizardMetrics = Seq(
    "io.dropwizard.metrics" % "metrics-core" % dropwizardMetricsVersion,
    "io.dropwizard.metrics" % "metrics-healthchecks" % dropwizardMetricsVersion
  )

  val h2 = "com.h2database" % "h2" % "2.5.252"
  val sqlServer = "com.microsoft.sqlserver" % "mssql-jdbc" % "13.6.3.jre11"

  val testDBs = Seq(
    h2,
    sqlServer,
    "org.apache.derby" % "derby" % "10.16.1.1",
    "org.apache.derby" % "derbytools" % "10.16.1.1",
    "org.xerial" % "sqlite-jdbc" % "3.55.0.0",
    "org.hsqldb" % "hsqldb" % "2.7.4",
    "org.postgresql" % "postgresql" % "42.7.15",
    "com.mysql" % "mysql-connector-j" % "26.10.0",
    "com.oracle.database.jdbc.debug" % "ojdbc8_g" % "21.24.0.0",
    "com.ibm.db2.jcc" % "db2jcc" % "db2jcc4"
  )

  val paxExamVersion = "4.14.0"
  val paxExam = Seq(
    "org.ops4j.pax.exam"     % "pax-exam-container-native"  % paxExamVersion,
    "org.ops4j.pax.exam"     % "pax-exam-junit4"            % paxExamVersion,
    "org.ops4j.pax.exam"     % "pax-exam-link-assembly"     % paxExamVersion,
    "org.apache.felix"       % "org.apache.felix.framework" % "8.0.0"
  )
}
