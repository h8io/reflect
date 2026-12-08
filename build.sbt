import Dependencies.*
import h8io.sbt.dependencies.*
import sbt.*

val ProjectName = "reflect"

// Every branch on the Scala version lists the versions it knows and ends here, so that a new one fails the build until
// each of them has been looked at
def unsupportedScala(version: String): Nothing = throw new MessageOnlyException(s"Unsupported Scala version $version")

organization := "io.h8"
organizationName := "H8IO"
organizationHomepage := Some(uri(s"https://github.com/h8io/$ProjectName"))
homepage := Some(uri(s"https://github.com/h8io/$ProjectName"))
scmInfo := Some(ScmInfo(uri(s"https://github.com/h8io/$ProjectName"), s"scm:git@github.com:h8io/$ProjectName.git"))
licenses := List(License.Apache2)
developers := List(
  Developer(id = "eshu", name = "Pavel", email = "tjano.xibalba@gmail.com", url = uri("https://github.com/eshu/")))

versionScheme := Some("semver-spec")

coverageSummaryStmtLowThreshold := 100
coverageSummaryStmtHighThreshold := 100
coverageSummaryBranchLowThreshold := 100
coverageSummaryBranchHighThreshold := 100

// sbt-dynver computes the version once for the whole build, from these two in ThisBuild
ThisBuild / dynverSonatypeSnapshots := true
ThisBuild / dynverSeparator := "-"

scalacOptions ++= {
  CrossVersion.partialVersion(scalaVersion.value) match {
    case Some((2, 13)) =>
      Seq(
        "-Xsource:3",
        "--deprecation",
        "--feature",
        "--unchecked",
        "-Xlint:_",
        "-Xfatal-warnings",
        "-opt:l:inline",
        "-opt-warnings",
        "--explain-types",
        "--language:_",
        "-Wunused:_",
        "-Wdead-code",
        "-Wvalue-discard",
        "-Wnonunit-statement"
      )
    case Some((3, 9)) =>
      Seq(
        "-deprecation",
        "-feature",
        "-unchecked",
        "-Wall",
        "-Werror",
        "-explain",
        "-opt",
        "-Wopt:at-inline-failed-summary",
        // Scala 2 needs the trailing `_` to eta-expand a method without an expected function type, Scala 3 does not
        "-Wconf:msg=eta-expansion is unnecessary:s"
      )
    case _ => unsupportedScala(scalaVersion.value)
  }
}

// For code whose statements are values on purpose: a ScalaMock expectation or a ScalaTest assertion in tests. Those
// are spared the warnings about discarded values. On 2.13 the category of -Wnonunit-statement is shared with the
// warning about a pure expression in statement position, which they lose as well.
def lenientScalacOptions(scalaVersion: String): Seq[String] =
  CrossVersion.partialVersion(scalaVersion) match {
    case Some((2, 13)) => Seq("-Wconf:cat=w-flag-value-discard:s,cat=other-pure-statement:s")
    case Some((3, 9)) => Seq("-Wconf:name=ValueDiscarding:s,name=UnusedNonUnitValue:s")
    case _ => unsupportedScala(scalaVersion)
  }

Test / scalacOptions ++= lenientScalacOptions(scalaVersion.value)

javacOptions ++= Seq("-target", "8")

scalaVersion := "2.13.18"
crossScalaVersions += "3.9.0"

libraryDependencies ++= TestBundle % Test

// The library is plain Scala and runs on JavaScript as it does on the JVM: one source tree, under shared/, built for
// both. Its code is measured on the JVM.
val reflect = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Full)
  .in(file("."))
  .enablePlugins(ScoverageSummaryPlugin)
  .settings(
    name := ProjectName,
    // The Scala 2 macros need the compiler's reflection API, which the compiler brings along wherever they expand
    libraryDependencies ++= {
      CrossVersion.partialVersion(scalaVersion.value) match {
        case Some((2, 13)) => Seq("org.scala-lang" % "scala-reflect" % scalaVersion.value % Provided)
        case Some((3, 9)) => Nil
        case _ => unsupportedScala(scalaVersion.value)
      }
    }
  )
  .jsSettings(coverageEnabled := false)

val root = (project in file("."))
  .enablePlugins(ScoverageSummaryPlugin)
  .settings(name := s"$ProjectName-all", publish / skip := true)
  .aggregate(reflect.jvm, reflect.js)
