package scala.cli.integration

import com.eed3si9n.expecty.Expecty.expect

import scala.cli.integration.TestUtil.stableStdoutOf

class PublishLocalTestsDefault extends PublishLocalTestDefinitions with TestDefault {
  test("run --dep without sources respects a newer Scala library unless -S is explicit") {
    val olderScala = "3.7.4"
    val appScala   = Constants.scala3Next
    val org        = PublishTestInputs.testOrg
    val name       = "newer-scala-app"
    val dep        = s"$org:${name}_3:$testPublishVersion"
    TestInputs(
      os.rel / "Hello.scala" ->
        s"""//> using scala $appScala
           |//> using publish.organization $org
           |//> using publish.name $name
           |//> using publish.version $testPublishVersion
           |
           |@main def hello(): Unit = println('1'.isDigit)
           |""".stripMargin
    ).fromRoot { root =>
      val publishOptions = extraOptions ++ Seq("--doc=false", "--server=false")
      os.proc(TestUtil.cli, "--power", "publish", "local", ".", publishOptions)
        .call(cwd = root)

      val defaultVersion                = Seq("--cli-default-scala-version", olderScala)
      val runArgs                       = Seq("run", "--dep", dep) ++ extraOptions
      def runApp(args: String*): String =
        stableStdoutOf(TestUtil.cli, defaultVersion, runArgs, args)(cwd = root)
      expect(runApp() == "true")

      val app = root / "app"
      os.makeDir(app)
      val appArgs        = Seq("app", "-M", "hello", "--server=false")
      val emptyDirOutput = runApp(appArgs*)
      expect(emptyDirOutput == "true")
      os.write(app / "Marker.scala", "package marker\nobject Marker")
      val classpath = runApp((appArgs :+ "--command")*)
      expect(classpath.contains(s"scala3-library_3-$olderScala.jar"))

      val explicit =
        os.proc(TestUtil.cli, runArgs, "-S", olderScala, "--command", "--test")
          .call(cwd = root, stderr = os.Pipe)
      expect(explicit.out.text().contains(s"scala3-library_3-$olderScala.jar"))
      val warnings = explicit.err.text().linesIterator.filter(_.contains(dep)).toList
      expect(warnings.size == 1)
      expect(warnings.head.contains(appScala))
    }
  }

  test(
    s"publish local --cross $actualScalaVersion with ${Constants.scala213} and ${Constants.scala212}"
  ) {
    val expectedMessage = "Hello"
    val crossVersions   = Seq(actualScalaVersion, Constants.scala213, Constants.scala212)
    PublishTestInputs.inputs(message = expectedMessage, crossVersions = Some(crossVersions))
      .fromRoot { root =>
        os.proc(
          TestUtil.cli,
          "--power",
          "publish",
          "local",
          ".",
          extraOptions,
          "--cross"
        )
          .call(cwd = root)
        def publishedDep(scalaVersionSuffix: String) =
          s"${PublishTestInputs.testOrg}:${PublishTestInputs.testName}_$scalaVersionSuffix:$testPublishVersion"
        val r3 =
          stableStdoutOf(TestUtil.cli, "run", "--dep", publishedDep("3"), extraOptions)(cwd = root)
        expect(r3 == expectedMessage)
        val r213 = stableStdoutOf(
          TestUtil.cli,
          "run",
          "--dep",
          s"${PublishTestInputs.testOrg}::${PublishTestInputs.testName}:$testPublishVersion",
          "-S",
          Constants.scala213,
          extraOptions
        )(cwd = root)
        expect(r213 == expectedMessage)
        val r212 = stableStdoutOf(
          TestUtil.cli,
          "run",
          "--dep",
          publishedDep("2.12"),
          "-S",
          Constants.scala212,
          extraOptions
        )(cwd = root)
        expect(r212 == expectedMessage)
      }
  }
}
