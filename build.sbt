scalaVersion := "3.10.1"

testFrameworks += new TestFramework("org.scalacheck.ScalaCheckFramework")

libraryDependencies += "org.typelevel" %% "toolkit" % "0.2.0" 

libraryDependencies ++= Seq(
  "org.typelevel" %% "toolkit-test" % "0.2.0" % Test,
  "org.typelevel" %% "toolkit" % "0.2.0" % Test
)

Compile / unmanagedResourceDirectories += (LocalRootProject / baseDirectory).value / "inputs"

lazy val shared = project.in(file("shared"))

def dayProject(num: Int) =
  val name = f"d$num%02d"
  val dir = f"$num%02d"
  sbt.Project(name, file(dir)).dependsOn(shared) // hacky :/
    

lazy val d01 = dayProject(1)
lazy val d02 = dayProject(2)
lazy val d03 = dayProject(3)
lazy val d04 = dayProject(4)
lazy val d05 = dayProject(5)
