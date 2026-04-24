package net.metrosystems.ufmplus.util

import org.scalatest.junit.JUnitSuite
import scala.io.Source
import org.junit.Test
import java.io.File

class TestModeUsageOnlyInTests extends JUnitSuite {
  @Test
  def verifyPresenceOfTest() {
    val sourceDirectory = new File("ufmp/src")
    val totalLoc: Double = countLinesOfCode(sourceDirectory)
    checkForTestModeUsage(sourceDirectory)
    
    println("Total Loc in Scala production code: " + totalLoc.toInt)
    val testDirectory = new File("ufmp/test")
    //checkForTestModeUsage(testDirectory)
    val totalLocInTests = countLinesOfCode(testDirectory)
    println("Total Loc in Scala test code: " + totalLocInTests.toInt)
    val coverageLevel: Double = totalLocInTests * 100 / totalLoc
    println("COVERAGE LEVEL : " + coverageLevel + " %")
  }

  def countLinesOfCode(directory: File): Double = {
    var totalLoc: Double = 0
    for (f <- walkTree(directory) if f.getName.endsWith(".scala")) {
      totalLoc = totalLoc + Source.fromFile(f).getLines.length
    }
    totalLoc
  }

  def walkTree(file: File): Iterable[File] = {
    val children = new Iterable[File] {
      def iterator = if (file.isDirectory) file.listFiles.iterator else Iterator.empty
    }
    Seq(file) ++: children.flatMap(walkTree(_))
  }

  def checkForTestModeUsage(directory: File) = {
    for (f <- walkTree(directory) if f.getName.endsWith(".scala")) {
      //println("File verified :" + f.getName())
      for (line <- Source.fromFile(f).getLines if (line.contains("testMode") && (!f.getName().equals("DBGlue.scala")))) {
        fail("Found testMode usage in " + f.getPath() + " \nShould never use testMode in production code as it is meant for integration tests only!!!!!");
      }
    }
  }

}