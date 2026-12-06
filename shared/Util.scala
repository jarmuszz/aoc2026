package dev.fixpoint.aoc2026

import scala.io.Source
import cats.effect.*
import fs2.Stream

object Util:
  def readAll(path: String) =
    IO(Source.fromResource(path).getLines().foldLeft("")(_ ++ _))
  def readLines(path: String) =
    Stream.evalSeq(IO(Source.fromResource(path).getLines().toSeq))
