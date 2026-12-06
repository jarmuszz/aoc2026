package dev.fixpoint.aoc2026
package day01

import scala.io.Source

import cats.effect.{IO, IOApp}
import fs2.io.file.{Files, Path}

object Part2 extends IOApp.Simple {
  def run: IO[Unit] =
    Files[IO]
    Util
      .readLines("day01")
      .filter(_.nonEmpty)
      .evalMap(s => IO(s.toInt))
      .compile.fold(Map.empty[Int, Int]) { (acc, c) => acc.updatedWith(c)(x => Some(x.fold(1)(_ + 1))) }
      .map(_.toSeq.sortBy(_._2).take(3).map(_._1).reduce(_ * _))
      .flatMap(IO.println)
      .void
}
