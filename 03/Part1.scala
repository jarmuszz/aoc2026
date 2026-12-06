package dev.fixpoint.aoc2026
package day03

import scala.io.Source

import cats.effect.{IO, IOApp}
import fs2.io.file.{Files, Path}
import fs2.Stream
import cats.instances.list
import cats.implicits.*

def right(source: Int, distance: Int) = source + distance
def down(source: Int, width: Int, distance: Int) = source + (distance * width)
def diag(source: Int, width: Int, distance: Int) = source + (distance * width) + distance

def check(lst: List[Char], source: Int, len: Int, width: Int, distance: Int): Boolean =
  (for
    r <- lst lift right(source, distance) if r == '#'
    d <- lst lift down(source, width, distance)  if d == '#'
    d2 <- lst lift diag(source, width, distance) if d2 == '#'
  yield ()).isDefined

def checkAll(lst: List[Char], source: Int, width: Int, height: Int): Int =
  val x = width - (source % width) 
  val y = height - (source / width)
  val min = Math.min(x, y)
  Range(1, min).foldLeft(0): (acc, d) =>
    if check(lst, source, min, width, d) then acc + 1
    else acc

object Part1 extends IOApp.Simple:
  def run: IO[Unit] = 
    val lines = Util.readLines("day03part1")
    val width = lines.head.compile.onlyOrError.map(_.length)
    val height = lines.compile.count
    val chars = lines.compile.string.map(_.toList)

    for
      lst <- chars
      w <- width
      h <- height
      res = lst.zipWithIndex.foldLeft(0):
        case (acc, ('#', idx)) => acc + checkAll(lst, idx, w, h.toInt)
        case (acc, _)          => acc
      _ <- IO.println(res)
    yield ()
