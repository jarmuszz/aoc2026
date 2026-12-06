package dev.fixpoint.aoc2026
package day03

import scala.io.Source

import cats.effect.{IO, IOApp}
import fs2.io.file.{Files, Path}
import fs2.Stream
import cats.instances.list
import cats.implicits.*

case class Pos(x: Int, y: Int):
  def +(vec: Vec) = Pos(x + vec.x, y + vec.y)
  def toSubforestVec = Vec(x + 1, y)

case class Vec(x: Int, y: Int):
  def rotated: Vec = Vec(-y, x)

object Vec:
  def between(p1: Pos, p2: Pos): Vec = Vec(p2.x - p1.x, p2.y - p1.y)

class Forest(private val inner: List[List[Char]]):
  val height = inner.size
  val width = inner.head.size
  def at(pos: Pos): Option[Char] = inner.get(pos.y).flatMap(_.get(pos.x))
  def mapTrees[B](f: Pos => B): List[B] = 
    for
      (line, y) <- inner.zipWithIndex
      (char, x) <- line.zipWithIndex
      if char == '#'
    yield f(Pos(x, y))

  def isTree(pos: Pos): Option[Boolean] =
    for
      line <- inner get pos.y
      char <- line get pos.x
    yield char == '#'

  def searchCorner(origin: Pos): Int = 
    val startX = origin.x + 1
    val startY = origin.y
    val subforest = new Forest(inner.drop(startY).map(_.drop(startX)))
    subforest.mapTrees: pos =>
      val d = origin.toSubforestVec
      val posTranslated = pos + d
      val vec = Vec.between(origin, posTranslated)
      val rot = vec.rotated
      if isTree(origin + rot).getOrElse(false) && isTree(posTranslated + rot).getOrElse(false)
      then 1 else 0
    .foldLeft(0)(_ + _)


object Forest:
  def apply: IO[Forest] =
    Util.readLines("day03part2").map(_.toList).compile.toList.map(new Forest(_))

object Part2 extends IOApp.Simple:
  override def run: IO[Unit] =
    for
      forest <- Forest.apply
      out = forest.mapTrees(forest.searchCorner).foldLeft(0)(_ + _)
      _ <- IO.println(out)
    yield ()
