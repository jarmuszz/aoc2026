package dev.fixpoint.aoc2026
package day02

import scala.io.Source

import cats.effect.{IO, IOApp}
import fs2.io.file.{Files, Path}
import cats.syntax.all.*

object Part1 extends IOApp.Simple {
  type Pos = 'r' | 'o' | 'y' | 'g' | 'b' | 'v'

  object Pos {
    def fromChar(c: Char): Option[Pos] =
      c match {
        case c: Pos => Some(c)
        case _ => None
      }
  }
  
  val idx = Map[Pos, Int](
    'r' -> 1, 
    'o' -> 2, 
    'y' -> 3, 
    'g' -> 4, 
    'b' -> 5, 
    'v' -> 6, 
  )

  def findNext(current: Pos, next: Pos): Int = {
    val diff = idx(next) - idx(current)
    val x =
      if diff <= 0 then idx.size + diff
      else diff
    println(s"$current, $next, $x")
    x
  }

  def parse(in: String): Option[List[Pos]] = 
    in.foldLeft(Option(List.empty[Pos])) { (acc, c) =>
      for {
        unpacked <- acc
        pos <- Pos.fromChar(c) 
      } yield unpacked :+ pos
    }

  def run(xs: List[Pos]): Option[Int] = {
    @scala.annotation.tailrec
    def go(current: Pos, acc: Int, rest: List[Pos]): Int =
      rest match {
        case (hd: Pos) +: tl => go(hd, acc + findNext(current, hd), tl)
        case _ => acc
      }

    for {
      head <- xs.headOption
      tail = xs.tail
    } yield go(head, 0, tail)
  }

  val startPos: Pos = 'r'
  def pad(xs: List[Pos]): List[Pos] = xs.prepended(startPos)

  def run: IO[Unit] = {
    val interpret = parse >>> (_ map pad) >=> run >>> IO.println
    val input = Util.readAll("day02part2").map(_.trim)

    input >>= interpret
  }
}
