package dev.fixpoint.aoc2026
package day05

import scala.io.Source

import cats.effect.{IO, IOApp}
import fs2.io.file.{Files, Path}
import fs2.Stream
import cats.instances.list
import cats.implicits.*
import scala.collection.mutable.StringBuilder
import cats.data.NonEmptyList
import cats.instances.order
import java.io.File
import scala.annotation.elidable

case class Microwave(num: Int):
  def nop = this 
  def lift(f: Int => Int) = Microwave(f(num))

  def append(d: Int) = Microwave((num * 10) + d)
  def mul(d: Int) = lift(_ * d)
  def div(d: Int) = lift(_ / d)
  def conv(from: Int, to: Int) = Microwave(num.toString.replace(from.toString, to.toString).toInt)
  def oct = Microwave(num.toOctalString.toInt)
  def bksp = Microwave(num / 10)


object Microwave:
  def empty = Microwave(0)
  def nop(m: Microwave): Microwave = m
  def guard(m: Microwave, f: Microwave => Microwave): Microwave =
    val fm = f(m)
    if fm.num > 9999 then m else fm

object MicrowaveParser:
  import cats.parse.{Parser as P, Parser0 as P0}
  import cats.parse.Numbers
  type T = P[(String, Microwave => Microwave)]

  val num: P[Int] = Numbers.digit.map(_.toInt - 48)
  val append: T = num.map(x => (s"[$x", _.append(x)))
  val mul: T = P.char('*') *> num.map(x => (s"[*$x]", _.mul(x)))
  val div: T = P.char('/') *> num.map(x => (s"[/$x]",_.div(x)))
  val conv: T = num ~ (P.string("->") *> num) map { (x, y) => (s"[$x->$y]",_.conv(x, y)) }
  val oct: T = P.string("oct").as(("[oct]", _.oct))
  val bksp: T = P.string("bksp").as(("[bksp]", _.bksp))

  val instruction: P[(String, Microwave => Microwave)] =
    P.char('[') *> P.oneOf((conv :: append :: mul :: div :: oct :: bksp :: Nil).map(_.backtrack)) <* P.char(']')

  def all: P0[List[(String, Microwave => Microwave)]] =
    instruction.repSep0(P.char(' '))

object Part1 extends IOApp.Simple:
  def run = for
    str <- Util.readAll("day05")
    nop = ("[nop]", Microwave.nop)
    nops = List(nop, nop, nop)
    fs <- MicrowaveParser.all.parse(str) match
      case Left(value) => IO.raiseError(Exception(s"Couldn't parse: $value"))
      case Right(value) => IO(nops ++ value._2)
    out = for
      m1 <- fs
      m2 <- fs
      m3 <- fs
      methods <- List(m1, m2, m3).permutations
      out = methods.foldLeft(Microwave.empty) { (acc, p) => p._2(acc) }
    yield out.num
    _ <- IO.println(out.toSet.reduce(_ + _))
  yield ()

object Part2 extends IOApp.Simple:
  def part2(input: List[(String, Microwave => Microwave)]): Int =
    val fs = input.map(_._2).toSet
    def go(visited: Set[Int], current: Set[Int]): Int =
      if current.isEmpty
      then visited.sum
      else
        val ns = for
          f <- fs
          n <- current
          out = f(Microwave(n)).num
          if out <= 9999
        yield out
        go(visited ++ ns, ns -- visited)
    go(Set.empty, Set(0))

  def run = for
    str <- Util.readAll("day05")
    fs <- MicrowaveParser.all.parse(str) match
      case Left(value) => IO.raiseError(Exception(s"Couldn't parse: $value"))
      case Right(value) => IO(value._2)
    out = part2(fs)
    _ <- IO.println(out)
  yield ()
