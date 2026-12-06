package dev.fixpoint.aoc2026
package day04

import scala.io.Source

import cats.effect.{IO, IOApp}
import fs2.io.file.{Files, Path}
import fs2.Stream
import cats.instances.list
import cats.implicits.*
import scala.collection.mutable.StringBuilder

val free = '?'

def sum(s1: List[Char], s2: List[Char]): Option[List[Char]] =
  s1.zipAll(s2, free, free).foldLeft(Option(List.empty[Char])):
    case (Some(lb), (`free`, c))  => Some(lb :+ c)
    case (Some(lb), (c, `free`))  => Some(lb :+ c)
    case (Some(lb), (c1, c2)) if c1 == c2 => Some(lb :+ c1)
    case _ => None

def findPattern(code: String, length: Int): Option[Int] = 
  def go(acc: List[Char]): List[List[Char]] => Option[List[Char]] =
    case head :: next => sum(acc, head) >>= (go(_)(next))
    case Nil => Some(acc)
  go(List.empty)(code.toList.grouped(length).toList).map(_.size)

def fill1(code: String) = Range(1, code.length)
    .foldLeft(None) { (acc, i) => acc.orElse(findPattern(code, i)) }
    .getOrElse(code.length)

object Part1 extends IOApp.Simple:
  def run: IO[Unit] = 
    Util.readLines("day04part1").map(fill1).compile.foldMonoid >>= IO.println

object Part2 extends IOApp.Simple:
  def run: IO[Unit] = 
    Util.readLines("day04part2").map(fill1).compile.foldMonoid >>= IO.println
