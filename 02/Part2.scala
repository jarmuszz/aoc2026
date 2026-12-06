package dev.fixpoint.aoc2026
package day02

import scala.io.Source

import cats.effect.{IO, IOApp}
import fs2.io.file.{Files, Path}
import cats.syntax.all.*
import scala.util.Try

object Part2 extends IOApp.Simple {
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
    //println(s"$current, $next, $x")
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

  def findSmallestDistanceFrom(from: Pos, xs: List[Pos]) = {
    xs.zipWithIndex.foldLeft(None : Option[(Int, Int)]) { (acc, current) => {
      acc match {
        case None => 
          val n = findNext(from, current._1)
          Some(current._2 -> n)
        case Some(best) =>
          val n = findNext(from, current._1)
          //println(s"distance from $from to ${current._1}: $n")
          if best._2 < n then Some(current._2 -> n)
          else Some(best)
        }
    }}
  }.get._1

  def pullOut(idx: Int, xs: List[Pos]): (Pos, List[Pos]) = {
    val (lhs, rhs) = xs.splitAt(idx)
    rhs match {
      case (head : Pos) +: tail => (head, lhs ++ tail)
      case _ => ???
    }
  }


  def sort(pivot: Pos, xs: List[Pos]): List[Pos] = {
    def go(lhs: List[Pos], current: Pos, rhs: List[Pos]): List[Pos] = 
      if (rhs.isEmpty) {
        lhs :+ current
      } else {
        val idx = findSmallestDistanceFrom(current, rhs)
        val (pulled : Pos, rest) = pullOut(idx, rhs)
        //println(s"$lhs, $pulled, $rest")
        //println(s"current head: $current, pulled out $pulled, at index $idx (${rhs(idx)})" )
        //println(s"pulled out $pulled")
        go(lhs :+ current, pulled, rest)
      }

    go(List.empty, pivot, xs)
  }

  def pivot(xs: List[Pos]): Option[(Pos, List[Pos])] = {
    idx.keys.toList.reverse.foldLeft(None : Option[Pos]) { (acc, pos) =>
      acc match {
        case acc: Some[?] => acc
        case None if xs contains pos => Some(pos)
        case None => None
      }
    }.flatMap{ pos =>
      pullOut(xs.indexOf(pos), xs) match {
        case (pulled : Pos, rest) => Some((pulled, rest))
        case _ => throw new Exception("wha")
      }
        
    }
  }

  def run: IO[Unit] = {
    //val interpret = parse >>> (_ map sort map pad) >=> run >>> IO.println
    val input = Util.readAll("day02part2").map(_.trim)
    //val process: String => Option[(Pos, List[Pos])] = parse(_).flatMap((xs: List[Pos]) => pivot(xs))
    input.map(parse(_).map(pad).flatMap(pivot).map(sort.tupled).map(run)).flatMap(IO.println)

    //input.map(parse(_).map(pivot(_)).map(sort(_))).flatMap(IO.println) >> input //>>= interpret
    
  }
}
