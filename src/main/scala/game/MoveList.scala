package org.lichess.compression.game

final class MoveList(scores: Array[Int], val size: Int, val checkers: Bitboard):
  def isEmpty: Boolean = size == 0

  def foreach(f: ScoredMove => Unit): Unit =
    var i = 0
    while i < size do
      f(ScoredMove.fromScore(scores(i)))
      i += 1

  // The only move matching the predicate, if there is exactly one.
  def findSingle(predicate: ScoredMove => Boolean): Option[ScoredMove] =
    var found   = 0
    var matches = 0
    var i       = 0
    while i < size do
      if predicate(ScoredMove.fromScore(scores(i))) then
        found = scores(i)
        matches += 1
      i += 1
    Option.when(matches == 1)(ScoredMove.fromScore(found))

  def rank(move: ScoredMove): Int =
    // The number of moves with a higher score, without branches.
    var rank = 0
    var i    = 0
    while i < size do
      rank += (move.score - scores(i)) >>> 31
      i += 1
    rank

  def selectRank(rank: Int): Option[ScoredMove] =
    if rank >= size then None
    else
      // Repeatedly find the next lower score.
      var limit = Int.MaxValue
      var n     = 0
      while n <= rank do
        var best = 0
        var i    = 0
        while i < size do
          val score = scores(i)
          // Scores are positive. Zero unless score < limit.
          best = Math.max(best, score & ((score - limit) >> 31))
          i += 1
        limit = best
        n += 1
      Some(ScoredMove.fromScore(limit))

object MoveList:
  val EMPTY: MoveList = MoveList(Array.empty, 0, Bitboard.EMPTY)
