package org.lichess.compression.game

opaque type Square = Int

object Square:
  val A1: Square = 0
  val C1: Square = 2
  val D1: Square = 3
  val F1: Square = 5
  val G1: Square = 6
  val H1: Square = 7
  val A8: Square = 56
  val H8: Square = 63

  val ALL: IndexedSeq[Square] = 0 until 64

  def apply(value: Int): Square = value

  def apply(file: Int, rank: Int): Square = file ^ (rank << 3)

  extension (square: Square)
    def value: Int = square

    def file: Int = square & 7

    def rank: Int = square >>> 3

    def fileChar: Char = ('a' + square.file).toChar

    def rankChar: Char = ('1' + square.rank).toChar

    def <(other: Square): Boolean = square < other

    def offset(delta: Int): Square = square + delta

    def forward(color: Color): Square = square + color.fold(8, -8)

    def mirror: Square = square ^ 0x38

    def withRankOf(other: Square): Square = Square(square.file, other.rank)

    def distance(other: Square): Int =
      Math.max(Math.abs(square.file - other.file), Math.abs(square.rank - other.rank))
