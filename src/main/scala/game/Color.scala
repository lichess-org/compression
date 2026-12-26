package org.lichess.compression.game

opaque type Color = Boolean

object Color:
  val WHITE: Color = true
  val BLACK: Color = false

  def fromWhite(white: Boolean): Color = white

  extension (color: Color)
    def isWhite: Boolean = color

    inline def fold[A](inline white: A, inline black: A): A =
      if color.isWhite then white else black

    def unary_! : Color = !color.isWhite

    def backRank: Int = color.fold(0, 7)
