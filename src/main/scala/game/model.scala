package org.lichess.compression.game

case class Piece(white: Boolean, role: Role)

enum Role(val index: Int, val symbol: String):
  case PAWN   extends Role(0, "")
  case KNIGHT extends Role(1, "N")
  case BISHOP extends Role(2, "B")
  case ROOK   extends Role(3, "R")
  case QUEEN  extends Role(4, "Q")
  case KING   extends Role(5, "K")

object Role:
  def fromSymbol(symbol: String): Option[Role] = values.find(_.symbol == symbol)
