package org.lichess.compression.game

enum San:
  case Normal(role: Role, from: Bitboard, to: Int, promotion: Option[Role])
  case Castling(kingSide: Boolean)

object San:
  private val SAN_RE =
    "([NBKRQ])?([a-h])?([1-8])?x?([a-h])([1-8])(?:=([NBRQK]))?[\\+#]?".r.unanchored

  def parse(san: String): Option[San] =
    if san.startsWith("O-O-O") then Some(Castling(kingSide = false))
    else if san.startsWith("O-O") then Some(Castling(kingSide = true))
    else
      san match
        case SAN_RE(role, fromFile, fromRank, toFile, toRank, promotion) =>
          Some(
            Normal(
              Option(role).flatMap(Role.fromSymbol).getOrElse(Role.PAWN),
              Option(fromFile).fold(Bitboard.ALL)(file => Bitboard.FILES(fileIndex(file))) &
                Option(fromRank).fold(Bitboard.ALL)(rank => Bitboard.RANKS(rankIndex(rank))),
              Square.square(fileIndex(toFile), rankIndex(toRank)),
              Option(promotion).flatMap(Role.fromSymbol)
            )
          )
        case _ => None

  private def fileIndex(file: String): Int = file.charAt(0) - 'a'

  private def rankIndex(rank: String): Int = rank.charAt(0) - '1'
