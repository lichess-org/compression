package org.lichess.compression.game

enum San:
  case Normal(role: Role, from: Bitboard, to: Square, promotion: Option[Role])
  case Castling(kingSide: Boolean)

object San:
  def parse(san: String): Option[San] =
    var len = san.length
    while len > 0 && "+#!?".indexOf(san.charAt(len - 1)) >= 0 do len -= 1

    if len == 5 && san.startsWith("O-O-O") then Some(Castling(kingSide = false))
    else if len == 3 && san.startsWith("O-O") then Some(Castling(kingSide = true))
    else parseNormal(san, len)

  private def parseNormal(san: String, end: Int): Option[San] =
    // Parse from the end, because the target square is the only mandatory part.
    var len = end

    val hasPromotion = len >= 2 && san.charAt(len - 2) == '='
    val promotion    = if hasPromotion then charToRole(san.charAt(len - 1)) else None
    if hasPromotion then len -= 2

    if hasPromotion && promotion.isEmpty then None
    else if len < 2 || !isRank(san.charAt(len - 1)) || !isFile(san.charAt(len - 2)) then None
    else
      val to = Square(fileIndex(san.charAt(len - 2)), rankIndex(san.charAt(len - 1)))
      len -= 2

      if len > 0 && san.charAt(len - 1) == 'x' then len -= 1

      var from = Bitboard.ALL
      if len > 0 && isRank(san.charAt(len - 1)) then
        from &= Bitboard.RANKS(rankIndex(san.charAt(len - 1)))
        len -= 1
      if len > 0 && isFile(san.charAt(len - 1)) then
        from &= Bitboard.FILES(fileIndex(san.charAt(len - 1)))
        len -= 1

      len match
        case 0 => Some(Normal(Role.PAWN, from, to, promotion))
        case 1 => charToRole(san.charAt(0)).map(Normal(_, from, to, promotion))
        case _ => None

  private def isFile(c: Char): Boolean = 'a' <= c && c <= 'h'

  private def isRank(c: Char): Boolean = '1' <= c && c <= '8'

  private def fileIndex(file: Char): Int = file - 'a'

  private def rankIndex(rank: Char): Int = rank - '1'

  private def charToRole(c: Char): Option[Role] = c match
    case 'N' => Some(Role.KNIGHT)
    case 'B' => Some(Role.BISHOP)
    case 'R' => Some(Role.ROOK)
    case 'Q' => Some(Role.QUEEN)
    case 'K' => Some(Role.KING)
    case _   => None
