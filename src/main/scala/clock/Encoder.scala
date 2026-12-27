package org.lichess.compression.clock

import java.util.Arrays
import org.lichess.compression.{ BitOps, CompressionError }

object Encoder:

  def encode(centis: Array[Int], startTime: Int): Array[Byte] =
    if centis.length == 0 then new Array(0)
    else

      val encoded        = Arrays.copyOf(centis, centis.length)
      val truncatedStart = LowBitTruncator.truncate(startTime)

      LowBitTruncator.truncate(encoded)
      LinearEstimator.encode(encoded, truncatedStart)
      EndTimeEstimator.encode(encoded, truncatedStart)

      val writer = BitOps.Writer()
      BitOps.writeUnsigned(encoded.length - 1, writer)
      BitOps.writeSigned(encoded, writer)
      LowBitTruncator.writeDigits(centis, writer)

      writer.toArray()

  def decode(bytes: Array[Byte], startTime: Int): Either[CompressionError, Array[Int]] =
    if bytes.length == 0 then Right(new Array(0))
    else

      val reader         = BitOps.Reader(bytes)
      val truncatedStart = LowBitTruncator.truncate(startTime)

      val numMoves = BitOps.readUnsigned(reader) + 1
      // Each move takes at least one bit. Check before allocating.
      if numMoves <= 0 || numMoves > 8L * bytes.length then
        Left(CompressionError(s"invalid number of clock times for ${bytes.length} bytes: $numMoves"))
      else
        val decoded = BitOps.readSigned(reader, numMoves)

        EndTimeEstimator.decode(decoded, truncatedStart)
        LinearEstimator.decode(decoded, truncatedStart)
        LowBitTruncator.decode(decoded, reader)

        if reader.hasOverrun then Left(CompressionError("unexpected end of clock times"))
        else Right(decoded)
