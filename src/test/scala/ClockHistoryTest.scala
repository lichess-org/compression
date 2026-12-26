package org.lichess.compression.clock

import org.lichess.compression.BitOps
import org.specs2.mutable.*

case class Centis(centis: Int) extends AnyVal:
  def *(f: Int) = Centis(centis * f)
  def -(c: Int) = Centis(centis - c)
case class ByteArray(value: Array[Byte]) extends AnyVal:
  def isEmpty = value.isEmpty

object clockHistory:

  def writeSide(start: Centis, times: Vector[Centis], flagged: Boolean) =
    val timesToWrite = if flagged then times.dropRight(1) else times
    ByteArray(Encoder.encode(timesToWrite.iterator.map(_.centis).to(Array), start.centis))

  def readSide(start: Centis, ba: ByteArray, flagged: Boolean) =
    val decoded: Vector[Centis] =
      Encoder
        .decode(ba.value, start.centis)
        .fold(error => sys.error(error.message), _.iterator.map(Centis.apply).to(Vector))
    if flagged then decoded :+ Centis(0) else decoded

class BinaryClockHistoryTest extends Specification:

  val hour = Centis(60 * 60 * 100)
  val day  = hour * 24

  def beLike(comp: Vector[Centis]) = (acts: Vector[Centis]) =>
    acts.size must_== comp.size
    (comp.zip(acts)).forall { case (c, a) =>
      a.centis must beCloseTo(c.centis +/- 4)
    }

  "binary clock history" should:

    "handle empty vectors" in:
      clockHistory.writeSide(Centis(720000), Vector.empty, false).isEmpty must beTrue

    "handle singleton vectors" in:
      val times    = Vector(Centis(1234))
      val bytes    = clockHistory.writeSide(Centis(12345), times, false)
      val restored = clockHistory.readSide(Centis(12345), bytes, false)

      restored must beLike(times)

    "restorable" in:
      val times = Vector(
        0, 3, 6, 9, 12, 15, 18, 21, 24, 27, 30, 33, 36, 39, 42, 45, 48, 51, 54, 57, 60, 63, 66, 69, 72, 75,
        78, 81, 84, 87, 90, 93, 96, 99, 102, 105, 108, 199, 333, 567, 666, 2000, 30
      ).map(t => Centis(21000 - 10 * t))
      val bytes    = clockHistory.writeSide(hour * 2, times, false)
      val restored = clockHistory.readSide(hour * 2, bytes, false)
      restored must beLike(times)

    "restore correspondence" in:
      val times    = Vector(118, 204, 80, 191, 75, 230, 48, 258).map(t => day * 2 - t)
      val bytes    = clockHistory.writeSide(day * 2, times, false)
      val restored = clockHistory.readSide(day * 2, bytes, false)
      restored must beLike(times)

    "not drift" in:
      val times    = Vector(5009, 4321, 2999, 321, 3044, 21, 2055, 77).map(Centis.apply)
      var restored = Vector.empty[Centis]
      val start    = Centis(6000)
      for end <- times do
        val binary = clockHistory.writeSide(start, restored :+ end, false)
        restored = clockHistory.readSide(start, binary, false)
      restored must beLike(times)

    "decode errors" in:
      def decodeError(bytes: Array[Byte]): Option[String] =
        Encoder.decode(bytes, 6000).left.toOption.map(_.message)

      def encodedLength(length: Int): Array[Byte] =
        val writer = BitOps.Writer()
        BitOps.writeUnsigned(length, writer)
        writer.toArray()

      decodeError(Array.empty) must_== None
      decodeError(encodedLength(1 << 30)) must_==
        Some("invalid number of clock times for 6 bytes: 1073741825")
      decodeError(encodedLength(Int.MaxValue)) must_==
        Some("invalid number of clock times for 6 bytes: -2147483648")

      val bytes = Encoder.encode(Array(5009, 4321, 2999, 321, 3044, 21, 2055, 77), 6000)
      decodeError(bytes) must_== None
      (1 until bytes.length).map(n => decodeError(bytes.take(n))).toSet must_==
        Set(Some("unexpected end of clock times"))
