import Types.{Bit, Digit, Even, Odd, NoParity, One, Parity, Pixel, Str, Zero}
import scala.collection.immutable

object Decoder {
  // TODO 1.1
  def toBit(s: Char): Bit = {
    if (s == '0') Zero
    else One
  }
  def toBit(s: Int): Bit = {
    if (s == 0) Zero
    else One
  }

  // TODO 1.2
  def complement(c: Bit): Bit = {
    if (c == Zero) One
    else Zero
  }

  // TODO 1.3
  val LStrings: List[String] = List("0001101", "0011001", "0010011", "0111101", "0100011",
    "0110001", "0101111", "0111011", "0110111", "0001011")
  val leftOddList: List[List[Bit]] = {
    LStrings.map(_.map(toBit).toList)
  } // codificări L
  val rightList: List[List[Bit]] = {
    LStrings.map(_.map(toBit).map(complement).toList)
  } // codificări R
  val leftEvenList: List[List[Bit]] = {
    LStrings.map(_.map(toBit).map(complement).reverse.toList)
  }// codificări  G
  
  // TODO 1.4
  def group[A](l: List[A]): List[List[A]] = {
    l.foldLeft(List[List[A]]()) {
      case (Nil, x) => List(List(x))
      case (acc, x) =>
        if (acc.last.head == x) {
          acc.init :+ (acc.last :+ x)
        } else {
          acc :+ List(x)
        }
    }
  }
  
  // TODO 1.5
  def runLength[A](l: List[A]): List[(Int, A)] = {
    group(l).map(group => (group.size, group.head))
  }
  
  case class RatioInt(n: Int, d: Int) extends Ordered[RatioInt] {
    require(d != 0, "Denominator cannot be zero")
    private val gcd = BigInt(n).gcd(BigInt(d)).toInt
    val a = n / gcd // numărător
    val b = d / gcd // numitor

    override def toString: String = s"$a/$b"

    override def equals(obj: Any): Boolean = obj match {
      case that: RatioInt => this.a.abs == that.a.abs &&
        this.b.abs == that.b.abs &&
        this.a.sign * this.b.sign == that.a.sign * that.b.sign
      case _ => false
    }

    // TODO 2.1
    def -(other: RatioInt): RatioInt = {
      if this.b.abs == other.b.abs then
        RatioInt(this.a - other.a, this.b)
      else
        RatioInt(this.a * other.b - other.a * this.b, this.b * other.b)
    }
    def +(other: RatioInt): RatioInt = {
      if this.b.abs == other.b.abs then
        RatioInt(this.a + other.a, this.b)
      else
        RatioInt(this.a * other.b + other.a * this.b, this.b * other.b)
    }
    def *(other: RatioInt): RatioInt = {
      RatioInt(this.a * other.a, this.b * other.b)
    }
    def /(other: RatioInt): RatioInt = {
      if other.a == 0 then
        throw new ArithmeticException("Division by zero")
      else
        RatioInt(this.a * other.b, this.b * other.a)
    }

    // TODO 2.2
    def compare(other: RatioInt): Int = {
      if this.a * other.b == this.b * other.a then
        0
      else if this.a * other.b > this.b * other.a then
        1
      else
        -1
    }
  }
  
  // TODO 3.1
  def scaleToOne[A](l: List[(Int, A)]): List[(RatioInt, A)] = {
    val total = l.map(_._1).sum
    l.map((x, y) => (RatioInt(x, total), y))
  }

  // TODO 3.2
  def scaledRunLength(l: List[(Int, Bit)]): (Bit, List[RatioInt]) = {
    val total = l.map(_._1).sum
    val ratios = l.map {
      case (count, bit) => RatioInt(count, total)
    }
    val firstBit = l.head._2

    (firstBit, ratios)
  }
  
  // TODO 3.3
  def toParities(s: Str): List[Parity] = {
    s.map {
      case 'G' => Even
      case 'L' => Odd
    }
  }
  
  // TODO 3.4
  val PStrings: List[String] = List("LLLLLL", "LLGLGG", "LLGGLG", "LLGGGL", "LGLLGG",
    "LGGLLG", "LGGGLL", "LGLGLG", "LGLGGL", "LGGLGL")
  val leftParityList: List[List[Parity]] = {
    PStrings.map(_.toList).map(toParities)
  }

  // TODO 3.5
  type SRL = (Bit, List[RatioInt])
  val leftOddSRL:  List[SRL] = {
    leftOddList.map(bits => scaledRunLength(runLength(bits)))
  }
  val leftEvenSRL:  List[SRL] = {
    leftEvenList.map(bits => scaledRunLength(runLength(bits)))
  }
  val rightSRL:  List[SRL] = {
    rightList.map(bits => scaledRunLength(runLength(bits)))
  }

  // TODO 4.1
  def distance(l1: SRL, l2: SRL): RatioInt = {
    val bit1 = l1._1
    val bit2 = l2._1

    if (bit1 != bit2) {
      RatioInt(100, 1)
    } else {
      val diffs = l1._2.zip(l2._2).map {
        case (x, y) =>
            val diff = x - y
            RatioInt(diff.a.abs, diff.b.abs)
      }
      diffs.foldLeft(RatioInt(0, 1))(_ + _)
    }
  }
  
  // TODO 4.2
  def bestMatch(SRL_Codes: List[SRL], digitCode: SRL): (RatioInt, Digit) = {
    SRL_Codes.zipWithIndex.map {
      case (code, i) =>
        val dist = distance(code, digitCode)
        (dist, i)
    }.min
  }
  
  // TODO 4.3
  def bestLeft(digitCode: SRL): (Parity, Digit) = {
    val dist1 = bestMatch(leftOddSRL, digitCode)._1
    val dist2 = bestMatch(leftEvenSRL, digitCode)._1

    if (dist1 < dist2)
      (Odd, bestMatch(leftOddSRL, digitCode)._2)
    else
      (Even, bestMatch(leftEvenSRL, digitCode)._2)
  }
  
  // TODO 4.4
  def bestRight(digitCode: SRL): (Parity, Digit) = {
    (NoParity, bestMatch(rightSRL, digitCode)._2)
  }

  def chunkWith[A](f: List[A] => (List[A], List[A]))(l: List[A]): List[List[A]] = {
    l match {
      case Nil => Nil
      case _ =>
        val (h, t) = f(l)
        h :: chunkWith(f)(t)
    }
  }
  
  def chunksOf[A](n: Int)(l: List[A]): List[List[A]] =
    chunkWith((l: List[A]) => l.splitAt(n))(l)

  // TODO 4.5
  def findLast12Digits(rle: List[(Int, Bit)]): List[(Parity, Digit)] = {
    val leftDigitRuns  = rle.drop(3).take(24)
    val rightDigitRuns = rle.drop(3 + 24 + 5).take(24)
    val leftDigits  = chunksOf(4)(leftDigitRuns).map(chunk => bestLeft(scaledRunLength(chunk)))
    val rightDigits = chunksOf(4)(rightDigitRuns).map(chunk => bestRight(scaledRunLength(chunk)))
    leftDigits ++ rightDigits
  }

  // TODO 4.6
  def firstDigit(l: List[(Parity, Digit)]): Option[Digit] = {
    val leftParities = l.take(6).map(_._1)
    leftParityList.indexOf(leftParities) match {
      case -1 => None
      case i  => Some(i)
    }
  }

  // TODO 4.7
  def checkDigit(l: List[Digit]): Digit = {
    val sum = l.zipWithIndex.map {
      case (d, i) => if (i % 2 == 0) d else d * 3
    }.sum
    (10 - (sum % 10)) % 10
  }
  
  // TODO 4.8
  def verifyCode(code: List[(Parity, Digit)]): Option[String] = {
    val digits = code.map(_._2)
    if (checkDigit(digits.dropRight(1)) == digits.last)
      Some(digits.mkString)
    else
      None
  }
  
  // TODO 4.9
  def solve(rle: List[(Int, Bit)]): Option[String] = {
    val last12 = findLast12Digits(rle)
    firstDigit(last12) match {
      case None    => None
      case Some(d) => verifyCode((NoParity, d) :: last12)
    }
  }
  
  def checkRow(row: List[Pixel]): List[List[(Int, Bit)]] = {
    val rle = runLength(row);

    def condition(sl: List[(Int, Pixel)]): Boolean = {
      if (sl.isEmpty) false
      else if (sl.size < 59) false
      else sl.head._2 == 1 &&
        sl.head._1 == sl.drop(2).head._1 &&
        sl.drop(56).head._1 == sl.drop(58).head._1
    }

    rle.sliding(59, 1)
      .filter(condition)
      .toList
      .map(_.map(pair => (pair._1, toBit(pair._2))))
  }
}


