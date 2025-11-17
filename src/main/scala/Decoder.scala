import Types.{Bit, Digit, Even, Odd, NoParity, One, Parity, Pixel, Str, Zero}
import scala.collection.immutable

object Decoder {
  // TODO 1.1
  def toBit(s: Char): Bit = {
    s match
      case '0' => Zero
      case '1' => One
  }
  def toBit(s: Int): Bit = {
    s match
      case 0 => Zero
      case 1 => One
  }

  // TODO 1.2
  def complement(c: Bit): Bit = {
    c match
      case Zero => One
      case One =>  Zero
  }

  // TODO 1.3
  val LStrings: List[String] = List("0001101", "0011001", "0010011", "0111101", "0100011",
    "0110001", "0101111", "0111011", "0110111", "0001011")
  val leftOddList: List[List[Bit]] = LStrings.map((str :String) => str.map(c => toBit(c)).toList) // codificări L
  val rightList: List[List[Bit]] = LStrings.map((str :String) => str.map(c => complement(toBit(c))).toList) // codificări R
  val leftEvenList: List[List[Bit]] = rightList.map(list =>  list.reverse)// codificări  G

  // TODO 1.4
  def group[A](l: List[A]): List[List[A]] = {
    l.foldRight(Nil :List[List[A]])((el, acc) => {
      acc match
        case Nil => List(el) :: Nil
        case x::xs => {
          if(x.head == el) (el :: x)::xs
          else List(el) :: x :: xs
        }
    })
  }

  // TODO 1.5
  def runLength[A](l: List[A]): List[(Int, A)] = {
    group(l).map(list => (list.length, list.head))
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
      RatioInt(this.a * other.b - this.b * other.a, this.b * other.b)
    }
    def +(other: RatioInt): RatioInt = RatioInt(this.a * other.b + this.b * other.a, this.b * other.b)
    def *(other: RatioInt): RatioInt =  RatioInt(this.a * other.a, this.b * other.b)
    def /(other: RatioInt): RatioInt = RatioInt(this.a * other.b, this.b * other.a)

    // TODO 2.2
    def compare(other: RatioInt): Int = {
      if(other.a == 0){
        if(this.a > 0) 1
        else if (this.a < 0) - 1;
        else 0;
      }
      else this.-(other).compare(RatioInt(0, 1));
    }
  }

  // TODO 3.1
  def scaleToOne[A](l: List[(Int, A)]): List[(RatioInt, A)] = {
    val s: Int = l.foldRight(0)((el, acc) => {
      el match
        case (nr, ch) => acc + nr
    })
    l.map((nr, ch) => (RatioInt(nr, s), ch))
  }

  // TODO 3.2
  def scaledRunLength(l: List[(Int, Bit)]): (Bit, List[RatioInt]) = {
    val ln = scaleToOne(l);
    val example : Bit = l.head._2;
    val list :List[RatioInt] = ln.map((r, b) => r)
    (example, list)
  }

  // TODO 3.3
  def toParities(s: Str): List[Parity] = {
    s.map(c => {
      if(c == 'L')
        Odd
      else if(c == 'G')
        Even
      else NoParity
    })
  }

  // TODO 3.4
  val PStrings: List[String] = List("LLLLLL", "LLGLGG", "LLGGLG", "LLGGGL", "LGLLGG",
    "LGGLLG", "LGGGLL", "LGLGLG", "LGLGGL", "LGGLGL")
  val leftParityList: List[List[Parity]] = PStrings.map(string => string.foldRight(Nil:List[Char])((el, acc) => {
    el :: acc
  })).map(str =>  toParities(str));

  // TODO 3.5
  type SRL = (Bit, List[RatioInt])
  val leftOddSRL:  List[SRL] = leftOddList.map(list => scaledRunLength(runLength(list)))
  val leftEvenSRL:  List[SRL] = leftEvenList.map(list =>  scaledRunLength(runLength(list)))
  val rightSRL:  List[SRL] = rightList.map(list =>  scaledRunLength(runLength(list)))

  // TODO 4.1
  def distance(l1: SRL, l2: SRL): RatioInt = {
    val (bit1, list1) = l1;
    val (bit2, list2) = l2;
    val list = list1.zip(list2);
    val sum = list.map(l =>
      l match
        case (n1, n2) => {
          if (n1.compare(n2) >= 0) n1 - n2
          else n2 - n1
        }
    ).foldRight(RatioInt(0, 1))((el, acc) => acc + el)
    if(bit1 != bit2)
      RatioInt(100, 1)
    else sum
  }

  // TODO 4.2
  def bestMatch(SRL_Codes: List[SRL], digitCode: SRL): (RatioInt, Digit) = {
    val list: List[Digit] = List(0, 1, 2, 3, 4, 5, 6, 7, 8, 9);
    val aux = SRL_Codes.map(distance(_, digitCode));
    aux.zip(list).minBy(_._1)
  }

  // TODO 4.3
  def bestLeft(digitCode: SRL): (Parity, Digit) = {
    val (rOdd, dOdd) = bestMatch(leftOddSRL, digitCode);
    val (rEven, dEven) = bestMatch(leftEvenSRL, digitCode);
    if(rOdd.compare(rEven) < 0)
      (Odd, dOdd)
    else (Even, dEven)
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
  def findLast12Digits(rle:  List[(Int, Bit)]): List[(Parity, Digit)] = {
    val left = chunksOf(4)(rle.drop(3).take(24));
    val right = chunksOf(4)(rle.drop(32).take(24));
    left.map(list => bestLeft(scaledRunLength(list))):::right.map(list => bestRight(scaledRunLength(list)))
  }

  // TODO 4.6
  def firstDigit(l: List[(Parity, Digit)]): Option[Digit] = {
    val parity = l.map(_._1).take(6)
    val left = leftParityList.zipWithIndex
    val sol :Digit = left.foldLeft(1)((acc, list)=> {
      if(list._1 == parity) list._2
      else acc
    })
    Some(sol)
  }
  // TODO 4.7
  def checkDigit(l: List[Digit]): Digit = {
    val list = l.zip(List(1, 3, 1, 3, 1, 3, 1, 3, 1, 3, 1, 3, 1, 3))
    (10 - list.foldRight(0)((el, acc) => {acc + el._1 * el._2}) %10 )%10

  }

  // TODO 4.8
  def verifyCode(code: List[(Parity, Digit)]): Option[String] = {
    val x = firstDigit(code.drop(1)).get
    val y = checkDigit(code.take(12).map(_._2))
    if (code.head._2 == x && (code.drop(12).head._2 == y))
      Some(code.map(_._2).mkString)
    else None
  }

  // TODO 4.9
  def solve(rle:  List[(Int, Bit)]): Option[String] = {
    verifyCode((NoParity, firstDigit(findLast12Digits(rle)).get)::findLast12Digits(rle))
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


