package mxgen

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Product step of gemmini's Spike MX model, ported from gemmini software/libgemmini/spike/mx_fp_math.h
  * (libgemmini 0b6b8300, pinned by gemmini master 27e74cd9). The Spike tile loop (gemmini.cc:2061) computes
  *   p   = mx_product_quantize_trunc(a * b, prod_e, prod_m)
  *   out = fp_add_exact(fp_quantize_rne(c, ae, am), fp_quantize_rne(p, ae, am), ae, am)
  * with prod = e4m3 on every mesh row and acc = e8m7 (BF16) on row 15, e4m4 on rows 0-7
  * (params/mx_d16_fp4_e3m2_e4m3_asym_vpu.yaml:9-13). Only c = 0 is modelled here. */
object SpikeMxRef {
  private def pow2(e: Int): Double = java.lang.Math.scalb(1.0, e)

  /** fp8_e4m3_decode: OCP E4M3, only S.1111.111 is NaN (0x78-0x7E are finite, up to 448). */
  def e4m3(code: Int): Double = {
    if ((code & 0x7F) == 0x7F) return Double.NaN
    val s = (code >> 7) & 1; val e = (code >> 3) & 0xF; val m = code & 0x7
    val v = if (e == 0) (m / 8.0) * pow2(1 - 7) else (1.0 + m / 8.0) * pow2(e - 7)
    if (s == 1) -v else v
  }

  /** fp6_e3m2_decode (bias 3, no specials). */
  def e3m2(code: Int): Double = {
    val s = (code >> 5) & 1; val e = (code >> 2) & 0x7; val m = code & 0x3
    val v = if (e == 0) m * 0.0625 else (1.0 + m * 0.25) * pow2(e - 3)
    if (s == 1) -v else v
  }

  /** fp8_e5m2_decode (bias 15, exponent 31 is inf/NaN). */
  def e5m2(code: Int): Double = {
    val s = (code >> 7) & 1; val e = (code >> 2) & 0x1F; val m = code & 0x3
    val v = if (e == 0x1F) (if (m != 0) Double.NaN else Double.PositiveInfinity)
            else if (e == 0) m * pow2(-16) else (1.0 + m * 0.25) * pow2(e - 15)
    if (s == 1) -v else v
  }

  /** mx_product_saturate(x, 4, 3): E4M3 product format, so emax = 8 and max_normal = 1.75 * 2^8 = 448.
    * Only |x| > 448 is clamped (to +-448); signed zero becomes +0. */
  def saturateE4M3(x: Double): Double = {
    if (x == 0.0) 0.0
    else if (math.abs(x) > 448.0) math.signum(x) * 448.0
    else x
  }

  /** mx_product_quantize_trunc(x, 4, 3): truncate to 3 fraction bits, flush |x| < 2^-16, then saturate. */
  def productE4M3(x: Double): Double = {
    if (x == 0.0 || x.isNaN || x.isInfinite) return saturateE4M3(x)
    val e = java.lang.Math.getExponent(x)  // floor(log2 |x|); x is a normal double here
    if (e < -16) return 0.0
    val frac  = math.abs(x) / pow2(e) - 1.0
    val fracQ = math.floor(frac * 8.0) / 8.0
    saturateE4M3(math.signum(x) * (1.0 + fracQ) * pow2(e))
  }

  /** BF16 bits of fp_quantize_rne(p, 8, 7) for c = 0. A truncated E4M3 product has at most 4 significant
    * bits and lies in [2^-16, 448], so the conversion is exact. */
  def row15Bits(p: Double): Int = {
    require(!p.isNaN && math.abs(p) <= 448.0)
    if (p == 0.0) 0 else java.lang.Float.floatToIntBits(p.toFloat) >>> 16
  }

  /** fp_quantize_rne(p, 4, 4) for c = 0, as BF16 bits: emax = 7, so |p| >= 256 is +-inf. Restricted to the
    * range where e4m4 holds the product exactly or overflows (no subnormal rounding). */
  def row0Bits(p: Double): Int = {
    require(!p.isNaN && (p == 0.0 || math.abs(p) >= pow2(-6)), s"row0Bits: $p is outside the modelled range")
    if (p == 0.0) 0
    else if (math.abs(p) >= 256.0) (if (p > 0) 0x7F80 else 0xFF80)
    else java.lang.Float.floatToIntBits(p.toFloat) >>> 16
  }
}

/** Shared driver: MxFpMul's default add chain at the configuration gemmini builds. gemmini's mac_mx
  * (Arithmetic.scala:605-616) copies MxConfig.mxGemmini with productFormat (4,4) on every mesh row and
  * accFormat (8,8) on row 15 (BF16) or (4,5) on rows 0-7 (ConfigsMx.scala:17-23), useMxPEAddRecFN = false.
  * c = 0 throughout, so the output is the product rounded into the accumulator format. */
abstract class MxProductRangeBase extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  import SpikeMxRef._

  val Row15 = MxFormat(8, 8)  // BF16 accumulator row
  val Row0  = MxFormat(4, 5)  // E4 accumulator row

  def gemminiCfg(acc: MxFormat): MxConfig = MxConfig.mxGemmini.copy(productFormat = MxFormat(4, 4), accFormat = acc)

  def finiteE4M3: Seq[Int] = (0 until 256).filter(c => !e4m3(c).isNaN)
  def allE3M2: Seq[Int] = 0 until 64

  def bf(bits: Int): Float = java.lang.Float.intBitsToFloat(bits << 16)

  /** One vector: per-lane operand pair (a, w) values; lanes not listed must read +0. */
  case class Vec4(a0: Int, a1: Int, w0: Int, w1: Int, label: String)

  /** Drive every vector, compare `lanes` output lanes against `expect`, and fail with a summary. */
  def check(cfg: MxConfig, typeExp: Int, typeSig: Int, laneMask: Int,
            vectors: Seq[Vec4], expect: Vec4 => Seq[Int]): Unit = {
    test(new MxFpMulHarnessBf16Out_NewIO(cfg, lut = false, latency = 0)) { h =>
      val aW = h.io.in_activation.getWidth; val wW = h.io.in_weights.getWidth
      val elemMask = (1 << (if (typeSig >= 4) aW else aW / 2)) - 1
      h.io.enable.poke(true.B)
      h.io.c_raw.poke(0.U(16.W))
      h.io.type_a.exp.poke(typeExp.U); h.io.type_a.sig.poke(typeSig.U)
      h.io.type_w.exp.poke(typeExp.U); h.io.type_w.sig.poke(typeSig.U)
      val bad = scala.collection.mutable.ArrayBuffer[String]()
      var nBad = 0
      for (v <- vectors) {
        val act = if (typeSig >= 4) BigInt(v.a0) else BigInt(v.a0 & elemMask) | (BigInt(v.a1 & elemMask) << (aW / 2))
        val wei = if (typeSig >= 4) BigInt(v.w0) else BigInt(v.w0 & elemMask) | (BigInt(v.w1 & elemMask) << (wW / 2))
        h.io.in_activation.poke(act.U(aW.W)); h.io.in_weights.poke(wei.U(wW.W))
        h.clock.step(1)
        val out = h.io.out_bf16.peek().litValue
        val exp = expect(v)
        for (lane <- 0 until 4 if ((laneMask >> lane) & 1) == 1) {
          val got = ((out >> (16 * lane)) & 0xFFFF).toInt
          if (got != exp(lane)) {
            nBad += 1
            if (bad.size < 12) bad += f"${v.label}%-34s lane$lane: got 0x$got%04X (${bf(got)}%s), Spike 0x${exp(lane)}%04X (${bf(exp(lane))}%s)"
          }
        }
      }
      h.io.enable.poke(false.B)
      val lanesChecked = vectors.size * Integer.bitCount(laneMask)
      println(f"[MxProductRange] ${cfg.accFormat} mode e${typeExp}s$typeSig: $nBad / $lanesChecked lanes differ from Spike")
      bad.foreach(b => println(s"  $b"))
      withClue(s"$nBad of $lanesChecked lanes differ from Spike's mx_product_quantize_trunc; first: ${bad.headOption.getOrElse("")}\n") {
        nBad shouldBe 0
      }
    }
  }

  /** E4M3 x E4M3 in single mode (mode 8): one product on lane 0. */
  def e4m3Pairs(keep: (Int, Int, Double) => Boolean): Seq[Vec4] =
    for (a <- finiteE4M3; w <- finiteE4M3 if keep(a, w, math.abs(e4m3(a) * e4m3(w))))
      yield Vec4(a, 0, w, 0, f"E4M3 0x$a%02X x 0x$w%02X = ${e4m3(a) * e4m3(w)}%s")

  def e4m3Expect(rowBits: Double => Int)(v: Vec4): Seq[Int] =
    Seq(rowBits(productE4M3(e4m3(v.a0) * e4m3(v.w0))), 0, 0, 0)
}

/** Issue 1: MxPEOutToRaw wraps the product exponent for |a*b| >= 2^16. MxExp's AddBit.y keeps only
  * productFormat.exp + 1 = 5 bits of the biased product exponent, and MxPEOutToRaw adds 2^(exp-1) + 1 in 5 bits,
  * so a biased exponent of 23 or 24 (2^16, 2^17) wraps to 0 or 1: the result is the product scaled by 2^-32 on the
  * BF16 row and +0 on the E4 rows. Spike saturates every |p| > 448 to +-448 before accumulation. */
class MxProductOverflowSpec extends MxProductRangeBase {
  import SpikeMxRef._

  behavior of "MxFpMul default path, productFormat (4,4): products above 448 (gemmini mxGemmini PE)"

  // Of the 10,152 finite E4M3 pairs with |p| > 448, keep every pair in (448, 512) (first binade above the clamp) and
  // every pair with |p| >= 2^15 (the last binade below the wrap, and all 396 wrapping pairs with |p| >= 2^16), plus
  // every 17th code pair in between (each binade 2^9 .. 2^14, every mantissa and sign): 1,863 pairs, about two
  // minutes per row on treadle instead of twelve.
  def overflowPairs: Seq[Vec4] = e4m3Pairs((a, w, p) => p > 448.0 && (p < 512.0 || p >= 32768.0 || (a + w) % 17 == 0))

  it should "saturate E4M3 x E4M3 products with |p| > 448 to +-448 on the BF16 row (accFormat (8,8))" in {
    check(gemminiCfg(Row15), 4, 4, 0x1, overflowPairs, e4m3Expect(row15Bits))
  }

  it should "overflow E4M3 x E4M3 products with |p| > 448 to +-inf on an E4 row (accFormat (4,5))" in {
    check(gemminiCfg(Row0), 4, 4, 0x1, overflowPairs, e4m3Expect(row0Bits))
  }

  // E5M2 reaches 2^31 per product. MxConfig.allAsym is the PE of gemmini's MxAllAsym configs (productFormat (4,4)).
  // Dual mode (mode 4): lanes a0w0, a0w1, a1w0, a1w1.
  val e5m2Vectors = Seq(
    Vec4(0x5C, 0x6C, 0x5C, 0x6C, "E5M2 (256,4096)x(256,4096)"),   // 2^16, 2^20, 2^20, 2^24
    Vec4(0x7B, 0x3C, 0x7B, 0x3C, "E5M2 (57344,1)x(57344,1)"))     // ~1.53*2^31, 57344, 57344, 1
  def e5m2Expect(rowBits: Double => Int)(v: Vec4): Seq[Int] =
    Seq((v.a0, v.w0), (v.a0, v.w1), (v.a1, v.w0), (v.a1, v.w1)).map { case (a, w) => rowBits(productE4M3(e5m2(a) * e5m2(w))) }

  it should "saturate E5M2 x E5M2 products >= 2^16 on the BF16 row (MxConfig.allAsym)" in {
    check(MxConfig.allAsym.copy(accFormat = Row15), 5, 3, 0xF, e5m2Vectors, e5m2Expect(row15Bits))
  }

  it should "overflow E5M2 x E5M2 products >= 2^16 to inf on an E4 row (MxConfig.allAsym)" in {
    check(MxConfig.allAsym.copy(accFormat = Row0), 5, 3, 0xF, e5m2Vectors, e5m2Expect(row0Bits))
  }
}

/** Issue 2: on the BF16 row, products in [256, 448] come out as 448. The (4,4) product format follows hardfloat,
  * which reserves biased exponent 15 (the [256, 512) binade) for inf/NaN, and MxPEOutToRaw saturates that whole
  * binade to 1.75 * 2^8. Spike (and gemmini's Python golden) use OCP E4M3's top binade and clamp only |p| > 448,
  * so 256 * 1.0 = 256 there. Rows 0-14 overflow to inf for |p| >= 256 either way. */
class MxProductTopBinadeSpec extends MxProductRangeBase {
  import SpikeMxRef._

  behavior of "MxFpMul default path, productFormat (4,4): products in [256, 448] (gemmini mxGemmini PE)"

  it should "keep every E4M3 x E4M3 product in [256, 448] on the BF16 row (accFormat (8,8)), as Spike does" in {
    check(gemminiCfg(Row15), 4, 4, 0x1, e4m3Pairs((_, _, p) => p >= 256.0 && p <= 448.0), e4m3Expect(row15Bits))
  }

  // E3M2 in dual mode (mode 4): put each in-range pair on one lane at a time, the other operands at zero.
  def e3m2Vectors: Seq[Vec4] =
    for (a <- allE3M2; w <- allE3M2 if { val p = math.abs(e3m2(a) * e3m2(w)); p >= 256.0 && p <= 448.0 };
         lane <- 0 until 4) yield {
      val lbl = f"E3M2 0x$a%02X x 0x$w%02X lane$lane"
      lane match {
        case 0 => Vec4(a, 0, w, 0, lbl)
        case 1 => Vec4(a, 0, 0, w, lbl)
        case 2 => Vec4(0, a, w, 0, lbl)
        case _ => Vec4(0, a, 0, w, lbl)
      }
    }
  def e3m2Expect(v: Vec4): Seq[Int] =
    Seq((v.a0, v.w0), (v.a0, v.w1), (v.a1, v.w0), (v.a1, v.w1)).map { case (a, w) => row15Bits(productE4M3(e3m2(a) * e3m2(w))) }

  it should "keep every E3M2 x E3M2 product in [256, 448] on the BF16 row, on all four lanes" in {
    check(gemminiCfg(Row15), 3, 3, 0xF, e3m2Vectors, e3m2Expect)
  }

  it should "keep the E5M2 product 16 x 16 = 256 on the BF16 row (MxConfig.allAsym)" in {
    val v = Seq(Vec4(0x3C, 0x4C, 0x3C, 0x4C, "E5M2 (1,16)x(1,16)"))  // 1, 16, 16, 256
    check(MxConfig.allAsym.copy(accFormat = Row15), 5, 3, 0xF, v,
      x => Seq((x.a0, x.w0), (x.a0, x.w1), (x.a1, x.w0), (x.a1, x.w1)).map { case (a, w) => row15Bits(productE4M3(e5m2(a) * e5m2(w))) })
  }

  // Control: on the E4 rows [256, 448] overflows to inf in both models, before and after any fix.
  it should "overflow every E4M3 x E4M3 product in [256, 448] to +-inf on an E4 row (control)" in {
    check(gemminiCfg(Row0), 4, 4, 0x1, e4m3Pairs((_, _, p) => p >= 256.0 && p <= 448.0), e4m3Expect(row0Bits))
  }
}
