package mxgen

import chisel3._
import chisel3.util._
import mxgen.hardfloat._

class MxFpMul(val config: MxConfig, lut: Boolean, val latency: Int = 0) extends Module {
  require(latency >= 0 && latency <= 2,
    s"MxFpMul: latency must be 0, 1, or 2 (got $latency)")

  val cType        = config.accFormat
  val productFmt   = config.productFormat
  val outBias      = productFmt.bias
  val laneExpWidth = productFmt.exp + 1

  val io = IO(new Bundle {
    val in_activation = Input(UInt(config.inActBusWidth.W))
    val type_a = Input(new MxTypeBundle())
    val in_weights = Input(UInt(config.inWeiBusWidth.W))
    val type_w = Input(new MxTypeBundle())
    val mode = Input(new mxMode())
    val enable = Input(Bool())
    val rec_c = Input(UInt((config.numActiveOutputLanes * config.accFormat.recoded).W))
    val out = Output(UInt((config.numActiveOutputLanes * config.accFormat.recoded).W))
  })

  // Mul side lives in MxFpMulCore (shared with MxDotProduct); add side is one
  // of three implementations gated below.
  val core = Module(new MxFpMulCore(config, lut))
  core.io.in_activation := io.in_activation
  core.io.type_a        := io.type_a
  core.io.in_weights    := io.in_weights
  core.io.type_w        := io.type_w
  core.io.mode          := io.mode
  core.io.enable        := io.enable

  val peMagW  = core.io.peMag
  val peExpW  = core.io.peExp
  val peSignW = core.io.peSign
  val peZeroW = core.io.peIsZero
  val peIsNaN = core.io.peIsNaN
  val expSignedW = core.io.expSignedRaw

  // A product must flush to zero when its post-normalization magnitude rounds to zero in the
  // accumulator format (otherwise the exponent subtract wraps and saturates to Inf). Under RNE
  // that boundary is HALF the smallest subnormal: a product in [1/2, 1) x smallest rounds UP to
  // the smallest subnormal (kept), only below 1/2 x smallest rounds to zero. ACC_FLOOR is the
  // smallest subnormal's biased exponent (product-format bias); flush strictly below ACC_FLOOR-1.
  val ACC_FLOOR = productFmt.bias - cType.bias + 2 - cType.sig
  // The product path itself (productFmt, before rounding into the accumulator) can only represent
  // down to its smallest subnormal-with-extended-range, whose biased exponent is
  // 2 - productFmt.sig - productFmt.bias (empirically 2^-16 for the E4M3 (4,4) product format).
  // Below that the exponent field wraps and MxPEOutToRaw reads it as OVERFLOW -> saturates to a
  // huge value (~448). For a NARROW accumulator ACC_FLOOR-1 sits above this, so the RNE flush
  // already fires first. But for a WIDE accumulator -- e.g. (8,8) at mesh row 15 -- ACC_FLOOR drops
  // far below the wrap point (ACC_FLOOR-1 = -127), so a subnormal x subnormal product slips through
  // unflushed and blows up (the fp8 128x128 requant corruption). Clamp the flush threshold so it
  // never drops below the product-path wrap point; the flushed-to-zero value is negligible vs the
  // O(1) running accumulator, so this stays bit-exact against the Spike reference.
  val PROD_FLOOR  = 2 - productFmt.sig - productFmt.bias
  val FLUSH_FLOOR = math.max(ACC_FLOOR - 1, PROD_FLOOR)
  def isUnderflow(expSigned: SInt, nExp: UInt, nDir: Bool): Bool = {
    val trueExp = Mux(!nDir, expSigned - nExp.zext, expSigned + nExp.zext)
    trueExp < FLUSH_FLOOR.S
  }
  // Top-end mirror of isUnderflow. out_exp keeps only productFmt.exp+1 bits (MxExp AddBit.y), so a product
  // whose biased exponent is 2^(exp+1) - (2^(exp-1)+1) or more (|p| >= 2^16 for (4,4)) wraps to a tiny value
  // in MxPEOutToRaw. Read the untruncated signed exponent and saturate every product at or above the binade
  // MxPEOutToRaw already treats as special (biased exponent 2^exp - 1 = 15 for (4,4)).
  val SAT_EXP = (1 << productFmt.exp) - 1
  def isOverflow(expSigned: SInt, nExp: UInt, nDir: Bool): Bool = {
    val trueExp = Mux(!nDir, expSigned - nExp.zext, expSigned + nExp.zext)
    trueExp >= SAT_EXP.S
  }
  // The product sits in that top binade itself ([256, 512) for (4,4)). MxPEOutToRaw keeps the finite OCP E4M3
  // values there (up to 448) instead of saturating them; see topBinade in MxPEOutToRaw.
  def isTopBinade(expSigned: SInt, nExp: UInt, nDir: Bool): Bool = {
    val trueExp = Mux(!nDir, expSigned - nExp.zext, expSigned + nExp.zext)
    trueExp === SAT_EXP.S
  }

  // latency=2: one reg before the adder + one reg inside MxPEAddRecFN.
  // fpnew maps `latency` directly to NumPipeRegs.
  val addLatency  = if (latency >= 1) 1 else 0
  val preAddRegs  = if (latency >= 2) 1 else 0
  if (config.useFpnewAdder) {
    require(config.accFormat.exp == 8 && config.accFormat.sig == 8,
      s"useFpnewAdder requires accFormat=BF16(8,8); got ${config.accFormat}")
    require(!config.useMxPEAddRecFN,
      "useFpnewAdder and useMxPEAddRecFN are mutually exclusive")
  }
  val useDefault = !config.useFpnewAdder && !config.useMxPEAddRecFN
  val addUnits: Option[Seq[hardfloatHelper.MxPEAddRecFN]] =
    if (!config.useMxPEAddRecFN) None
    else Some(Seq.fill(config.numActiveOutputLanes)(
      Module(new hardfloatHelper.MxPEAddRecFN(cType.exp, cType.sig, laneExpWidth, outBias, addLatency))))
  val outputs = Wire(Vec(config.numActiveOutputLanes, UInt(config.accFormat.recoded.W)))

  val recIn_c = io.rec_c.asTypeOf(Vec(config.numActiveOutputLanes, UInt(config.accFormat.recoded.W)))

  // Lane gating (config.laneGating). The mesh consumes output lanes 0 until numOutputs only: Mesh.scala zeroes the
  // partial sums entering every other lane and the accumulator write packs lanes 0 (single), 0..1 (two products) or
  // 0..3 (quad). Those lanes still ran the full accumulate with the duplicated product. Here a lane the mesh discards
  // gets constant adder inputs (product zero, c zero) so its adder, rounding and pipeline registers stop toggling;
  // its output becomes a constant the mesh never reads. Lane 0 is always live.
  val nOut = io.mode.numOutputs
  def laneActive(i: Int): Bool = if (!config.laneGating || i == 0) true.B else (i.U < nOut)
  def gateU(active: Bool, x: UInt): UInt = if (config.laneGating) Mux(active, x, 0.U(x.getWidth.W)) else x

  for (i <- 0 until config.numActiveOutputLanes) {
    if (config.useMxPEAddRecFN) {
      def pipe[T <: chisel3.Data](sig: T, n: Int): T =
        (0 until n).foldLeft(sig)((s, _) => RegNext(s))
      val unit = addUnits.get(i)
      val act  = laneActive(i)
      unit.io.roundingMode   := hardfloat.consts.round_near_even
      unit.io.detectTininess := hardfloat.consts.tininess_afterRounding
      unit.io.peMag    := pipe(gateU(act, peMagW(i)),  preAddRegs)
      unit.io.peExp    := pipe(gateU(act, peExpW(i)),  preAddRegs)
      unit.io.peSign   := pipe(gateU(act, peSignW(i).asUInt).asBool, preAddRegs)
      unit.io.peIsZero := pipe((if (config.laneGating) (peZeroW(i) || !act) else peZeroW(i)), preAddRegs)
      unit.io.peIsNaN  := pipe(peIsNaN,    preAddRegs)
      unit.io.c        := pipe(gateU(act, recIn_c(i)), preAddRegs)

      outputs(i) := unit.io.out
    }
  }

  // Default add chain (mirrors original gemmini MxFpMul):
  //   normalize(raw_product) → MxPEOutToRaw → RoundAnyRawFNToRecFN(productFmt → accFmt) → MxMulAddRecFN.
  // Validated across narrow accFormats and matches old-gemmini bit behavior.
  if (useDefault) {
    val out_pe_raw = core.io.rawProduct
    // Product-path gating: the 4-, 2- and 1-output cones (normalize, MxPEOutToRaw, resize) are all elaborated and
    // muxed by the select chain below; feed each cone the raw product only when that chain takes it (MxLaneUse.cones
    // mirrors the chain, including the fall-through of unsupported modes) so the other cones sit at zero.
    val (use4, use2, use1) = MxLaneUse.cones(config, nOut)
    def coneIn(sel: Bool): UInt = if (config.laneGating) Mux(sel, out_pe_raw, 0.U(out_pe_raw.getWidth.W)) else out_pe_raw
    val out_pe4 = coneIn(use4)
    val out_pe2 = coneIn(use2)
    val out_pe1 = coneIn(use1)
    val out_e  = peExpW
    val out_signs = (0 until config.numActiveOutputLanes).map(i => peSignW(i))
    val laneOutW = config.outPE_width / 4
    val laneHalfW = config.outPE_width / 2
    val typeA  = io.type_a
    val typeW  = io.type_w

    def normalize(prod: UInt, outBits: Int, inBits: Int): (UInt, UInt, Bool) = {
      if (inBits > outBits) {
        val isZero = prod === 0.U
        val isPositiveShift = prod(inBits-1)
        val leftShift = Mux(isPositiveShift, 0.U, PriorityEncoder(prod.asBools.reverse))
        val expAdj = Mux(isPositiveShift, 1.U, leftShift -& 1.U)
        val aligned = prod << leftShift
        (Mux(isZero, 0.U(outBits.W), aligned(inBits - 2, inBits - 1 - outBits)),
         Mux(isZero, 0.U, expAdj),
         isPositiveShift)
      } else {
        val isZero = prod === 0.U
        val extraPad = outBits - inBits
        val realProd = prod(inBits - 1, 0)
        val isPositiveShift = prod(inBits-1)
        val leftShift = Mux(isPositiveShift, 1.U, PriorityEncoder(realProd.asBools.reverse) +& 1.U)
        val expAdj = Mux(isPositiveShift, 1.U, leftShift - 2.U)
        val aligned = realProd << leftShift
        ((Mux(isZero, 0.U(outBits.W), aligned(inBits-1, 0) << extraPad)(outBits-1, 0)),
         Mux(isZero, 0.U, expAdj),
         isPositiveShift)
      }
    }

    // (raw, recoded) of the product rounded to the accumulate format; the recoded form is what the zero-gating
    // bypass returns when c is zero (a + 0 is exact, so it equals the adder's output bit for bit).
    def resize(in: RawFloat, inT: MxFormat, outT: MxFormat): (RawFloat, UInt) = {
      val u = Module(new RoundAnyRawFNToRecFN(inT.exp, inT.sig, outT.exp, outT.sig, 0))
      u.io.in := in
      u.io.roundingMode := hardfloat.consts.round_near_even
      u.io.detectTininess := hardfloat.consts.tininess_afterRounding
      u.io.invalidExc := false.B
      u.io.infiniteExc := false.B
      (rawFloatFromRecFN(outT.exp, outT.sig, u.io.out), u.io.out)
    }

    // Gate per-width normalize() variants on whether any 4-output mode actually
    // uses that product width. Avoids out-of-range slicing on out_pe for narrow
    // configs like fp4Only (laneOutW=4).
    val out4Pairs = config.modesSupported.filter(_.numOutputs == 4)
                          .map(m => (m.actWidth, m.weiWidth)).toSet
    val hasMix4 = out4Pairs.contains((4, 3)) || out4Pairs.contains((3, 4))  // mixed quad (E4M3 x small)
    val needSig44 = laneOutW >= 8 && out4Pairs.contains((4, 4))
    val needSig7  = laneOutW >= 7 && hasMix4      // 4x3 / 3x4 (e3m2 partner)
    val needSig6q = laneOutW >= 6 && hasMix4      // 4x2 / 2x4 (fp4 partner)
    val needSig33 = laneOutW >= 6 && out4Pairs.contains((3, 3))
    val needSigMix = laneOutW >= 5 && (out4Pairs.contains((2, 3)) || out4Pairs.contains((3, 2)))
    val needSig22 = out4Pairs.contains((2, 2))

    val out4_toRec = if (config.needsOut4) Some(VecInit.tabulate(4) { i =>
      val base = i * laneOutW
      val out_pe = out_pe4
      val n44 = if (needSig44)  Some(normalize(out_pe(base + 7, base), productFmt.sig - 1, 8)) else None
      val n7  = if (needSig7)   Some(normalize(out_pe(base + 6, base), productFmt.sig - 1, 7)) else None
      val n6q = if (needSig6q)  Some(normalize(out_pe(base + 5, base), productFmt.sig - 1, 6)) else None
      val n33 = if (needSig33)  Some(normalize(out_pe(base + 5, base), productFmt.sig - 1, 6)) else None
      val nmx = if (needSigMix) Some(normalize(out_pe(base + 4, base), productFmt.sig - 1, 5)) else None
      val n22 = if (needSig22)  Some(normalize(out_pe(base + 3, base), productFmt.sig - 1, 4)) else None
      val choices = Seq(n44, n7, n6q, n33, nmx, n22).flatten
      require(choices.nonEmpty, "MxFpMul default path: no 4-output product variant configured")
      val fallback = choices.head
      // product width by runtime sig-pair: (4,4)->8, (4,3)/(3,4)->7, (4,2)/(2,4)->6, (3,3)->6, mixed->5, (2,2)->4.
      val sa = typeA.sig; val sw = typeW.sig
      def pick[X <: chisel3.Data](f: ((UInt, UInt, Bool)) => X): X = {
        val d = f(fallback)
        Mux(sa === 4.U && sw === 4.U, n44.map(f).getOrElse(d),
        Mux((sa === 4.U && sw === 3.U) || (sa === 3.U && sw === 4.U), n7.map(f).getOrElse(d),
        Mux((sa === 4.U && sw === 2.U) || (sa === 2.U && sw === 4.U), n6q.map(f).getOrElse(d),
        Mux(sa === 3.U && sw === 3.U, n33.map(f).getOrElse(d),
        Mux(sa === 2.U && sw === 2.U, n22.map(f).getOrElse(d),
          nmx.map(f).getOrElse(d))))))
      }
      val rec_sig   = pick(_._1)
      val rec_exp   = pick(_._2)
      val shift_dir = pick(_._3)
      MxPEOutToRaw(productFmt.exp, productFmt.sig, out_signs(i),
        Mux(!shift_dir, out_e(i) -% rec_exp, out_e(i) +% rec_exp),
        rec_sig, peIsNaN, peZeroW(i) || isUnderflow(expSignedW(i), rec_exp, shift_dir),
        isOverflow(expSignedW(i), rec_exp, shift_dir),
        isTopBinade(expSignedW(i), rec_exp, shift_dir))
    }) else None

    val out2Pairs = config.modesSupported.filter(_.numOutputs == 2)
                          .map(m => (m.actWidth, m.weiWidth)).toSet
    val need2Sig44 = laneHalfW >= 7 && out2Pairs.exists { case (a, w) => a >= 3 && w >= 3 }
    val need2Smaller = laneHalfW >= 6
    val need2Sig8 = laneHalfW >= 8 && out2Pairs.contains((4, 4))   // mode12/13: 4x4 products

    val out2_toRec = if (config.needsOut2) Some(VecInit.tabulate(2) { i =>
      val base = i * laneHalfW
      val out_pe = out_pe2
      val n44 = if (need2Sig44)    Some(normalize(out_pe(base + 6, base), productFmt.sig - 1, 7)) else None
      val nsm = if (need2Smaller)  Some(normalize(out_pe(base + 5, base), productFmt.sig - 1, 6)) else None
      val n8  = if (need2Sig8)     Some(normalize(out_pe(base + 7, base), productFmt.sig - 1, 8)) else None
      val choices = Seq(n44, nsm).flatten
      require(choices.nonEmpty, "MxFpMul default path: no 2-output product variant configured")
      val fallback = choices.head
      def pick2[X <: chisel3.Data](f: ((UInt, UInt, Bool)) => X): X = {
        val small = Mux(typeA.sig === 2.U || typeW.sig === 2.U, nsm.map(f).getOrElse(f(fallback)),
                                                                n44.map(f).getOrElse(f(fallback)))
        n8.map(v => Mux(typeA.sig === 4.U && typeW.sig === 4.U, f(v), small)).getOrElse(small)
      }
      val rec_exp   = pick2(_._2)
      val shift_dir = pick2(_._3)
      val rec_sig   = pick2(_._1)
      // act-single flush check must read sums(i) (a0*w1), not the raw quad sums(2i)=a0*w0; else a tiny p1 fails to flush and wraps.
      val esIdx = Mux(io.mode.actInputs === 1.U, i.U, (i * 2).U)
      val ln = if (config.numActiveOutputLanes >= 4) i * 2 else i   // core lane holding product i (see MxFpMulCore p2Of)
      MxPEOutToRaw(productFmt.exp, productFmt.sig, out_signs(ln),
        Mux(!shift_dir, peExpW(ln) -% rec_exp, peExpW(ln) +% rec_exp),
        rec_sig, peIsNaN, peZeroW(ln) || isUnderflow(expSignedW(esIdx), rec_exp, shift_dir),
        isOverflow(expSignedW(esIdx), rec_exp, shift_dir),
        isTopBinade(expSignedW(esIdx), rec_exp, shift_dir))
    }) else None

    val out1_toRec = if (config.needsOut1) Some({
      val singleOut = config.modesSupported.find(_.numOutputs == 1).get
      val prodW = singleOut.outTotalWidth
      val n = normalize(out_pe1(prodW - 1, 0), productFmt.sig - 1, prodW)
      MxPEOutToRaw(productFmt.exp, productFmt.sig, out_signs(0),
        Mux(!n._3, peExpW(0) -% n._2, peExpW(0) +% n._2),
        n._1, peIsNaN, peZeroW(0) || isUnderflow(expSignedW(0), n._2, n._3),
        isOverflow(expSignedW(0), n._2, n._3),
        isTopBinade(expSignedW(0), n._2, n._3))
    }) else None

    def pipe[T <: chisel3.Data](sig: T, n: Int): T =
      (0 until n).foldLeft(sig)((s, _) => RegNext(s))

    for (i <- 0 until config.numActiveOutputLanes) {
      val recW = cType.recoded
      // the product cone the output select takes (same when / elsewhen chain as before), as raw and recoded
      def chain(c4: Option[(RawFloat, UInt)], c2: Option[(RawFloat, UInt)], c1: Option[(RawFloat, UInt)]): (RawFloat, UInt) = {
        val selRaw = Wire(new RawFloat(cType.exp, cType.sig))
        val selRec = Wire(UInt(recW.W))
        def set(x: (RawFloat, UInt)): Unit = { selRaw := x._1; selRec := x._2 }
        (c4, c2, c1) match {
          case (Some(r4), Some(r2), Some(r1)) =>
            when (io.mode.numOutputs === 1.U) { set(r1) }
              .elsewhen (io.mode.numOutputs === 2.U) { set(r2) }
              .otherwise { set(r4) }
          case (Some(r4), None, Some(r1)) => when (io.mode.numOutputs === 1.U) { set(r1) } .otherwise { set(r4) }
          case (Some(r4), Some(r2), None) => when (io.mode.numOutputs === 2.U) { set(r2) } .otherwise { set(r4) }
          case (None, Some(r2), Some(r1)) => when (io.mode.numOutputs === 1.U) { set(r1) } .otherwise { set(r2) }
          case (Some(r4), None, None) => set(r4)
          case (None, Some(r2), None) => set(r2)
          case (None, None, Some(r1)) => set(r1)
          case _ => throw new IllegalStateException("MxFpMul default path: no needsOut*")
        }
        (selRaw, selRec)
      }
      val r4 = if (config.needsOut4) Some(resize(out4_toRec.get(i), productFmt, cType)) else None
      // 2-output modes keep both products on lanes 0,1 (the mesh drops lanes >= numOutputs)
      val r2 = if (config.needsOut2) Some(resize(out2_toRec.get(i % 2), productFmt, cType)) else None
      val r1 = if (config.needsOut1) Some(resize(out1_toRec.get, productFmt, cType)) else None
      val (rawIn, recIn) = chain(r4, r2, r1)

      val add = Module(new hardfloatHelper.MxMulAddRecFN(cType.exp, cType.sig))
      add.io.roundingMode := hardfloat.consts.round_near_even
      add.io.detectTininess := hardfloat.consts.tininess_afterRounding
      val zeroRaw = Wire(new RawFloat(cType.exp, cType.sig))
      zeroRaw.isNaN := false.B; zeroRaw.isInf := false.B; zeroRaw.isZero := true.B
      zeroRaw.sign := false.B; zeroRaw.sExp := 0.S; zeroRaw.sig := 0.U
      // A discarded lane adds zero to zero: constant inputs, no toggling in the adder or its pipeline registers.
      val rawG = Wire(new RawFloat(cType.exp, cType.sig))
      if (config.laneGating && i > 0) rawG := Mux(laneActive(i), rawIn, zeroRaw) else rawG := rawIn
      val cG = gateU(laneActive(i), recIn_c(i))

      // Zero gating (config.zeroGating). A zero product leaves c unchanged, so the adder is bypassed with the exact
      // output it would have produced: default NaN if c is NaN, a clean infinity if c is infinite, a zero whose sign is
      // the AND of the two signs (round-to-nearest-even rule) if c is zero, else c itself. A zero c with a finite or
      // infinite product returns the product already rounded to the accumulate format (the sum is exact). In both
      // cases the adder's inputs are held at zero so it does not toggle. NaN products always take the adder.
      val rawC = rawFloatFromRecFN(cType.exp, cType.sig, cG)
      val prodZero = rawG.isZero && !rawG.isNaN
      val byP = if (config.zeroGating) prodZero else false.B
      val byC = if (config.zeroGating) (!prodZero && rawC.isZero && !rawC.isNaN && !rawG.isNaN) else false.B
      val byAny = byP || byC
      add.io.a := pipe(Mux(byAny, zeroRaw, rawG), preAddRegs)
      add.io.c := pipe(Mux(byAny, 0.U(recW.W), cG), preAddRegs)
      val addOut = if (addLatency >= 1) RegNext(add.io.out) else add.io.out
      if (config.zeroGating) {
        val expW = cType.exp; val sigW = cType.sig
        val defaultNaN = Cat(0.U(1.W), (BigInt(7) << (expW - 2)).U((expW + 1).W), (BigInt(1) << (sigW - 2)).U((sigW - 1).W))
        val zeroOut    = Cat(rawG.sign && rawC.sign, 0.U((expW + 1).W), 0.U((sigW - 1).W))
        val infOut     = Cat(rawC.sign, (BigInt(6) << (expW - 2)).U((expW + 1).W), 0.U((sigW - 1).W))
        val byPVal = Mux(rawC.isNaN, defaultNaN, Mux(rawC.isZero, zeroOut, Mux(rawC.isInf, infOut, cG)))
        val lat = preAddRegs + addLatency
        outputs(i) := Mux(pipe(byP, lat), pipe(byPVal, lat), Mux(pipe(byC, lat), pipe(recIn, lat), addOut))
      } else {
        outputs(i) := addOut
      }
    }
  }

  // fpnew/cvfpu BF16 adder path: round raw product to BF16, then add.
  if (config.useFpnewAdder) {
    val numLanes     = config.numActiveOutputLanes
    val productBias  = config.productFormat.bias
    val peMagWidth   = cType.sig
    val peExpWidth   = laneExpWidth
    val sExpW        = peExpWidth + 2
    val recodedOff   = (BigInt(1) << peExpWidth) - BigInt(productBias)

    def peProductToBf16Ieee(
      peMag: UInt, peExp: UInt, peSign: Bool, peIsZero: Bool, peIsNaN: Bool
    ): UInt = {
      val isZero   = peIsZero || (peMag === 0.U)
      val normDist = countLeadingZeros(peMag)
      val normMag  = (peMag << normDist)(peMagWidth - 1, 0)
      val sExpUInt = peExp +& recodedOff.U(sExpW.W) - normDist
      val sExpSInt = sExpUInt(sExpW - 1, 0).asSInt
      val sig = 0.U(1.W) ## (!isZero) ## normMag(peMagWidth - 2, 0)

      val raw = Wire(new RawFloat(peExpWidth, peMagWidth))
      raw.isNaN  := peIsNaN
      raw.isInf  := false.B
      raw.isZero := isZero
      raw.sign   := peSign
      raw.sExp   := sExpSInt
      raw.sig    := sig

      val cvt = Module(new RoundAnyRawFNToRecFN(peExpWidth, peMagWidth, 8, 8, 0))
      cvt.io.in             := raw
      cvt.io.invalidExc     := false.B
      cvt.io.infiniteExc    := false.B
      cvt.io.roundingMode   := hardfloat.consts.round_near_even
      cvt.io.detectTininess := hardfloat.consts.tininess_afterRounding
      fNFromRecFN(8, 8, cvt.io.out)
    }

    val laneProductIeee = (0 until numLanes).map { i =>
      gateU(laneActive(i), peProductToBf16Ieee(peMagW(i), peExpW(i), peSignW(i), peZeroW(i), peIsNaN))
    }
    val laneCIeee = (0 until numLanes).map { i =>
      gateU(laneActive(i), fNFromRecFN(8, 8, recIn_c(i)))
    }
    val adder = Module(new mxgen.cvfpu.MxFpnewBf16Add(numLanes = numLanes, numPipeRegs = latency))
    adder.io.clock := clock
    adder.io.reset := reset
    adder.io.a_i   := Cat(laneProductIeee.reverse)
    adder.io.b_i   := Cat(laneCIeee.reverse)

    val outVec = adder.io.out_o.asTypeOf(Vec(numLanes, UInt(16.W)))
    for (i <- 0 until numLanes) {
      outputs(i) := recFNFromFN(8, 8, outVec(i))
    }
  }

  io.out := outputs.asUInt
}

object MxPEOutToRaw {
  // Ported from gemmini inline commit 3fbd243 "fix subnormal handling for narrow
  // acc/prod precisions". The previous version renormalized expIn==0 inputs via
  // CLZ on fractIn, which produced wrong sExp/sig for narrow precisions where the
  // product is already normalized by normalize() upstream.
  def apply(expWidth: Int, sigWidth: Int, sign: UInt, exp: UInt, sig: UInt, inputNaN: Bool, inputZero: Bool,
            overflow: Bool, topBinade: Bool): RawFloat = {
    val expIn = exp(expWidth, 0)
    val fractIn = sig(sigWidth-2, 0)

    val adjustedExp = expIn + ((BigInt(1) << (expWidth - 1)).U | 1.U)
    val isSpecial = adjustedExp(expWidth, expWidth - 1) === 3.U

    val satExp  = (BigInt(3) << (expWidth - 1)).U((expWidth + 1).W)
    val satFrac = ((BigInt(1) << (sigWidth - 1)) - 2).U((sigWidth - 1).W)
    // overflow: product exponent past the special binade, which the (expWidth+1)-bit exp has already wrapped
    // OCP E4M3 top binade. gemmini's Spike model and Python golden treat the (4,4) product format as OCP E4M3
    // (is_mx_fp8 in mx_product_saturate): biased exponent 15 holds finite values up to 1.110b x 2^8 = 448, and only
    // |p| > 448 saturates. Keep a top-binade product whose fraction is not all ones; its adjustedExp (24) already
    // encodes 2^8 in the raw float, as satExp does for 448. topBinade comes from the untruncated exponent and expIn
    // from the 5-bit one; requiring both falls back to saturation if the two ever disagree.
    val ocpTop  = expWidth == 4 && sigWidth == 4
    val keepTop = if (ocpTop) topBinade && expIn === ((BigInt(1) << expWidth) - 1).U && !fractIn.andR && !inputZero
                  else false.B
    val saturate      = (isSpecial || (overflow && !inputZero)) && !keepTop && !inputNaN
    val effectiveZero = inputZero && !inputNaN

    val out = Wire(new RawFloat(expWidth, sigWidth))
    out.isNaN  := inputNaN
    out.isInf  := false.B
    out.isZero := effectiveZero
    out.sign   := sign
    out.sExp   := Mux(inputNaN || saturate, satExp, adjustedExp(expWidth, 0)).zext
    out.sig    := 0.U(1.W) ## !effectiveZero ## Mux(inputNaN || saturate, satFrac, fractIn)
    out
  }
}
