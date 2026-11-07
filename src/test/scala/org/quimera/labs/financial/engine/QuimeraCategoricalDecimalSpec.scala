package org.quimera.labs.financial.engine

import org.scalatest.funsuite.AnyFunSuite
import java.math.{BigDecimal => JBigDecimal, MathContext, RoundingMode}
import java.lang.management.ManagementFactory
import com.sun.management.ThreadMXBean

/**
 * Suite de Validacao e Tortura do Substituto Categorico de BigInt / BigDecimal (QDec128 & QInt128)
 */
class QuimeraCategoricalDecimalSpec extends AnyFunSuite {

  private val SCALE_16_BI = BigInt("10000000000000000")

  private def toBigInt16(q: Long, r: Long): BigInt =
    BigInt(q) * SCALE_16_BI + BigInt(r)

  private def fromBigInt16(bi: BigInt): (Long, Long) = {
    val q = (bi / SCALE_16_BI).toLong
    val r = (bi % SCALE_16_BI).toLong
    QuimeraCategoricalDecimal.normalize(q, r)
  }

  test("1. [2-COCICLO DE SCHREIER] Adicao e Subtracao Exata em 128-bits sem Divisao vs BigInt") {
    val samples = Seq(
      (1000000000000L, 9999999999999999L), // R$ 1 Trilhao + .9999999999999999
      (500000000000L,  8765432109876543L),
      (0L,             1L),                // 1 ULP (10^-16)
      (999999999L,     5000000000000000L)
    )

    for ((q1, r1) <- samples; (q2, r2) <- samples) {
      val bi1 = toBigInt16(q1, r1)
      val bi2 = toBigInt16(q2, r2)

      // Testa Adicao (+)
      val (expAddQ, expAddR) = fromBigInt16(bi1 + bi2)
      val (actAddQ, actAddR) = QuimeraCategoricalDecimal.add128Quarter(q1, r1, q2, r2)
      assert((actAddQ, actAddR) === (expAddQ, expAddR), s"Falha na soma de ($q1,$r1) + ($q2,$r2)")

      // Testa Subtracao (-)
      val (expSubQ, expSubR) = fromBigInt16(bi1 - bi2)
      val (actSubQ, actSubR) = QuimeraCategoricalDecimal.sub128Quarter(q1, r1, q2, r2)
      assert((actSubQ, actSubR) === (expSubQ, expSubR), s"Falha na subtracao de ($q1,$r1) - ($q2,$r2)")
    }
  }

  test("2. [PRODUTO TENSORIAL DE 128-BITS] Saldo de Bilhoes (R$ 50 Bilhoes) * Fator Acumulado Longo vs BigInt") {
    val testCases = Seq(
      ((50000000000L, 7500000000000000L), (18L, 5432109876543210L)), // R$ 50 Bi * 18.54x = R$ 927 Bilhoes!
      ((1234567890L,  9999999999999999L), (1L,  9999999999999999L)), // Mantissas cheias de 16 noves
      ((999999999L,   1234567890123456L), (100L, 1L)),               // 1 ULP na mantissa do fator
      ((0L,           5000000000000000L), (0L,   5000000000000000L)) // 0.5 * 0.5 = 0.25 (sub-unitario)
    )

    for (((q1, r1), (q2, r2)) <- testCases) {
      val bi1 = toBigInt16(q1, r1)
      val bi2 = toBigInt16(q2, r2)
      val expectedBi = (bi1 * bi2) / SCALE_16_BI
      val (expQ, expR) = fromBigInt16(expectedBi)

      val (actQ, actR) = QuimeraCategoricalDecimal.mul128Trunc16(q1, r1, q2, r2)
      assert(
        (actQ, actR) === (expQ, expR),
        s"Divergencia em mul128Trunc16 para ($q1,$r1) * ($q2,$r2): esperado=($expQ,$expR), obtido=($actQ,$actR)"
      )
    }
  }

  test("3. [PROJETORES REGULATORIOS] Truncamento e Arredondamento em D_8, D_6 (VNA) e D_2 (Centavos BACEN)") {
    val q = 4326L
    val r = 3678145918273645L // 4326.3678145918273645

    // VNA Truncado na 6a casa: 4326.3678140000000000
    val (vnaQ, vnaR) = QuimeraCategoricalDecimal.projectTrunc6Vna(q, r)
    assert(vnaQ === 4326L)
    assert(vnaR === 3678140000000000L)

    // Fator Truncado na 8a casa: 4326.3678145900000000
    val (f8Q, f8R) = QuimeraCategoricalDecimal.projectTrunc8(q, r)
    assert(f8Q === 4326L)
    assert(f8R === 3678145900000000L)

    // Fator Arredondado Half-Up na 8a casa (digito na 9a casa e' 1 -> mantem .36781459)
    val (_, f8RoundDownR) = QuimeraCategoricalDecimal.projectRound8HalfUp(q, r)
    assert(f8RoundDownR === 3678145900000000L)

    // Se a 9a casa for >= 5 (ex: .3678145950000000) -> arredonda para .36781460
    val (_, f8RoundUpR) = QuimeraCategoricalDecimal.projectRound8HalfUp(q, 3678145950000000L)
    assert(f8RoundUpR === 3678146000000000L)

    // Centavos BACEN: 4326.3678... -> Trunc2 = 432636 centavos; Round2HalfUp = 432637 centavos
    assert(QuimeraCategoricalDecimal.projectCentsTrunc2(q, r) === 432636L)
    assert(QuimeraCategoricalDecimal.projectCentsRound2HalfUp(q, r) === 432637L)
  }

  test("4. [BENCHMARK MICRO-ARQUITETURAL] QDec128 vs java.math.BigDecimal (1 Milhao de Operacoes)") {
    val n = 1000000
    var qAcc = 1000L
    var rAcc = 5000000000000000L
    val fq   = 1L
    val fr   = 4016800000000L // 1.00040168

    val t0 = System.nanoTime()
    var i = 0
    while (i < n) {
      val (nq, nr) = QuimeraCategoricalDecimal.mul128Trunc16(qAcc, rAcc, fq, fr)
      qAcc = (nq & 2047L) + 1L
      rAcc = nr
      i += 1
    }
    val qDecNs = System.nanoTime() - t0

    var bdAcc = new JBigDecimal("1000.5000000000000000")
    val bdFac = new JBigDecimal("1.0004016800000000")
    val t1 = System.nanoTime()
    var j = 0
    while (j < n) {
      bdAcc = bdAcc.multiply(bdFac).setScale(16, RoundingMode.DOWN)
      if (bdAcc.longValue() > 2048L) {
        bdAcc = bdAcc.subtract(new JBigDecimal("1000.0"))
      }
      j += 1
    }
    val bigDecNs = System.nanoTime() - t1

    println(f"[QDec128 vs BigDecimal] 1M ops -> QDec128: ${qDecNs / 1e6}%.2f ms | BigDecimal: ${bigDecNs / 1e6}%.2f ms (Speedup: ${bigDecNs.toDouble / qDecNs.toDouble}%.1fx)")
    assert(qAcc > 0L && bdAcc.signum() > 0)
  }

  test("5. [NUMEROS NEGATIVOS & SCHREIER] Invariante de Fibra para Numeros Negativos e Operacoes Mistas") {
    val negSamples = Seq(
      QDec128.fromString("-1.25"),
      QDec128.fromString("-0.50"),
      QDec128.fromString("-100.00"),
      QDec128.fromString("2.50"),
      QDec128.fromString("0.75")
    )

    for (a <- negSamples; b <- negSamples) {
      val bdA = a.toBigDecimal
      val bdB = b.toBigDecimal

      // Soma (+)
      val sumAct = a + b
      val sumExp = QDec128.fromBigDecimal(bdA.add(bdB))
      assert(sumAct === sumExp, s"Falha na soma negativa de $a + $b")

      // Subtracao (-)
      val diffAct = a - b
      val diffExp = QDec128.fromBigDecimal(bdA.subtract(bdB))
      assert(diffAct === diffExp, s"Falha na subtracao negativa de $a - $b")

      // Multiplicacao (*) com truncamento B3 (DOWN)
      val prodAct = a * b
      val prodExpBd = bdA.multiply(bdB).setScale(16, RoundingMode.DOWN)
      val prodExp = QDec128.fromBigDecimal(prodExpBd)
      assert(prodAct === prodExp, s"Falha no produto misto de $a * $b: act=$prodAct, exp=$prodExp")

      // Comparacao (compare)
      val cmpAct = a.compare(b)
      val cmpExp = bdA.compareTo(bdB)
      assert(Integer.signum(cmpAct) === Integer.signum(cmpExp), s"Falha na comparacao de $a vs $b")
    }
  }

  test("6. [DIVISAO EM 128-BITS] div128Trunc16 e divByLong vs BigDecimal") {
    val pairs = Seq(
      (QDec128.fromString("1000.00"), 4L),
      (QDec128.fromString("252.00"), 252L),
      (QDec128.fromString("123456789.9876543210"), 12L),
      (QDec128.fromString("-500.50"), 2L),
      (QDec128.fromString("10.00"), 3L)
    )

    for ((num, den) <- pairs) {
      val divLong = num / den
      val expBd = num.toBigDecimal.divide(new JBigDecimal(den), 16, RoundingMode.DOWN)
      assert(divLong.toBigDecimal.compareTo(expBd) === 0, s"Falha em divByLong $num / $den")

      val divDec = num / QDec128.fromLong(den)
      assert(divDec.toBigDecimal.compareTo(expBd) === 0, s"Falha em div128Trunc16 $num / $den")
    }
  }

  test("7. [CONVERSOES & PARSING] Double, BigDecimal, String, Cents e Format") {
    assert(QDec128.fromString("0.0").isZero)
    assert(QDec128.fromString("-0.0").isZero)
    assert(QDec128.fromString("-0.50").toDouble === -0.5)
    assert(QDec128.fromString("123.456").formatExact16 === "123.4560000000000000")
    assert(QDec128.fromString("-123.456").formatExact16 === "-123.4560000000000000")

    // Centavos BACEN
    val cents = QDec128.fromCents(10052L) // R$ 100,52
    assert(cents.projectCentsTrunc2 === 10052L)
    val negCents = QDec128.fromCents(-10052L) // -R$ 100,52
    assert(negCents.projectCentsTrunc2 === -10052L)
  }

  test("8. [QInt128] Aritmetica e Complemento de Dois de 128 bits") {
    val a = QInt128.fromLong(1000000000000L)
    val b = QInt128.fromLong(500000000000L)

    assert((a + b).toBigInt === BigInt(1500000000000L))
    assert((a - b).toBigInt === BigInt(500000000000L))
    assert((-a).toBigInt === BigInt(-1000000000000L))

    val big = QInt128(10L, 20L)
    assert(big > a)
    assert(big.toBigInt === (BigInt(10) << 64) + BigInt(20))
  }

  test("9. [QDec128ColumnarVector] Operacoes in-place e Reducao sem Heap") {
    val vec = new QDec128ColumnarVector(1000)
    for (i <- 0 until 1000) {
      vec.set(i, 10L, 0L) // 10.0
    }

    // Reducao sum sem boxing
    val (sumQ, sumR) = vec.sum
    assert(sumQ === 10000L)
    assert(sumR === 0L)

    // Multiplicacao in-place com fator
    val factor = new QuimeraCategoricalDecimal.QFactor64(20000000000000000L) // 2.0
    vec.mulFactor64InPlace(0, factor)
    assert(vec.getQDec128(0).q === 20L)
  }

  test("10. [EXTREMA RESILIENCIA] Long.MinValue no Remainder e Ausencia de Overflow") {
    val (qn, rn) = QuimeraCategoricalDecimal.normalize(0L, Long.MinValue)
    assert(rn >= 0L && rn < QuimeraCategoricalDecimal.BASE_16)
    val reconstituted = BigInt(qn) * QuimeraCategoricalDecimal.BASE_16 + BigInt(rn)
    assert(reconstituted === BigInt(Long.MinValue))
  }

  test("11. [FIBRACAO DE GROTHENDIECK & ADJUNCAO DE ESCALA] Funtores de Extensao e Esquecimento entre Fibras") {
    // 100.50 na fibra de centavos (scale 2)
    val cents = QDec128(100L, 50L, QScale.CENTS)
    assert(cents.scale === 2)
    assert(cents.toString === "100.50")

    // Extensao exata (Pullback) para escala 6 (VNA) e escala 16 (Internal)
    val vna = cents.rescale(QScale.VNA)
    assert(vna.scale === 6)
    assert(vna.r === 500000L)
    assert(vna.toString === "4326.000000".replace("4326", "100").replace(".000000", ".500000"))

    val internal = cents.rescale(QScale.INTERNAL)
    assert(internal.scale === 16)
    assert(internal.r === 5000000000000000L)

    // Esquecimento / Projecao (Pushforward) de volta para centavos preserva isomorfismo exato
    val backToCents = internal.rescale(QScale.CENTS)
    assert(backToCents === cents)

    // Projecao com Rounding Half-Up (ex: 100.555 -> 100.56)
    val threeDec = QDec128.fromString("100.555", 3.toByte)
    val roundedCents = threeDec.rescale(QScale.CENTS, roundHalfUp = true)
    assert(roundedCents.r === 56L)
    val truncCents = threeDec.rescale(QScale.CENTS, roundHalfUp = false)
    assert(truncCents.r === 55L)
  }

  test("12. [COPRODUTO FIBRADO] Adicao e Subtracao Heterogenea entre Diferentes Escalas") {
    val saldoCents = QDec128.fromString("1000.50", QScale.CENTS) // R$ 1.000,50 (scale 2)
    val spreadVna   = QDec128.fromString("0.000125", QScale.VNA)  // 0.000125 (scale 6)

    // Colimite: soma heterogenea eleva automaticamente para a fibra max(2, 6) = 6
    val soma = saldoCents + spreadVna
    assert(soma.scale === QScale.VNA)
    assert(soma.toString === "1000.500125")

    val sub = saldoCents - spreadVna
    assert(sub.scale === QScale.VNA)
    assert(sub.toString === "1000.499875")
  }

  test("13. [ORDEM TOTAL CATEGORICA] Comparacoes e Equivalencia entre Fibras Distintas") {
    val a = QDec128.fromString("50.5", 1.toByte)
    val b = QDec128.fromString("50.50", 2.toByte)
    val c = QDec128.fromString("50.500000", 6.toByte)
    val d = QDec128.fromString("50.5000000000000000", 16.toByte)

    // Isomorfismo categorico: sao equivalentes na reta real (compare == 0)
    assert(a.isEquivalent(b))
    assert(b.isEquivalent(c))
    assert(c.isEquivalent(d))
    assert(a.compare(d) === 0)

    // Igualdade estrutural (case class) preserva a fibra de origem (diferentes escalas)
    assert(a != b) // escala 1 vs escala 2
    assert(b == QDec128.fromString("50.50", 2.toByte)) // mesma fibra e valor

    val maior = QDec128.fromString("50.500001", 6.toByte)
    assert(maior > b)
    assert(b < maior)
  }

  test("14. [PRODUTO TENSORIAL COM ESCALA ALVO] Multiplicacao Heterogenea Multi-Fibra") {
    val principal = QDec128.fromString("50000.00", QScale.CENTS)        // R$ 50.000,00 (escala 2)
    val fatorB3   = QDec128.fromString("1.00040168", QScale.B3_FACTOR)  // Fator diário CDI (escala 8)

    // Multiplica e projeta diretamente no alvo de Centavos (BACEN)
    val resCents = principal.*(fatorB3, QScale.CENTS)
    assert(resCents.scale === QScale.CENTS)
    // 50000 * 1.00040168 = 50020.084 -> Truncado para 50020.08
    assert(resCents.toString === "50020.08")
  }

  test("15. [EXPONENCIAL Q128 & PARIDADE COM MATH.EXP] e^0, e^1 e Taxas Diarias de CDI") {
    // 1. exp(0) == 1.0
    val expZero = QDec128.Zero.exp
    assert(expZero.q === 1L)
    assert(expZero.r === 0L)
    assert(expZero.toString === "1.0000000000000000")

    // 2. exp(1.0) == e (2.7182818284590452)
    val expOne = QDec128.One.exp
    assert(expOne.q === 2L)
    assert(expOne.r === 7182818284590452L)
    assert(expOne.toString === "2.7182818284590452")

    // 3. Taxa diaria de CDI: 0.00040168 (10.65% a.a.) -> exp(0.00040168)
    val dailyRate = QDec128.fromString("0.00040168", QScale.INTERNAL)
    val factorExp = dailyRate.exp
    val mathExp   = Math.exp(0.00040168)
    val diff = Math.abs(factorExp.toDouble - mathExp)
    assert(diff < 1e-15, s"Divergência na taxa diária: Q128=${factorExp.toDouble}, Math.exp=$mathExp, diff=$diff")
  }

  test("16. [EXPONENCIAL DE LONGO PRAZO] Fatores Acumulados de 1 a 35 Anos e Resiliência") {
    // 1 ano: ~10% (x = 0.10)
    val oneYear = QDec128.fromString("0.10", QScale.INTERNAL).exp
    assert(Math.abs(oneYear.toDouble - Math.exp(0.10)) < 1e-15)

    // 5 anos: ~60% (x = 0.50)
    val fiveYears = QDec128.fromString("0.50", QScale.INTERNAL).exp
    assert(Math.abs(fiveYears.toDouble - Math.exp(0.50)) < 1e-14)

    // 35 anos alavancado: ~3.5 (fator ~33x)
    val thirtyFiveYears = QDec128.fromString("3.50", QScale.INTERNAL).exp
    val math35          = Math.exp(3.50)
    assert(Math.abs(thirtyFiveYears.toDouble - math35) / math35 < 1e-14)

    // Limites de overflow
    intercept[ArithmeticException] {
      QDec128.fromString("45.0", QScale.INTERNAL).exp
    }
  }

  test("17. [EXPONENCIAL DE NUMEROS NEGATIVOS] Deflacao, Desagio de Spread e Inversao") {
    val negHalf = QDec128.fromString("-0.50", QScale.INTERNAL).exp
    val expHalf = Math.exp(-0.50)
    assert(Math.abs(negHalf.toDouble - expHalf) < 1e-15)

    val negTwo = QDec128.fromString("-2.00", QScale.INTERNAL).exp
    val expTwo = Math.exp(-2.00)
    assert(Math.abs(negTwo.toDouble - expTwo) < 1e-15)

    // Underflow sub-quântico para x <= -38 (deve zerar sem exception)
    val underflow = QDec128.fromString("-40.0", QScale.INTERNAL).exp
    assert(underflow.isZero)
  }

  test("18. [HOMOMORFISMO EXPONENCIAL NO MONOIDE B3] exp(a + b) == exp(a) * exp(b)") {
    val a = QDec128.fromString("0.05", QScale.INTERNAL)
    val b = QDec128.fromString("0.07", QScale.INTERNAL)

    val expSum  = (a + b).exp
    val prodExp = (a.exp * b.exp).rescale(QScale.INTERNAL)

    val diff = Math.abs(expSum.toDouble - prodExp.toDouble)
    assert(diff < 1e-14, s"Violacao de Homomorfismo: exp(a+b)=$expSum, exp(a)*exp(b)=$prodExp, diff=$diff")
  }

  test("19. [QFACTOR64 & VECTOR COLUNAR] expFactor64, expInPlace e log1p") {
    // QFactor64.exp
    val f64Rate = QuimeraCategoricalDecimal.QFactor64.fromDouble(0.00040168)
    val f64Exp  = f64Rate.exp
    assert(Math.abs(f64Exp.toDouble - Math.exp(0.00040168)) < 1e-15)

    // log1p: ln(1 + 0.05) ~ 0.0487901641694320
    val spread = QuimeraCategoricalDecimal.QFactor64.fromDouble(0.05)
    val logSpread = spread.log1p
    assert(Math.abs(logSpread.toDouble - Math.log1p(0.05)) < 1e-14)

    // QDec128ColumnarVector.expInPlace
    val vec = new QDec128ColumnarVector(100, QScale.INTERNAL)
    for (i <- 0 until 100) {
      vec.set(i, 0L, 4016800000000L) // 0.00040168
    }
    vec.expInPlace(0)
    assert(Math.abs(vec.getQDec128(0).toDouble - Math.exp(0.00040168)) < 1e-15)
  }

  test("20. [ZERO HEAP ALLOCATION] Exponencial expFactor64 e expDoubleTo16 com 0 bytes na Heap") {
    val threadMxBean = ManagementFactory.getThreadMXBean.asInstanceOf[ThreadMXBean]
    val threadId = Thread.currentThread().getId

    // Warmup
    var w = 0
    while (w < 20000) {
      QuimeraCategoricalDecimal.expFactor64(4016800000000L)
      QuimeraCategoricalDecimal.expDoubleTo16(0.00040168)
      w += 1
    }

    val bytesBefore = threadMxBean.getThreadAllocatedBytes(threadId)

    val iterations = 1000000
    var j = 0
    var acc = 0L
    while (j < iterations) {
      acc ^= QuimeraCategoricalDecimal.expFactor64(4016800000000L + (j & 1023L))
      j += 1
    }

    val bytesAfter = threadMxBean.getThreadAllocatedBytes(threadId)
    val totalAllocated = bytesAfter - bytesBefore

    assert(acc != 0L)
    assert(totalAllocated == 0L, s"Violacao de Zero Heap na expFactor64: foram alocados $totalAllocated bytes!")
  }

  test("21. [DIVISAO BARE-METAL 128-BY-64 & EXP NEGATIVO ZERO-HEAP] 0 Bytes na Heap para Deflacao e Divisao") {
    val threadMxBean = ManagementFactory.getThreadMXBean.asInstanceOf[ThreadMXBean]
    val threadId = Thread.currentThread().getId

    // Warmup de divisao e exp negativo
    var w = 0
    while (w < 20000) {
      QuimeraCategoricalDecimal.expFactor64(-500000000000000L)
      QuimeraCategoricalDecimal.divFactor64Safe(10004016800000000L, 10512710963760241L)
      w += 1
    }

    val bytesBefore = threadMxBean.getThreadAllocatedBytes(threadId)

    var j = 0
    var acc = 0L
    while (j < 500000) {
      val negRate = -500000000000000L - (j & 1023L)
      val expNeg  = QuimeraCategoricalDecimal.expFactor64(negRate)
      val divRes  = QuimeraCategoricalDecimal.divFactor64Safe(10004016800000000L + (j & 511L), expNeg)
      acc ^= divRes
      j += 1
    }

    val bytesAfter = threadMxBean.getThreadAllocatedBytes(threadId)
    val totalAllocated = bytesAfter - bytesBefore
    assert(acc != 0L)
    assert(totalAllocated == 0L, s"Violacao de Zero Heap em expFactor64 negativo / divFactor64Safe: $totalAllocated bytes!")
  }

  test("22. [TRANSFORMADA BILINEAR DE CAYLEY LOG1P & INVARIANTE NEGATIVA] Convergencia Ampla e Sinais") {
    // 1. Spread negativo (-5%): ln(1 - 0.05) = ln(0.95) ~ -0.05129329438755053
    val negSpread64 = QuimeraCategoricalDecimal.QFactor64.fromDouble(-0.05)
    assert(negSpread64.toQDec128.isNegative, "QFactor64 negativo deve gerar QDec128 negativo canônico")

    val logNeg = negSpread64.log1p
    assert(Math.abs(logNeg.toDouble - Math.log1p(-0.05)) < 1e-15)
    assert(logNeg.toQDec128.isNegative)

    // 2. Taxa alta (+100%, x = 1.0, onde Taylor comum diverge/lento): ln(2) ~ 0.6931471805599453
    val highRate = QDec128.fromString("1.0", QScale.INTERNAL)
    val logHigh  = highRate.log1p
    assert(Math.abs(logHigh.toDouble - Math.log(2.0)) < 1e-15)

    // 3. Vetor colunar com expFactor64InPlace em valor negativo (-0.05) e > 1 (+1.5)
    val vec = new QDec128ColumnarVector(2, QScale.INTERNAL)
    vec.setQDec128(0, QDec128.fromString("-0.05", QScale.INTERNAL))
    vec.setQDec128(1, QDec128.fromString("1.50", QScale.INTERNAL))
    vec.expFactor64InPlace(0)
    vec.expFactor64InPlace(1)
    assert(Math.abs(vec.getQDec128(0).toDouble - Math.exp(-0.05)) < 1e-15)
    assert(Math.abs(vec.getQDec128(1).toDouble - Math.exp(1.50)) < 1e-14)
  }

  test("23. [ARREDONDAMENTO BANCARIO ABNT HALF-EVEN, POW O(LOG N) & FMA] Operadores Financeiros") {
    // 1. ABNT NBR 5891 (Half-Even): 10.125 -> 10.12 (par), 10.135 -> 10.14 (par)
    val evenTie = QDec128.fromString("10.125", 3.toByte)
    val oddTie  = QDec128.fromString("10.135", 3.toByte)
    assert(evenTie.toCentsHalfEven.toString === "10.12")
    assert(oddTie.toCentsHalfEven.toString  === "10.14")
    assert(evenTie.toCentsHalfUp.toString   === "10.13")

    // 2. Exponenciação inteira rápida pow(252) (1 ano de fator diário)
    val dailyFactor = QDec128.fromString("1.00040168", QScale.INTERNAL)
    val annualFactor = dailyFactor.pow(252)
    val expectedAnnual = Math.pow(1.00040168, 252)
    assert(Math.abs(annualFactor.toDouble - expectedAnnual) < 1e-14)

    // 3. Fused Multiply-Add (FMA): principal * fator + ajuste
    val p = QDec128.fromString("1000.00", QScale.CENTS)
    val f = QDec128.fromString("1.10", QScale.CENTS)
    val a = QDec128.fromString("5.50", QScale.CENTS)
    assert(p.fma(f, a).toString === "1105.50")
  }

  test("24. [PARSER RESILIENTE FROMSTRING, FROMDOUBLE NEGATIVO & QINT128 COMPLETO] Hardening") {
    // 1. Notação científica (Double.toString de taxa diária CDI) e vírgula brasileira
    val sci = QDec128.fromString(0.00040168.toString, QScale.INTERNAL)
    assert(sci.toString === "0.0004016800000000")
    val brFormat = QDec128.fromString("1234,56", QScale.CENTS)
    assert(brFormat.toString === "1234.56")
    val dotOnly = QDec128.fromString("-.5", QScale.CENTS)
    assert(dotOnly.toString === "-0.50")

    // 2. fromDouble negativo sem cancelamento catastrófico de mantissa
    val negDouble = QDec128.fromDouble(-0.00040168, QScale.INTERNAL)
    assert(negDouble.toString === "-0.0004016800000000")

    // 3. QInt128 multiplicação, divisão, módulo e shifts de 128-bits
    val bigA = QInt128.fromBigInt(BigInt("10000000000000000000")) // 10^19 (> Long.MaxValue)
    val bigB = QInt128.fromLong(3L)
    val prod = bigA * bigB
    assert(prod.toBigInt === BigInt("30000000000000000000"))
    assert((prod / bigB).toBigInt === BigInt("10000000000000000000"))
    assert(((bigA << 2) >> 2) === bigA)
  }
}
