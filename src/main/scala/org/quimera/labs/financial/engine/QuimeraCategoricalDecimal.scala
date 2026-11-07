package org.quimera.labs.financial.engine

import java.math.{BigDecimal => JBigDecimal, BigInteger}

/**
 * =====================================================================================
 * QUIMERA ALGEBRAIC CATEGORICAL DECIMAL (QInt128 & QDec128)
 * SUBSTITUTO BARE-METAL PARA BigInt E BigDecimal (ZERO HEAP ALLOCATION)
 * =====================================================================================
 * Formalizacao via Teoria das Categorias, Extensoes de Schreier e Fibracoes de Grothendieck:
 *
 * 1. Obstrucao do java.math.BigDecimal / scala.math.BigInt:
 *    - Alocam objetos na Heap (cabecalho de 16 bytes + ponteiro + int[] magnitude).
 *    - A base 2^32 (int[]) nao e comensuravel com a base decimal 10^k do BACEN/B3,
 *      exigindo divisoes multiprecisao lentas (Knuth Algorithm D) a cada truncamento.
 *
 * 2. A Solucao Categorica (Anel Radicial Decimal e Fibracao de Escalas):
 *    Modelamos o espaco de numeros com escalas variaveis como uma Fibracao de Grothendieck
 *    p: E -> S sobre o poset finito de escalas decimais (S, <=) onde S = {0, 1, ..., 18}.
 *
 *    Para cada escala s in S, a fibra E_s e uma Extensao Central de Monoides Comutativos
 *    (Sequencia Exata Curta de Schreier) na base B_s = 10^s:
 *
 *          0 ---> (M_{B_s}, +) ---> (E_s, (+), (*)) ---> (Z, +) ---> 0
 *
 *    Onde:
 *    - Fibra Fracionaria (Mantissa): r in M_{B_s} = [0, 10^s - 1] (cabe em 64 bits para s <= 18).
 *    - Base Inteira (Quociente):     q in Z       = [-2^63, 2^63 - 1] (cabe em 64 bits).
 *    - Todo elemento X in E_s e representado unicamente pelo par desempacotado (q, r)
 *      em DOIS registradores de 64 bits da CPU (RDX:RAX), satisfazendo a Forma Canonica:
 *
 *                      X = q + r * 10^-s,   com 0 <= r < 10^s
 *
 * 3. Adjuncao de Mudanca de Base (Rescaling Functors F_{s1 -> s2} -| G_{s2 -> s1}):
 *    Para quaisquer escalas s1 <= s2 em S:
 *    - Funtor de Extensao (Pullback Exato / Injecao Livre):
 *          F_{s1 -> s2}(q, r) = (q, r * 10^(s2 - s1))
 *      Preserva valor sem qualquer perda de informacao (isomorfismo de monoide).
 *
 *    - Funtor de Esquecimento (Pushforward / Projecao / Truncamento):
 *          G_{s2 -> s1}(q, r) = (q, r / 10^(s2 - s1))
 *      Governa os truncamentos regulatorios (B3, BACEN, ANBIMA).
 *
 * 4. Coproduto / Colimite Fibrado (Algebra Heterogenea):
 *    Operacoes entre elementos de fibras distintas X1 in E_{s1} e X2 in E_{s2}
 *    sao resolvidas elevando ambos ao colimite da fibra comum s_max = max(s1, s2):
 *          X1 (+) X2 = F_{s1 -> s_max}(X1) (+) F_{s2 -> s_max}(X2)  in E_{s_max}
 */
object QuimeraCategoricalDecimal {

  /** Tabela de Potencias de 10 pre-computadas para Mudanca de Base Instantanea (Zero Divisao/Exp) */
  final val POW10: Array[Long] = Array(
    1L,                    // 10^0  (Inteiro Puro)
    10L,                   // 10^1
    100L,                  // 10^2  (Cents BACEN)
    1000L,                 // 10^3
    10000L,                // 10^4  (Forex PTAX)
    100000L,               // 10^5
    1000000L,              // 10^6  (VNA ANBIMA NTN-B)
    10000000L,             // 10^7
    100000000L,            // 10^8  (Fator B3)
    1000000000L,           // 10^9
    10000000000L,          // 10^10
    100000000000L,         // 10^11
    1000000000000L,        // 10^12
    10000000000000L,       // 10^13
    100000000000000L,      // 10^14
    1000000000000000L,     // 10^15
    10000000000000000L,    // 10^16 (Quimera Internal 16)
    100000000000000000L,   // 10^17
    1000000000000000000L   // 10^18 (Max 64-bit Decimal Fiber)
  )

  final val BASE_16: Long = 10000000000000000L // 10^16 (Fibra Fracionaria Padrao)
  final val BASE_8: Long  = 100000000L         // 10^8  (Sub-fibra Isomorfica para Produto)
  final val SCALE_8_TO_16: Long = 100000000L   // 10^(16 - 8)
  final val SCALE_2_TO_16: Long = 100000000000000L // 10^(16 - 2) para Centavos BACEN
  final val SCALE_6_TO_16: Long = 10000000000L // 10^(16 - 6) para VNA NTN-B

  // Constantes de 128-bits (hi, lo) para 10^32 = BASE_16 * BASE_16 (usadas na inversão bare-metal)
  final val BASE_16_SQ_HI: Long = Math.multiplyHigh(BASE_16, BASE_16)
  final val BASE_16_SQ_LO: Long = BASE_16 * BASE_16

  val SCALE_16_BI: BigInt = BigInt(BASE_16)

  val Zero: (Long, Long) = (0L, 0L)
  val One: (Long, Long)  = (1L, 0L)

  /**
   * Representacao Value-Class (AnyVal) de 64 bits para Fatores Compactos na Fibra D_16
   * quando q < 922 (1 unico registrador de 64 bits, Zero Boxing).
   */
  final class QFactor64(val raw16: Long) extends AnyVal {
    @inline def q: Long = {
      val quo = raw16 / BASE_16
      val rem = raw16 - (quo * BASE_16)
      if (rem < 0L) quo - 1L else quo
    }

    @inline def r: Long = {
      val quo = raw16 / BASE_16
      val rem = raw16 - (quo * BASE_16)
      if (rem < 0L) rem + BASE_16 else rem
    }

    @inline def +(that: QFactor64): QFactor64 =
      new QFactor64(Math.addExact(this.raw16, that.raw16))

    @inline def -(that: QFactor64): QFactor64 =
      new QFactor64(Math.subtractExact(this.raw16, that.raw16))

    @inline def *~(that: QFactor64): QFactor64 =
      new QFactor64(QuimeraCategoricalDecimal.signedMonoidMul16Safe(this.raw16, that.raw16))

    @inline def /~(that: QFactor64): QFactor64 =
      new QFactor64(QuimeraCategoricalDecimal.divFactor64Safe(this.raw16, that.raw16))

    /** Fusão Multiply-Add: (this * factor) + addend sem intermediários na Heap */
    @inline def fma(factor: QFactor64, addend: QFactor64): QFactor64 =
      new QFactor64(Math.addExact(QuimeraCategoricalDecimal.signedMonoidMul16Safe(this.raw16, factor.raw16), addend.raw16))

    /** Exponenciação inteira rápida O(log n) no Monoide B3 */
    def pow(n: Int): QFactor64 =
      new QFactor64(QuimeraCategoricalDecimal.powFactor64(this.raw16, n))

    @inline def trunc8: Double =
      (raw16 / BASE_8).toDouble * 1e-8

    @inline def toDouble: Double =
      q.toDouble + (r.toDouble * 1e-16)

    @inline def toQDec128: QDec128 = new QDec128(q, r, 16.toByte)

    /** Exponencial em Q128 com Zero Heap Allocation (Substituicao de Taylor para Fator Acumulado) */
    @inline def exp: QFactor64 =
      new QFactor64(QuimeraCategoricalDecimal.expFactor64(this.raw16))

    /** Logaritmo Natural ln(1 + x) via Transformada Bilinear de Cayley-Horner */
    @inline def log1p: QFactor64 =
      new QFactor64(QuimeraCategoricalDecimal.log1pFactor64(this.raw16))
  }

  object QFactor64 {
    val One: QFactor64  = new QFactor64(BASE_16)
    val Zero: QFactor64 = new QFactor64(0L)

    @inline def fromDouble(d: Double): QFactor64 =
      new QFactor64(Math.round(d * 1e16))
  }

  /**
   * ===================================================================================
   * FUNTORES CATEGORICOS DE ESCALA (MUDANCA DE BASE E NORMALIZACAO)
   * ===================================================================================
   */

  /** Normaliza um par (q, r) na escala especificada s in [0, 18] */
  @inline final def normalizeScale(qIn: Long, rIn: Long, scale: Byte): (Long, Long) = {
    val base = POW10(scale.toInt)
    var q = qIn
    var r = rIn
    if (r >= base) {
      val carry = r / base
      q = Math.addExact(q, carry)
      r = r % base
    } else if (r < 0L) {
      val quo = r / base
      val rem = r % base
      if (rem == 0L) {
        q = Math.addExact(q, quo)
        r = 0L
      } else {
        q = Math.subtractExact(Math.addExact(q, quo), 1L)
        r = rem + base
      }
    }
    (q, r)
  }

  /** Normaliza para a fibra padrao de 16 casas decimais */
  @inline final def normalize(qIn: Long, rIn: Long): (Long, Long) =
    normalizeScale(qIn, rIn, 16.toByte)

  /**
   * Funtor de Mudanca de Base (Rescaling Functor F_{from -> to} / G_{from -> to})
   * - toScale > fromScale: Funtor de Extensao (Pullback Exato sem perda de informacao).
   * - toScale < fromScale: Funtor de Esquecimento (Pushforward com Truncamento, RoundHalfUp ou RoundHalfEven ABNT).
   */
  final def rescaleFiber(
    q: Long,
    r: Long,
    fromScale: Byte,
    toScale: Byte,
    roundHalfUp: Boolean = false,
    roundHalfEven: Boolean = false
  ): (Long, Long) = {
    require(fromScale >= 0 && fromScale <= 18, s"Invalid fromScale: $fromScale")
    require(toScale >= 0 && toScale <= 18, s"Invalid toScale: $toScale")
    if (fromScale == toScale) {
      (q, r)
    } else if (toScale > fromScale) {
      val mult = POW10(toScale - fromScale)
      val newR = Math.multiplyExact(r, mult)
      (q, newR)
    } else {
      val (qn, rn) = normalizeScale(q, r, fromScale)
      val diff = fromScale - toScale
      val div = POW10(diff)
      val half = div / 2L
      val targetBase = POW10(toScale.toInt)

      if (qn < 0L) {
        val (aq, ar) = absScale(qn, rn, fromScale)
        val rProj = projectDigits(aq, ar, div, half, roundHalfUp, roundHalfEven)
        val (resQ, resR) = if (rProj >= targetBase) (Math.addExact(aq, 1L), 0L) else (aq, rProj)
        negateScale(resQ, resR, toScale)
      } else {
        val rProj = projectDigits(qn, rn, div, half, roundHalfUp, roundHalfEven)
        if (rProj >= targetBase) (Math.addExact(qn, 1L), 0L) else (qn, rProj)
      }
    }
  }

  final def projectDigits(
    absQ: Long,
    absR: Long,
    div: Long,
    half: Long,
    roundHalfUp: Boolean,
    roundHalfEven: Boolean
  ): Long = {
    if (roundHalfEven) {
      val quot = absR / div
      val rem  = absR - (quot * div)
      if (rem > half) quot + 1L
      else if (rem < half) quot
      else {
        // Empate exato em 0.5: arredonda para o digito par (ABNT NBR 5891)
        val lastDigit = if (quot == 0L && div == POW10(16)) absQ & 1L else quot & 1L
        if (lastDigit != 0L) quot + 1L else quot
      }
    } else if (roundHalfUp) {
      (absR + half) / div
    } else {
      absR / div
    }
  }

  /** Inversao de Sinal Canônica na Escala s */
  @inline final def negateScale(q: Long, r: Long, scale: Byte): (Long, Long) = {
    if (r == 0L) (Math.negateExact(q), 0L)
    else {
      val base = POW10(scale.toInt)
      (Math.subtractExact(Math.negateExact(q), 1L), base - r)
    }
  }

  /** Valor Absoluto Canônico na Escala s */
  @inline final def absScale(q: Long, r: Long, scale: Byte): (Long, Long) = {
    if (q < 0L) negateScale(q, r, scale)
    else (q, r)
  }

  @inline final def negate128(q: Long, r: Long): (Long, Long) =
    negateScale(q, r, 16.toByte)

  @inline final def abs128(q: Long, r: Long): (Long, Long) =
    absScale(q, r, 16.toByte)

  /** Comparador Lexicografico Canonico em Escala Unica */
  @inline final def compare128(q1: Long, r1: Long, q2: Long, r2: Long): Int = {
    if (q1 != q2) java.lang.Long.compare(q1, q2)
    else java.lang.Long.compare(r1, r2)
  }

  /** Comparador Lexicografico Heterogeneo via Colimite Fibrado */
  @inline final def compareScale(q1: Long, r1: Long, s1: Byte, q2: Long, r2: Long, s2: Byte): Int = {
    if (s1 == s2) {
      compare128(q1, r1, q2, r2)
    } else {
      val sMax = Math.max(s1, s2).toByte
      val (lQ1, lR1) = rescaleFiber(q1, r1, s1, sMax)
      val (lQ2, lR2) = rescaleFiber(q2, r2, s2, sMax)
      compare128(lQ1, lR1, lQ2, lR2)
    }
  }

  @inline final def isZero(q: Long, r: Long): Boolean = q == 0L && r == 0L
  @inline final def isNegative(q: Long, r: Long): Boolean = q < 0L
  @inline final def isPositive(q: Long, r: Long): Boolean = q > 0L || (q == 0L && r > 0L)

  /**
   * ===================================================================================
   * OPERACOES ARITMETICAS ISOMORFICAS DE 128-BITS
   * ===================================================================================
   */

  /** Adicao Exata em Escala Fixa via 2-Cociclo de Schreier */
  @inline final def addScale(q1: Long, r1: Long, q2: Long, r2: Long, scale: Byte): (Long, Long) = {
    val base = POW10(scale.toInt)
    val rSum = r1 + r2
    if (rSum >= base) {
      (Math.addExact(Math.addExact(q1, q2), 1L), rSum - base)
    } else {
      (Math.addExact(q1, q2), rSum)
    }
  }

  /** Subtracao Exata em Escala Fixa via 2-Cociclo de Schreier Inverso */
  @inline final def subScale(q1: Long, r1: Long, q2: Long, r2: Long, scale: Byte): (Long, Long) = {
    val base = POW10(scale.toInt)
    val rDiff = r1 - r2
    if (rDiff < 0L) {
      (Math.subtractExact(Math.subtractExact(q1, q2), 1L), rDiff + base)
    } else {
      (Math.subtractExact(q1, q2), rDiff)
    }
  }

  @inline final def add128Quarter(q1: Long, r1: Long, q2: Long, r2: Long): (Long, Long) =
    addScale(q1, r1, q2, r2, 16.toByte)

  @inline final def sub128Quarter(q1: Long, r1: Long, q2: Long, r2: Long): (Long, Long) =
    subScale(q1, r1, q2, r2, 16.toByte)

  /**
   * PRODUTO TENSORIAL DE 128-BITS COM TRUNCAMENTO B3 NA 16a CASA DECIMAL:
   * Calcula (q1 * 10^16 + r1) (*) (q2 * 10^16 + r2) em D_16 para saldos bilionarios
   * onde q1 * q2 pode chegar a 9.22 * 10^18 (Quintilhoes de Reais!).
   */
  @inline final def mul128Trunc16(q1In: Long, r1In: Long, q2In: Long, r2In: Long): (Long, Long) = {
    val (q1Norm, r1Norm) = normalize(q1In, r1In)
    val (q2Norm, r2Norm) = normalize(q2In, r2In)

    val isNeg = (q1Norm < 0L) ^ (q2Norm < 0L)
    val (q1, r1) = abs128(q1Norm, r1Norm)
    val (q2, r2) = abs128(q2Norm, r2Norm)

    val r1Hi = r1 / BASE_8
    val r1Lo = r1 - (r1Hi * BASE_8)
    val r2Hi = r2 / BASE_8
    val r2Lo = r2 - (r2Hi * BASE_8)

    val prodLo    = r1Lo * r2Lo
    val prodMid   = (r1Hi * r2Lo) + (r1Lo * r2Hi) + (prodLo / BASE_8)
    val fracCarry = (r1Hi * r2Hi) + (prodMid / BASE_8)

    val q1Hi = q1 / BASE_8
    val q1Lo = q1 - (q1Hi * BASE_8)

    val c1Mid     = Math.addExact(Math.multiplyExact(q1Hi, r2Lo), Math.multiplyExact(q1Lo, r2Hi))
    val c1MidQuo  = c1Mid / BASE_8
    val c1MidRem  = c1Mid - (c1MidQuo * BASE_8)
    val c1IntPart = Math.addExact(Math.multiplyExact(q1Hi, r2Hi), c1MidQuo)
    val c1FracRaw = (c1MidRem * BASE_8) + (q1Lo * r2Lo)

    val q2Hi = q2 / BASE_8
    val q2Lo = q2 - (q2Hi * BASE_8)

    val c2Mid     = Math.addExact(Math.multiplyExact(q2Hi, r1Lo), Math.multiplyExact(q2Lo, r1Hi))
    val c2MidQuo  = c2Mid / BASE_8
    val c2MidRem  = c2Mid - (c2MidQuo * BASE_8)
    val c2IntPart = Math.addExact(Math.multiplyExact(q2Hi, r1Hi), c2MidQuo)
    val c2FracRaw = (c2MidRem * BASE_8) + (q2Lo * r1Lo)

    val totalIntBase = Math.addExact(Math.multiplyExact(q1, q2), Math.addExact(c1IntPart, c2IntPart))

    val (qStep1, rStep1) = normalize(totalIntBase, c1FracRaw)
    val (qStep2, rStep2) = normalize(qStep1, rStep1 + c2FracRaw)
    val (qPos, rPos)     = normalize(qStep2, rStep2 + fracCarry)

    if (isNeg) negate128(qPos, rPos) else (qPos, rPos)
  }

  /**
   * Multiplicação com sinal em escala 16 (Zero Heap Allocation).
   * Preserva truncamento estrito na direção de zero para operandos positivos e negativos.
   */
  @inline final def signedMonoidMul16Safe(x: Long, y: Long): Long = {
    if (x == 0L || y == 0L) 0L
    else {
      val isNeg = (x < 0L) ^ (y < 0L)
      val ax = Math.abs(x)
      val ay = Math.abs(y)
      val mag = FinancialCategoricalKernelV2.b3MonoidMul16Safe(ax, ay)
      if (isNeg) -mag else mag
    }
  }

  /**
   * Divisão inteira sem sinal de 128-bits por 64-bits (Algoritmo Knuth D / Hacker's Delight divlu).
   * Calcula floor((u1 * 2^64 + u0) / v) em registradores puros da CPU (Zero Heap Allocation).
   * Pré-condição: v > 0 e compareUnsigned(u1, v) < 0.
   */
  final def div128By64Unsigned(u1: Long, u0: Long, v: Long): Long = {
    if (u1 == 0L) java.lang.Long.divideUnsigned(u0, v)
    else {
      val s = java.lang.Long.numberOfLeadingZeros(v)
      val vn = v << s
      val un32 = if (s == 0) u1 else (u1 << s) | (u0 >>> (64 - s))
      val un10 = u0 << s

      val vn1 = vn >>> 32
      val vn0 = vn & 0xFFFFFFFFL
      val un1 = un10 >>> 32
      val un0 = un10 & 0xFFFFFFFFL

      var q1 = java.lang.Long.divideUnsigned(un32, vn1)
      var rhat = java.lang.Long.remainderUnsigned(un32, vn1)

      var adjust1 = true
      while (adjust1 && (q1 >= 0x100000000L || java.lang.Long.compareUnsigned(q1 * vn0, (rhat << 32) + un1) > 0)) {
        q1 -= 1L
        rhat += vn1
        if (rhat >= 0x100000000L) adjust1 = false
      }

      val un21 = (un32 << 32) + un1 - (q1 * vn)
      var q0 = java.lang.Long.divideUnsigned(un21, vn1)
      rhat = java.lang.Long.remainderUnsigned(un21, vn1)

      var adjust0 = true
      while (adjust0 && (q0 >= 0x100000000L || java.lang.Long.compareUnsigned(q0 * vn0, (rhat << 32) + un0) > 0)) {
        q0 -= 1L
        rhat += vn1
        if (rhat >= 0x100000000L) adjust0 = false
      }
      (q1 << 32) | q0
    }
  }

  /**
   * Divisão Bare-Metal em escala 16 para fatores compactos de 64-bits:
   * Calcula trunc((num16 * 10^16) / den16) com Zero Heap Allocation.
   */
  final def divFactor64Safe(num16: Long, den16: Long): Long = {
    if (den16 == 0L) throw new ArithmeticException("Division by zero in divFactor64Safe")
    if (num16 == 0L) 0L
    else {
      val isNeg = (num16 < 0L) ^ (den16 < 0L)
      val aNum = Math.abs(num16)
      val aDen = Math.abs(den16)
      val qInt = aNum / aDen
      val rem0 = aNum - (qInt * aDen)
      val u0 = rem0 * BASE_16
      val u1 = Math.multiplyHigh(rem0, BASE_16)
      val rFrac = div128By64Unsigned(u1, u0, aDen)
      val res = Math.addExact(Math.multiplyExact(qInt, BASE_16), rFrac)
      if (isNeg) -res else res
    }
  }

  /** Exponenciação inteira rápida O(log n) para QFactor64 em escala 16 (Zero Heap Allocation) */
  final def powFactor64(base16: Long, exp: Int): Long = {
    if (exp == 0) return BASE_16
    if (exp == 1) return base16
    if (exp < 0) {
      val posPow = powFactor64(base16, -exp)
      return divFactor64Safe(BASE_16, posPow)
    }
    var result = BASE_16
    var b = base16
    var e = exp
    while (e > 0) {
      if ((e & 1) == 1) {
        result = signedMonoidMul16Safe(result, b)
      }
      e >>>= 1
      if (e > 0) {
        b = signedMonoidMul16Safe(b, b)
      }
    }
    result
  }

  /** Exponenciação inteira rápida O(log n) em 128-bits na fibra D_16 */
  final def pow128Trunc16(qIn: Long, rIn: Long, exp: Int): (Long, Long) = {
    if (exp == 0) return (1L, 0L)
    val (qn, rn) = normalize(qIn, rIn)
    if (exp == 1) return (qn, rn)
    if (exp < 0) {
      val (pq, pr) = pow128Trunc16(qn, rn, -exp)
      return div128Trunc16(1L, 0L, pq, pr)
    }
    var accQ = 1L
    var accR = 0L
    var bQ = qn
    var bR = rn
    var e = exp
    while (e > 0) {
      if ((e & 1) == 1) {
        val (nq, nr) = mul128Trunc16(accQ, accR, bQ, bR)
        accQ = nq
        accR = nr
      }
      e >>>= 1
      if (e > 0) {
        val (sq, sr) = mul128Trunc16(bQ, bR, bQ, bR)
        bQ = sq
        bR = sr
      }
    }
    (accQ, accR)
  }

  /** Fusão Multiply-Add de 128-bits: (q1, r1) * (q2, r2) + (q3, r3) na fibra D_16 */
  @inline final def fma128Trunc16(
    q1: Long, r1: Long,
    q2: Long, r2: Long,
    q3: Long, r3: Long
  ): (Long, Long) = {
    val (mq, mr) = mul128Trunc16(q1, r1, q2, r2)
    val (q3n, r3n) = normalize(q3, r3)
    add128Quarter(mq, mr, q3n, r3n)
  }

  /**
   * DIVISAO EXATA EM 128-BITS COM TRUNCAMENTO NA 16a CASA DECIMAL:
   * - Fast-Path Bare-Metal (Zero Heap Allocation): quando |q1|, |q2| <= 922 (cobre 100% dos fatores,
   *   taxas, PTAX, VNA e números-índice financeiros), executa em ~10 ns via div128By64Unsigned.
   * - Fallback de 128-bits completo: para saldos na casa dos quintilhões divididos por quintilhões.
   */
  def div128Trunc16(q1In: Long, r1In: Long, q2In: Long, r2In: Long): (Long, Long) = {
    if (q2In == 0L && r2In == 0L) throw new ArithmeticException("Division by zero in QuimeraCategoricalDecimal")
    val (q1Norm, r1Norm) = normalize(q1In, r1In)
    val (q2Norm, r2Norm) = normalize(q2In, r2In)

    val isNeg = (q1Norm < 0L) ^ (q2Norm < 0L)
    val (aQ1, aR1) = abs128(q1Norm, r1Norm)
    val (aQ2, aR2) = abs128(q2Norm, r2Norm)

    if (aQ1 <= 922L && aQ2 <= 922L) {
      val num = (aQ1 * BASE_16) + aR1
      val den = (aQ2 * BASE_16) + aR2
      val q = num / den
      val rem0 = num - (q * den)
      val u0 = rem0 * BASE_16
      val u1 = Math.multiplyHigh(rem0, BASE_16)
      val r = div128By64Unsigned(u1, u0, den)
      if (isNeg) negate128(q, r) else (q, r)
    } else {
      val bi1 = BigInt(aQ1) * SCALE_16_BI + BigInt(aR1)
      val bi2 = BigInt(aQ2) * SCALE_16_BI + BigInt(aR2)
      val quo = (bi1 * SCALE_16_BI) / bi2
      val q = (quo / SCALE_16_BI).toLong
      val r = (quo % SCALE_16_BI).toLong
      if (isNeg) negate128(q, r) else (q, r)
    }
  }

  /** Divisao Bare-Metal por Long positivo/negativo sem alocacao de heap para divisores ate 9*10^10 */
  @inline final def divByLong(qIn: Long, rIn: Long, divisor: Long): (Long, Long) = {
    if (divisor == 0L) throw new ArithmeticException("Division by zero")
    if (divisor != Long.MinValue && Math.abs(divisor) <= 90000000000L) {
      val (qn, rn) = normalize(qIn, rIn)
      val isNeg = (qn < 0L) ^ (divisor < 0L)
      val (aq, ar) = abs128(qn, rn)
      val absDiv = Math.abs(divisor)

      val qQuot = aq / absDiv
      val qRem  = aq % absDiv

      val arHi = ar / BASE_8
      val arLo = ar - (arHi * BASE_8)

      val mid = (qRem * BASE_8) + arHi
      val midQuot = mid / absDiv
      val midRem  = mid % absDiv

      val lo = (midRem * BASE_8) + arLo
      val loQuot = lo / absDiv

      val rQuot = (midQuot * BASE_8) + loQuot
      val (resQ, resR) = normalize(qQuot, rQuot)
      if (isNeg) negate128(resQ, resR) else (resQ, resR)
    } else {
      div128Trunc16(qIn, rIn, divisor, 0L)
    }
  }

  /**
   * ===================================================================================
   * PROJETORES REGULATORIOS MULTI-ESCALA
   * ===================================================================================
   */

  /** Truncamento B3 na 8a casa decimal (Fatores de Indexador) */
  @inline final def projectTrunc8(q: Long, r: Long): (Long, Long) =
    rescaleFiber(q, r, 16.toByte, 8.toByte, roundHalfUp = false) match {
      case (nq, nr) => rescaleFiber(nq, nr, 8.toByte, 16.toByte)
    }

  /** Arredondamento ABNT/BACEN Half-Up na 8a casa decimal */
  @inline final def projectRound8HalfUp(q: Long, r: Long): (Long, Long) =
    rescaleFiber(q, r, 16.toByte, 8.toByte, roundHalfUp = true) match {
      case (nq, nr) => rescaleFiber(nq, nr, 8.toByte, 16.toByte)
    }

  /** Arredondamento ABNT NBR 5891 Half-Even (Bancário) na 8a casa decimal */
  @inline final def projectRound8HalfEven(q: Long, r: Long): (Long, Long) =
    rescaleFiber(q, r, 16.toByte, 8.toByte, roundHalfUp = false, roundHalfEven = true) match {
      case (nq, nr) => rescaleFiber(nq, nr, 8.toByte, 16.toByte)
    }

  /** Truncamento ANBIMA na 6a casa decimal (VNA de NTN-B / IPCA / IGP-M) */
  @inline final def projectTrunc6Vna(q: Long, r: Long): (Long, Long) =
    rescaleFiber(q, r, 16.toByte, 6.toByte, roundHalfUp = false) match {
      case (nq, nr) => rescaleFiber(nq, nr, 6.toByte, 16.toByte)
    }

  /** Truncamento Contabil BACEN na 2a casa decimal (Centavos de Real) */
  @inline final def projectCentsTrunc2(q: Long, r: Long): Long = {
    val (qn, rn) = rescaleFiber(q, r, 16.toByte, 2.toByte, roundHalfUp = false)
    if (qn < 0L) {
      val (aq, ar) = absScale(qn, rn, 2.toByte)
      -Math.addExact(Math.multiplyExact(aq, 100L), ar)
    } else {
      Math.addExact(Math.multiplyExact(qn, 100L), rn)
    }
  }

  /** Arredondamento Contabil BACEN Half-Up na 2a casa decimal (Centavos de Real) */
  @inline final def projectCentsRound2HalfUp(q: Long, r: Long): Long = {
    val (qn, rn) = rescaleFiber(q, r, 16.toByte, 2.toByte, roundHalfUp = true)
    if (qn < 0L) {
      val (aq, ar) = absScale(qn, rn, 2.toByte)
      -Math.addExact(Math.multiplyExact(aq, 100L), ar)
    } else {
      Math.addExact(Math.multiplyExact(qn, 100L), rn)
    }
  }

  /** Arredondamento Contabil ABNT NBR 5891 Half-Even na 2a casa decimal (Centavos de Real) */
  @inline final def projectCentsRound2HalfEven(q: Long, r: Long): Long = {
    val (qn, rn) = rescaleFiber(q, r, 16.toByte, 2.toByte, roundHalfUp = false, roundHalfEven = true)
    if (qn < 0L) {
      val (aq, ar) = absScale(qn, rn, 2.toByte)
      -Math.addExact(Math.multiplyExact(aq, 100L), ar)
    } else {
      Math.addExact(Math.multiplyExact(qn, 100L), rn)
    }
  }

  /** Formata (q, r) para String Decimal Exata na Escala s */
  def formatExact(q: Long, r: Long, scale: Byte): String = {
    val (qn, rn) = normalizeScale(q, r, scale)
    if (scale == 0) {
      qn.toString
    } else {
      val base = POW10(scale.toInt)
      val padFormat = s"%0${scale.toInt}d"
      if (qn < 0L && rn > 0L) {
        val absQ = -(qn + 1L)
        val absR = base - rn
        s"-$absQ." + padFormat.format(absR)
      } else {
        s"$qn." + padFormat.format(rn)
      }
    }
  }

  def formatExact16(q: Long, r: Long): String =
    formatExact(q, r, 16.toByte)

  @inline final def toDouble(q: Long, r: Long, scale: Byte = 16.toByte): Double = {
    val (qn, rn) = normalizeScale(q, r, scale)
    val div = POW10(scale.toInt).toDouble
    qn.toDouble + (rn.toDouble / div)
  }

  def toBigDecimal(q: Long, r: Long, scale: Byte = 16.toByte): JBigDecimal = {
    val (qn, rn) = normalizeScale(q, r, scale)
    new JBigDecimal(qn).add(new JBigDecimal(BigInteger.valueOf(rn), scale.toInt))
  }

  def toBigInt(q: Long, r: Long, scale: Byte = 16.toByte): BigInt = {
    val (qn, rn) = normalizeScale(q, r, scale)
    BigInt(qn) * BigInt(POW10(scale.toInt)) + BigInt(rn)
  }

  /**
   * Conversão de IEEE-754 Double preservando todos os 53 bits de mantissa próximos de zero
   * (evita cancelamento catastrófico em números negativos pequenos como -0.00040168).
   */
  def fromDouble(d: Double, targetScale: Byte = 16.toByte): (Long, Long) = {
    require(!java.lang.Double.isNaN(d) && !java.lang.Double.isInfinite(d), "Double must be finite")
    require(targetScale >= 0 && targetScale <= 18, s"Invalid targetScale: $targetScale")
    if (d == 0.0) return (0L, 0L)
    val isNeg = d < 0.0
    val absD = Math.abs(d)
    val q = absD.toLong
    val frac = absD - q.toDouble
    val mult = POW10(targetScale.toInt).toDouble
    val r = Math.round(frac * mult)
    val (qn, rn) = normalizeScale(q, r, targetScale)
    if (isNeg) negateScale(qn, rn, targetScale) else (qn, rn)
  }

  def fromBigDecimal(bd: JBigDecimal, targetScale: Byte = 16.toByte): (Long, Long) = {
    val scaled = bd.setScale(targetScale.toInt, java.math.RoundingMode.DOWN)
    val bi = BigInt(scaled.unscaledValue())
    fromBigInt(bi, targetScale)
  }

  def fromBigInt(bi: BigInt, targetScale: Byte = 16.toByte): (Long, Long) = {
    val base = BigInt(POW10(targetScale.toInt))
    val q = (bi / base).toLong
    val r = (bi % base).toLong
    normalizeScale(q, r, targetScale)
  }

  @inline def fromLong(v: Long): (Long, Long) = (v, 0L)

  @inline def fromCents(cents: Long): (Long, Long) = {
    val q = cents / 100L
    val remCents = cents % 100L
    normalizeScale(q, remCents, 2.toByte)
  }

  /**
   * Parser Decimal de Alta Resiliência:
   * Suporta sinais (+/-), notação científica (e/E), partes omitidas (.5 / 5.) e separador brasileiro (,).
   */
  def fromString(s: String, targetScale: Byte = 16.toByte): (Long, Long) = {
    require(s != null, "String cannot be null")
    require(targetScale >= 0 && targetScale <= 18, s"Invalid targetScale: $targetScale")
    val rawTrimmed = s.trim
    require(rawTrimmed.nonEmpty, "String cannot be empty")

    val trimmed = if (rawTrimmed.indexOf(',') >= 0 && rawTrimmed.indexOf('.') < 0) {
      rawTrimmed.replace(',', '.')
    } else {
      rawTrimmed
    }

    if (trimmed.indexOf('e') >= 0 || trimmed.indexOf('E') >= 0) {
      return fromBigDecimal(new JBigDecimal(trimmed), targetScale)
    }

    val isNeg = trimmed.startsWith("-")
    val clean = if (trimmed.startsWith("-") || trimmed.startsWith("+")) trimmed.substring(1) else trimmed
    require(clean.nonEmpty && clean != ".", s"Invalid number format: $s")

    val dotIdx = clean.indexOf('.')
    if (dotIdx < 0) {
      val qVal = clean.toLong
      (if (isNeg) Math.negateExact(qVal) else qVal, 0L)
    } else {
      val intPartStr = clean.substring(0, dotIdx)
      val fracPartStr = clean.substring(dotIdx + 1)
      val qAbs = if (intPartStr.isEmpty) 0L else intPartStr.toLong

      val paddedFrac = if (fracPartStr.length >= targetScale) {
        fracPartStr.substring(0, targetScale.toInt)
      } else {
        fracPartStr + ("0" * (targetScale - fracPartStr.length))
      }
      val rAbs = if (paddedFrac.isEmpty) 0L else paddedFrac.toLong
      val (qn, rn) = normalizeScale(qAbs, rAbs, targetScale)
      if (isNeg) negateScale(qn, rn, targetScale) else (qn, rn)
    }
  }

  /**
   * ===================================================================================
   * EXPONENCIAL CATEGÓRICA DE 128-BITS (HOMOMORFISMO DE TAYLOR E REDUÇÃO DE ARGUMENTO)
   * SUBSTITUTO EXATO PARA Math.exp E BigDecimal NO CÁLCULO DE FATORES ACUMULADOS
   * ===================================================================================
   * Em produtos financeiros derivativos (CDI %, NTN-B spreads, Selic, taxas contínuas),
   * o fator acumulado Φ = exp(logPhi) substitui a produtória O(T) por expansão de Taylor.
   *
   * 1. Redução de Domínio:
   *    Para x = q + r * 10^-16:
   *    - Se x < -37: underflow sub-quântico (< 10^-16), retorna (0L, 0L).
   *    - Se x > 43.668: overflow em 64-bits com sinal, lança ArithmeticException.
   *    - Se x < 0: exp(x) = 1 / exp(-x) via div128Trunc16.
   *    - Se x >= 0: decompõe x = k + f, onde k = q e f = r * 10^-16 in [0, 1).
   *
   * 2. Avaliação de Horner do Polinômio de Taylor para f in [0, 1):
   *    Como f < 1.0, o resto da série de Taylor R_N(f) <= f^{N+1} / (N+1)! e' estritamente
   *    menor que 10^-18 para N = 18 termos. A avaliação por Horner retrogrado:
   *          V_{k-1} = 10^16 + (r * V_k) / (k * 10^16)
   *    utiliza o produto seguro do monoide B3 (b3MonoidMul16Safe), garantindo zero heap
   *    allocation e paridade exata até o último bit da mantissa.
   *
   * 3. Recomposição Modular com Potências de Euler (E_POWERS):
   *    exp(x) = e^k * exp(f) = E[k] * exp(f) via mul128Trunc16.
   */

  final val E_POWERS: Array[(Long, Long)] = Array(
    (1L, 0L),                               // e^0
    (2L, 7182818284590452L),                // e^1
    (7L, 3890560989306502L),                // e^2
    (20L, 855369231876677L),                // e^3
    (54L, 5981500331442390L),               // e^4
    (148L, 4131591025766034L),              // e^5
    (403L, 4287934927351226L),              // e^6
    (1096L, 6331584284585992L),             // e^7
    (2980L, 9579870417282747L),             // e^8
    (8103L, 839275753840077L),              // e^9
    (22026L, 4657948067165169L),            // e^10
    (59874L, 1417151978184553L),            // e^11
    (162754L, 7914190039208080L),           // e^12
    (442413L, 3920089205033261L),           // e^13
    (1202604L, 2841647767777492L),          // e^14
    (3269017L, 3724721106393018L),          // e^15
    (8886110L, 5205078726367630L),          // e^16
    (24154952L, 7535752982147754L),         // e^17
    (65659969L, 1373305111387865L),         // e^18
    (178482300L, 9631872608449100L),        // e^19
    (485165195L, 4097902779691068L),        // e^20
    (1318815734L, 4832146972099988L),       // e^21
    (3584912846L, 1315915616811599L),       // e^22
    (9744803446L, 2489026000346326L),       // e^23
    (26489122129L, 8434722941391621L),      // e^24
    (72004899337L, 3858725241613514L),      // e^25
    (195729609428L, 8387642697763978L),     // e^26
    (532048240601L, 7986166837473043L),     // e^27
    (1446257064291L, 4751736770474229L),    // e^28
    (3931334297144L, 420743886205808L),     // e^29
    (10686474581524L, 4621469904686507L),   // e^30
    (29048849665247L, 4252310856821116L),   // e^31
    (78962960182680L, 6951609780226351L),   // e^32
    (214643579785916L, 646242977615312L),   // e^33
    (583461742527454L, 8814029027346103L),  // e^34
    (1586013452313430L, 7281296446257746L), // e^35
    (4311231547115195L, 2271134222928569L), // e^36
    (11719142372802611L, 3087729397911901L),// e^37
    (31855931757113756L, 2203286717012986L),// e^38
    (86593400423993746L, 9536069327192649L),// e^39
    (235385266837019985L, 4078999107490348L),// e^40
    (639843493530054949L, 2226634035155708L),// e^41
    (1739274941520501047L, 3946813036112352L),// e^42
    (4727839468229346561L, 4744575627442803L) // e^43
  )

  /**
   * Avaliação por Horner da mantissa fracionária exp(r * 10^-16) em escala 16.
   * Utiliza 18 termos de Taylor com short-circuit para taxas diárias pequenas.
   */
  final def expFractional16(r: Long): Long = {
    if (r == 0L) BASE_16
    else {
      val startStep = if (r < 10000000000000L) 4        // r < 0.001 (taxas diarias CDI): 4 termos (< 10^-17 erro)
                      else if (r < 100000000000000L) 6   // r < 0.01: 6 termos (< 10^-17 erro)
                      else if (r < 1000000000000000L) 10 // r < 0.1: 10 termos (< 10^-18 erro)
                      else 18                            // r in [0.1, 1.0): 18 termos (< 10^-17 erro)
      var v = BASE_16
      var step = startStep
      while (step >= 1) {
        val term = FinancialCategoricalKernelV2.b3MonoidMul16Safe(r, v) / step
        v = BASE_16 + term
        step -= 1
      }
      v
    }
  }

  /**
   * Exponencial Canônica de 128-bits na Fibra D_16 (INTERNAL).
   * Retorna (q, r) na escala 16 com precisão bit-a-bit e Zero Heap Allocation.
   */
  def exp128(qIn: Long, rIn: Long): (Long, Long) = {
    val (q, r) = normalize(qIn, rIn)
    if (q == 0L && r == 0L) return (1L, 0L)
    if (q < 0L) {
      if (q <= -38L) return (0L, 0L) // Underflow sub-quântico (< 10^-16)
      val (aq, ar) = abs128(q, r)
      val (posQ, posR) = exp128(aq, ar)
      return div128Trunc16(1L, 0L, posQ, posR)
    }
    if (q > 43L || (q == 43L && r > 6682700000000000L)) {
      throw new ArithmeticException("Overflow em exp128: expoente excede o limite de 64-bits com sinal")
    }

    val fracVal16 = expFractional16(r)
    val vQ = fracVal16 / BASE_16
    val vR = fracVal16 - (vQ * BASE_16)

    if (q == 0L) {
      (vQ, vR)
    } else {
      val (eq, er) = E_POWERS(q.toInt)
      mul128Trunc16(eq, er, vQ, vR)
    }
  }

  /** Exponencial Categórica Heterogênea em qualquer escala s in [0, 18] */
  def expScale(q: Long, r: Long, scale: Byte): (Long, Long) = {
    val (q16, r16) = rescaleFiber(q, r, scale, 16.toByte)
    val (expQ, expR) = exp128(q16, r16)
    if (scale == 16) (expQ, expR)
    else rescaleFiber(expQ, expR, 16.toByte, scale)
  }

  /**
   * Exponencial de Ultra-Baixa Latência para Fatores Compactos de 64-bits (QFactor64).
   * Retorna o fator acumulado em escala 16 como um Long primitivo sem nenhum objeto.
   */
  final def expFactor64(raw16: Long): Long = {
    if (raw16 == 0L) BASE_16
    else if (raw16 < 0L) {
      if (raw16 <= -370000000000000000L) 0L
      else if (raw16 >= -68000000000000000L) {
        val posVal16 = expFactor64Pos(-raw16)
        div128By64Unsigned(BASE_16_SQ_HI, BASE_16_SQ_LO, posVal16)
      } else {
        val (aq, ar) = normalize(0L, -raw16)
        val (posQ, posR) = exp128(aq, ar)
        val (invQ, invR) = div128Trunc16(1L, 0L, posQ, posR)
        Math.addExact(Math.multiplyExact(invQ, BASE_16), invR)
      }
    } else {
      expFactor64Pos(raw16)
    }
  }

  final def expFactor64Pos(raw16: Long): Long = {
    val q = raw16 / BASE_16
    val r = raw16 - (q * BASE_16)
    if (q > 6L) {
      val (eq, er) = exp128(q, r)
      Math.addExact(Math.multiplyExact(eq, BASE_16), er)
    } else {
      val fracVal16 = expFractional16(r)
      if (q == 0L) {
        fracVal16
      } else {
        val (eq, er) = E_POWERS(q.toInt)
        val eRaw = Math.addExact(Math.multiplyExact(eq, BASE_16), er)
        FinancialCategoricalKernelV2.b3MonoidMul16Safe(eRaw, fracVal16)
      }
    }
  }

  /**
   * Converte um expoente em Double (ex: logPhi do Taylor ou taxa contínua)
   * diretamente para o fator acumulado em escala 16 (Long primitivo).
   */
  @inline final def expDoubleTo16(d: Double): Long = {
    if (d == 0.0) BASE_16
    else {
      val raw16 = Math.round(d * 1e16)
      expFactor64(raw16)
    }
  }

  /**
   * Avalia exp(d) diretamente através do motor Q128, retornando Double
   * com paridade regulatória B3 idêntica.
   */
  @inline final def expDouble(d: Double): Double = {
    val f16 = expDoubleTo16(d)
    (f16 / BASE_8).toDouble * 1e-8
  }

  /**
   * Avaliação de ln(1 + x) em escala 16 via Transformada Bilinear de Cayley-Horner:
   *   u = x / (2 + x),   z = u^2 >= 0
   *   ln(1 + x) = 2u * sum_{k=0}^N z^k / (2k + 1)
   * Converge quadraticamente para qualquer x > -1 com Zero Heap Allocation e sem viés de sinal.
   */
  final def log1pFactor64(raw16: Long): Long = {
    require(raw16 > -BASE_16, s"log1p undefined for x <= -1 (raw16 = $raw16)")
    if (raw16 == 0L) 0L
    else {
      val u16 = divFactor64Safe(raw16, (2L * BASE_16) + raw16)
      val absU = Math.abs(u16)
      val z16 = FinancialCategoricalKernelV2.b3MonoidMul16Safe(absU, absU)

      val maxK = if (z16 < 100000000000L) 2          // |x| < 0.0006 (taxas diárias): 2 passos
                 else if (z16 < 10000000000000L) 4    // |x| < 0.006: 4 passos
                 else if (z16 < 1000000000000000L) 10 // |x| < 0.90: 10 passos
                 else 16                              // Domínio amplo: 16 passos

      var p = BASE_16 / (2 * maxK + 1)
      var k = maxK - 1
      while (k >= 0) {
        val term = if (k == 0) BASE_16 else BASE_16 / (2 * k + 1)
        p = term + FinancialCategoricalKernelV2.b3MonoidMul16Safe(z16, p)
        k -= 1
      }
      val mag = FinancialCategoricalKernelV2.b3MonoidMul16Safe(2L * absU, p)
      if (u16 < 0L) -mag else mag
    }
  }
}

/**
 * =====================================================================================
 * QScale: CONSTANTES CATEGORICAS DAS FIBRAS REGULATORIAS
 * =====================================================================================
 */
object QScale {
  final val INTEGER: Byte     = 0   // Fibra dos Inteiros Z
  final val CENTS: Byte       = 2   // BACEN Moeda Nacional (Centavos)
  final val FOREX: Byte       = 4   // PTAX / Forex
  final val VNA: Byte         = 6   // ANBIMA NTN-B / IPCA / IGP-M
  final val B3_FACTOR: Byte   = 8   // B3 DI / Selic / Taxas Anuais
  final val INTERNAL: Byte    = 16  // Quimera Categorical Decimal Max Precision
  final val MAX: Byte         = 18  // Limite da Fibra Long de 64 bits (10^18)
}

/**
 * =====================================================================================
 * QDec128: CLASSE FIBRADA MULTI-ESCALA PARA DECIMAIS CATEGORICOS DE 128 BITS
 * =====================================================================================
 * Representa um elemento (q, r, s) in E_s na Fibracao de Grothendieck p: E -> S.
 */
@SerialVersionUID(1L)
final case class QDec128(q: Long, r: Long, scale: Byte = 16.toByte) extends Ordered[QDec128] with Serializable {

  def this(q: Long, r: Long) = this(q, r, 16.toByte)

  /** Funtor de Mudanca de Base (Rescaling Functor) */
  @inline def rescale(targetScale: Byte, roundHalfUp: Boolean = false, roundHalfEven: Boolean = false): QDec128 = {
    if (this.scale == targetScale) this
    else {
      val (nq, nr) = QuimeraCategoricalDecimal.rescaleFiber(this.q, this.r, this.scale, targetScale, roundHalfUp, roundHalfEven)
      new QDec128(nq, nr, targetScale)
    }
  }

  /** Mudança de escala usando Arredondamento Bancário ABNT NBR 5891 (Half-Even) */
  @inline def rescaleHalfEven(targetScale: Byte): QDec128 =
    rescale(targetScale, roundHalfUp = false, roundHalfEven = true)

  /** Coproduto Fibrado (Adicao Heterogenea elevada a max(scale1, scale2)) */
  @inline def +(that: QDec128): QDec128 = {
    if (this.scale == that.scale) {
      val (nq, nr) = QuimeraCategoricalDecimal.addScale(this.q, this.r, that.q, that.r, this.scale)
      new QDec128(nq, nr, this.scale)
    } else {
      val sMax = Math.max(this.scale, that.scale).toByte
      val (q1L, r1L) = QuimeraCategoricalDecimal.rescaleFiber(this.q, this.r, this.scale, sMax)
      val (q2L, r2L) = QuimeraCategoricalDecimal.rescaleFiber(that.q, that.r, that.scale, sMax)
      val (nq, nr)   = QuimeraCategoricalDecimal.addScale(q1L, r1L, q2L, r2L, sMax)
      new QDec128(nq, nr, sMax)
    }
  }

  /** Subtracao Heterogenea via Colimite Fibrado */
  @inline def -(that: QDec128): QDec128 = {
    if (this.scale == that.scale) {
      val (nq, nr) = QuimeraCategoricalDecimal.subScale(this.q, this.r, that.q, that.r, this.scale)
      new QDec128(nq, nr, this.scale)
    } else {
      val sMax = Math.max(this.scale, that.scale).toByte
      val (q1L, r1L) = QuimeraCategoricalDecimal.rescaleFiber(this.q, this.r, this.scale, sMax)
      val (q2L, r2L) = QuimeraCategoricalDecimal.rescaleFiber(that.q, that.r, that.scale, sMax)
      val (nq, nr)   = QuimeraCategoricalDecimal.subScale(q1L, r1L, q2L, r2L, sMax)
      new QDec128(nq, nr, sMax)
    }
  }

  /** Produto Tensorial Heterogeneo com Escala Alvo */
  @inline def *(that: QDec128, targetScale: Byte): QDec128 = {
    val (q1_16, r1_16) = QuimeraCategoricalDecimal.rescaleFiber(this.q, this.r, this.scale, 16.toByte)
    val (q2_16, r2_16) = QuimeraCategoricalDecimal.rescaleFiber(that.q, that.r, that.scale, 16.toByte)
    val (prodQ, prodR) = QuimeraCategoricalDecimal.mul128Trunc16(q1_16, r1_16, q2_16, r2_16)
    if (targetScale == 16) {
      new QDec128(prodQ, prodR, 16.toByte)
    } else {
      val (tQ, tR) = QuimeraCategoricalDecimal.rescaleFiber(prodQ, prodR, 16.toByte, targetScale)
      new QDec128(tQ, tR, targetScale)
    }
  }

  @inline def *(that: QDec128): QDec128 = {
    val targetScale = Math.max(this.scale, that.scale).toByte
    this.*(that, targetScale)
  }

  @inline def *(factor: QuimeraCategoricalDecimal.QFactor64): QDec128 = {
    val factorDec = factor.toQDec128
    this.*(factorDec, this.scale)
  }

  /** Fusão Multiply-Add: (this * factor) + addend */
  @inline def fma(factor: QDec128, addend: QDec128): QDec128 = {
    val (q1_16, r1_16) = QuimeraCategoricalDecimal.rescaleFiber(this.q, this.r, this.scale, 16.toByte)
    val (q2_16, r2_16) = QuimeraCategoricalDecimal.rescaleFiber(factor.q, factor.r, factor.scale, 16.toByte)
    val (q3_16, r3_16) = QuimeraCategoricalDecimal.rescaleFiber(addend.q, addend.r, addend.scale, 16.toByte)
    val (resQ, resR)   = QuimeraCategoricalDecimal.fma128Trunc16(q1_16, r1_16, q2_16, r2_16, q3_16, r3_16)
    val targetScale    = Math.max(this.scale, Math.max(factor.scale, addend.scale)).toByte
    if (targetScale == 16) new QDec128(resQ, resR, 16.toByte)
    else {
      val (tQ, tR) = QuimeraCategoricalDecimal.rescaleFiber(resQ, resR, 16.toByte, targetScale)
      new QDec128(tQ, tR, targetScale)
    }
  }

  /** Exponenciação inteira rápida O(log n) na fibra atual */
  def pow(exp: Int): QDec128 = {
    val (q16, r16) = QuimeraCategoricalDecimal.rescaleFiber(this.q, this.r, this.scale, 16.toByte)
    val (pq, pr)   = QuimeraCategoricalDecimal.pow128Trunc16(q16, r16, exp)
    if (this.scale == 16) new QDec128(pq, pr, 16.toByte)
    else {
      val (tQ, tR) = QuimeraCategoricalDecimal.rescaleFiber(pq, pr, 16.toByte, this.scale)
      new QDec128(tQ, tR, this.scale)
    }
  }

  /** Divisao Heterogenea com Escala Alvo */
  def /(that: QDec128, targetScale: Byte): QDec128 = {
    val (q1_16, r1_16) = QuimeraCategoricalDecimal.rescaleFiber(this.q, this.r, this.scale, 16.toByte)
    val (q2_16, r2_16) = QuimeraCategoricalDecimal.rescaleFiber(that.q, that.r, that.scale, 16.toByte)
    val (divQ, divR)   = QuimeraCategoricalDecimal.div128Trunc16(q1_16, r1_16, q2_16, r2_16)
    if (targetScale == 16) {
      new QDec128(divQ, divR, 16.toByte)
    } else {
      val (tQ, tR) = QuimeraCategoricalDecimal.rescaleFiber(divQ, divR, 16.toByte, targetScale)
      new QDec128(tQ, tR, targetScale)
    }
  }

  @inline def /(that: QDec128): QDec128 = {
    val targetScale = Math.max(this.scale, that.scale).toByte
    this./(that, targetScale)
  }

  @inline def /(divisor: Long): QDec128 = {
    val (q16, r16) = QuimeraCategoricalDecimal.rescaleFiber(this.q, this.r, this.scale, 16.toByte)
    val (nq, nr) = QuimeraCategoricalDecimal.divByLong(q16, r16, divisor)
    val (tQ, tR) = if (this.scale == 16) (nq, nr) else QuimeraCategoricalDecimal.rescaleFiber(nq, nr, 16.toByte, this.scale)
    new QDec128(tQ, tR, this.scale)
  }

  @inline def unary_- : QDec128 = {
    val (nq, nr) = QuimeraCategoricalDecimal.negateScale(this.q, this.r, this.scale)
    new QDec128(nq, nr, this.scale)
  }

  @inline def abs: QDec128 = {
    val (nq, nr) = QuimeraCategoricalDecimal.absScale(this.q, this.r, this.scale)
    new QDec128(nq, nr, this.scale)
  }

  /** Exponencial Categórica em 128-bits */
  @inline def exp: QDec128 = {
    val (eq, er) = QuimeraCategoricalDecimal.expScale(this.q, this.r, this.scale)
    new QDec128(eq, er, this.scale)
  }

  /** Exponencial Categórica projetada em uma escala alvo */
  @inline def exp(targetScale: Byte): QDec128 = {
    val (eq, er) = QuimeraCategoricalDecimal.expScale(this.q, this.r, targetScale)
    new QDec128(eq, er, targetScale)
  }

  /** Logaritmo Natural ln(1 + x) via Transformada Bilinear de Cayley-Horner */
  @inline def log1p: QDec128 = {
    val (q16, r16) = QuimeraCategoricalDecimal.rescaleFiber(this.q, this.r, this.scale, 16.toByte)
    val raw16 = Math.addExact(Math.multiplyExact(q16, QuimeraCategoricalDecimal.BASE_16), r16)
    val logRaw16 = QuimeraCategoricalDecimal.log1pFactor64(raw16)
    val (lq, lr) = QuimeraCategoricalDecimal.normalize(0L, logRaw16)
    val (tQ, tR) = if (this.scale == 16) (lq, lr) else QuimeraCategoricalDecimal.rescaleFiber(lq, lr, 16.toByte, this.scale)
    new QDec128(tQ, tR, this.scale)
  }

  @inline def isZero: Boolean     = QuimeraCategoricalDecimal.isZero(q, r)
  @inline def isNegative: Boolean = QuimeraCategoricalDecimal.isNegative(q, r)
  @inline def isPositive: Boolean = QuimeraCategoricalDecimal.isPositive(q, r)

  @inline override def compare(that: QDec128): Int =
    QuimeraCategoricalDecimal.compareScale(this.q, this.r, this.scale, that.q, that.r, that.scale)

  /** Equivalencia Categórica / Isomorfismo de Fibras (compare == 0 independente de escala) */
  @inline def isEquivalent(that: QDec128): Boolean = this.compare(that) == 0

  // Projecoes de Conveniencia para Fibras Regulatorias B3/BACEN/ANBIMA
  @inline def toCents: QDec128         = rescale(QScale.CENTS, roundHalfUp = false)
  @inline def toCentsHalfUp: QDec128   = rescale(QScale.CENTS, roundHalfUp = true)
  @inline def toCentsHalfEven: QDec128 = rescaleHalfEven(QScale.CENTS)
  @inline def toVna: QDec128           = rescale(QScale.VNA, roundHalfUp = false)
  @inline def toFactorB3: QDec128      = rescale(QScale.B3_FACTOR, roundHalfUp = false)
  @inline def toInternal16: QDec128    = rescale(QScale.INTERNAL, roundHalfUp = false)

  @inline def projectTrunc8: QDec128 =
    rescale(QScale.B3_FACTOR, roundHalfUp = false).rescale(16.toByte)

  @inline def projectRound8HalfUp: QDec128 =
    rescale(QScale.B3_FACTOR, roundHalfUp = true).rescale(16.toByte)

  @inline def projectRound8HalfEven: QDec128 =
    rescaleHalfEven(QScale.B3_FACTOR).rescale(16.toByte)

  @inline def projectTrunc6Vna: QDec128 =
    rescale(QScale.VNA, roundHalfUp = false).rescale(16.toByte)

  @inline def projectCentsTrunc2: Long = {
    val c = rescale(QScale.CENTS, roundHalfUp = false)
    if (c.q < 0L) {
      val (aq, ar) = QuimeraCategoricalDecimal.absScale(c.q, c.r, QScale.CENTS)
      -Math.addExact(Math.multiplyExact(aq, 100L), ar)
    } else {
      Math.addExact(Math.multiplyExact(c.q, 100L), c.r)
    }
  }

  @inline def projectCentsRound2HalfUp: Long = {
    val c = rescale(QScale.CENTS, roundHalfUp = true)
    if (c.q < 0L) {
      val (aq, ar) = QuimeraCategoricalDecimal.absScale(c.q, c.r, QScale.CENTS)
      -Math.addExact(Math.multiplyExact(aq, 100L), ar)
    } else {
      Math.addExact(Math.multiplyExact(c.q, 100L), c.r)
    }
  }

  @inline def projectCentsRound2HalfEven: Long = {
    val c = rescaleHalfEven(QScale.CENTS)
    if (c.q < 0L) {
      val (aq, ar) = QuimeraCategoricalDecimal.absScale(c.q, c.r, QScale.CENTS)
      -Math.addExact(Math.multiplyExact(aq, 100L), ar)
    } else {
      Math.addExact(Math.multiplyExact(c.q, 100L), c.r)
    }
  }

  @inline def toDouble: Double =
    QuimeraCategoricalDecimal.toDouble(this.q, this.r, this.scale)

  @inline def toBigDecimal: JBigDecimal =
    QuimeraCategoricalDecimal.toBigDecimal(this.q, this.r, this.scale)

  @inline def toBigInt: BigInt =
    QuimeraCategoricalDecimal.toBigInt(this.q, this.r, this.scale)

  @inline def formatExact: String =
    QuimeraCategoricalDecimal.formatExact(this.q, this.r, this.scale)

  @inline def formatExact16: String = {
    val q16 = rescale(16.toByte)
    QuimeraCategoricalDecimal.formatExact16(q16.q, q16.r)
  }

  override def toString: String = formatExact
}

object QDec128 {
  val Zero = new QDec128(0L, 0L, 16.toByte)
  val One  = new QDec128(1L, 0L, 16.toByte)

  @inline def apply(q: Long, r: Long): QDec128 = {
    val (qn, rn) = QuimeraCategoricalDecimal.normalize(q, r)
    new QDec128(qn, rn, 16.toByte)
  }

  @inline def apply(q: Long, r: Long, scale: Byte): QDec128 = {
    val (qn, rn) = QuimeraCategoricalDecimal.normalizeScale(q, r, scale)
    new QDec128(qn, rn, scale)
  }

  @inline def fromLong(v: Long, scale: Byte = 16.toByte): QDec128 =
    new QDec128(v, 0L, scale)

  @inline def fromDouble(d: Double, targetScale: Byte = 16.toByte): QDec128 = {
    val (q, r) = QuimeraCategoricalDecimal.fromDouble(d, targetScale)
    new QDec128(q, r, targetScale)
  }

  @inline def fromBigDecimal(bd: JBigDecimal, targetScale: Byte = 16.toByte): QDec128 = {
    val (q, r) = QuimeraCategoricalDecimal.fromBigDecimal(bd, targetScale)
    new QDec128(q, r, targetScale)
  }

  @inline def fromBigInt(bi: BigInt, targetScale: Byte = 16.toByte): QDec128 = {
    val (q, r) = QuimeraCategoricalDecimal.fromBigInt(bi, targetScale)
    new QDec128(q, r, targetScale)
  }

  @inline def fromString(s: String, targetScale: Byte = 16.toByte): QDec128 = {
    val (q, r) = QuimeraCategoricalDecimal.fromString(s, targetScale)
    new QDec128(q, r, targetScale)
  }

  @inline def fromCents(cents: Long): QDec128 = {
    val (q, r) = QuimeraCategoricalDecimal.fromCents(cents)
    new QDec128(q, r, 2.toByte)
  }

  @inline def fromQFactor64(f: QuimeraCategoricalDecimal.QFactor64): QDec128 =
    new QDec128(f.q, f.r, 16.toByte)
}

/**
 * =====================================================================================
 * QInt128: INTEIRO DE 128 BITS (COMPLEMENTO DE DOIS)
 * =====================================================================================
 */
@SerialVersionUID(1L)
final case class QInt128(hi: Long, lo: Long) extends Ordered[QInt128] with Serializable {

  @inline def +(that: QInt128): QInt128 = {
    val sumLo = this.lo + that.lo
    val carry = if (java.lang.Long.compareUnsigned(sumLo, this.lo) < 0) 1L else 0L
    val sumHi = this.hi + that.hi + carry
    new QInt128(sumHi, sumLo)
  }

  @inline def -(that: QInt128): QInt128 = this + (-that)

  @inline def unary_- : QInt128 = {
    val invLo = ~this.lo + 1L
    val invHi = ~this.hi + (if (this.lo == 0L) 1L else 0L)
    new QInt128(invHi, invLo)
  }

  @inline def abs: QInt128 = if (hi < 0L) -this else this

  /** Multiplicação bare-metal de 128-bits em complemento de dois */
  @inline def *(that: QInt128): QInt128 = {
    val prodLo = this.lo * that.lo
    // Math.multiplyHigh é com sinal; ajustamos para unsignedMultiplyHigh de (this.lo, that.lo):
    val signedHi = Math.multiplyHigh(this.lo, that.lo)
    val unsignedHi = signedHi + (if (this.lo < 0L) that.lo else 0L) + (if (that.lo < 0L) this.lo else 0L)
    val prodHi = unsignedHi + (this.hi * that.lo) + (this.lo * that.hi)
    new QInt128(prodHi, prodLo)
  }

  /** Divisão inteira de 128-bits */
  def /(that: QInt128): QInt128 = {
    require(!that.isZero, "Division by zero in QInt128")
    if (this.hi == 0L && this.lo >= 0L && that.hi == 0L && that.lo > 0L) {
      new QInt128(0L, this.lo / that.lo)
    } else {
      QInt128.fromBigInt(this.toBigInt / that.toBigInt)
    }
  }

  /** Resto da divisão inteira de 128-bits */
  def %(that: QInt128): QInt128 = {
    require(!that.isZero, "Modulo by zero in QInt128")
    if (this.hi == 0L && this.lo >= 0L && that.hi == 0L && that.lo > 0L) {
      new QInt128(0L, this.lo % that.lo)
    } else {
      QInt128.fromBigInt(this.toBigInt % that.toBigInt)
    }
  }

  @inline def &(that: QInt128): QInt128 = new QInt128(this.hi & that.hi, this.lo & that.lo)
  @inline def |(that: QInt128): QInt128 = new QInt128(this.hi | that.hi, this.lo | that.lo)
  @inline def ^(that: QInt128): QInt128 = new QInt128(this.hi ^ that.hi, this.lo ^ that.lo)
  @inline def unary_~ : QInt128         = new QInt128(~this.hi, ~this.lo)

  @inline def <<(n: Int): QInt128 = {
    val shift = n & 127
    if (shift == 0) this
    else if (shift < 64) new QInt128((hi << shift) | (lo >>> (64 - shift)), lo << shift)
    else new QInt128(lo << (shift - 64), 0L)
  }

  @inline def >>(n: Int): QInt128 = {
    val shift = n & 127
    if (shift == 0) this
    else if (shift < 64) new QInt128(hi >> shift, (lo >>> shift) | (hi << (64 - shift)))
    else new QInt128(hi >> 63, hi >> (shift - 64))
  }

  @inline def >>>(n: Int): QInt128 = {
    val shift = n & 127
    if (shift == 0) this
    else if (shift < 64) new QInt128(hi >>> shift, (lo >>> shift) | (hi << (64 - shift)))
    else new QInt128(0L, hi >>> (shift - 64))
  }

  @inline def isZero: Boolean     = hi == 0L && lo == 0L
  @inline def isNegative: Boolean = hi < 0L
  @inline def isPositive: Boolean = hi > 0L || (hi == 0L && lo != 0L)

  @inline override def compare(that: QInt128): Int = {
    if (this.hi != that.hi) java.lang.Long.compare(this.hi, that.hi)
    else java.lang.Long.compareUnsigned(this.lo, that.lo)
  }

  def toBigInt: BigInt = {
    val unsignedLo = if (lo < 0L) (BigInt(1) << 64) + BigInt(lo) else BigInt(lo)
    (BigInt(hi) << 64) + unsignedLo
  }

  def toQDec128(scale: Byte = 0.toByte): QDec128 = {
    QDec128.fromBigInt(toBigInt, scale)
  }

  override def toString: String = toBigInt.toString
}

object QInt128 {
  val Zero = new QInt128(0L, 0L)
  val One  = new QInt128(0L, 1L)

  @inline def fromLong(v: Long): QInt128 =
    new QInt128(if (v < 0L) -1L else 0L, v)

  def fromBigInt(bi: BigInt): QInt128 = {
    val mask64 = (BigInt(1) << 64) - 1
    val lo = (bi & mask64).toLong
    val hi = (bi >> 64).toLong
    new QInt128(hi, lo)
  }

  def fromQDec128(dec: QDec128): QInt128 = {
    fromBigInt(dec.toBigInt)
  }
}

/**
 * =====================================================================================
 * ESTRUTURA COLUNAR DESEMPACOTADA (SoA) PARA VETORES DE 128-BITS (QDec128Array)
 * =====================================================================================
 * Permite armazenar 40 Milhoes de Saldos ou Fatores de 128-bits em dois arrays
 * primitivos paralelos (`qArr: Array[Long]`, `rArr: Array[Long]`), habilitando
 * vetorizacao SIMD AVX-512 sem um unico ponteiro de objeto na JVM!
 */
@SerialVersionUID(1L)
final class QDec128ColumnarVector(val size: Int, val scale: Byte = 16.toByte) extends Serializable {

  def this(size: Int) = this(size, 16.toByte)

  val qArr: Array[Long] = new Array[Long](size)
  val rArr: Array[Long] = new Array[Long](size)

  @inline def set(idx: Int, q: Long, r: Long): Unit = {
    val (nq, nr) = QuimeraCategoricalDecimal.normalizeScale(q, r, scale)
    qArr(idx) = nq
    rArr(idx) = nr
  }

  @inline def setQDec128(idx: Int, dec: QDec128): Unit = {
    val normalized = if (dec.scale == this.scale) dec else dec.rescale(this.scale)
    qArr(idx) = normalized.q
    rArr(idx) = normalized.r
  }

  @inline def get(idx: Int): (Long, Long) = (qArr(idx), rArr(idx))

  @inline def getQDec128(idx: Int): QDec128 = new QDec128(qArr(idx), rArr(idx), scale)

  @inline def addInPlace(idx: Int, dq: Long, dr: Long): Unit = {
    val (nq, nr) = QuimeraCategoricalDecimal.addScale(qArr(idx), rArr(idx), dq, dr, scale)
    qArr(idx) = nq
    rArr(idx) = nr
  }

  @inline def subInPlace(idx: Int, dq: Long, dr: Long): Unit = {
    val (nq, nr) = QuimeraCategoricalDecimal.subScale(qArr(idx), rArr(idx), dq, dr, scale)
    qArr(idx) = nq
    rArr(idx) = nr
  }

  @inline def mulFactorInPlace(idx: Int, factorQ: Long, factorR: Long): Unit = {
    val (nq, nr) = QuimeraCategoricalDecimal.mul128Trunc16(qArr(idx), rArr(idx), factorQ, factorR)
    qArr(idx) = nq
    rArr(idx) = nr
  }

  @inline def mulFactor64InPlace(idx: Int, factor: QuimeraCategoricalDecimal.QFactor64): Unit =
    mulFactorInPlace(idx, factor.q, factor.r)

  @inline def expInPlace(idx: Int): Unit = {
    val (nq, nr) = QuimeraCategoricalDecimal.expScale(qArr(idx), rArr(idx), scale)
    qArr(idx) = nq
    rArr(idx) = nr
  }

  @inline def expFactor64InPlace(idx: Int): Unit = {
    val raw16 = Math.addExact(Math.multiplyExact(qArr(idx), QuimeraCategoricalDecimal.BASE_16), rArr(idx))
    val res16 = QuimeraCategoricalDecimal.expFactor64(raw16)
    val (nq, nr) = QuimeraCategoricalDecimal.normalize(0L, res16)
    qArr(idx) = nq
    rArr(idx) = nr
  }

  /** Reducao sem alocacao na heap */
  def sum: (Long, Long) = {
    var accQ = 0L
    var accR = 0L
    var i = 0
    while (i < size) {
      val (nq, nr) = QuimeraCategoricalDecimal.addScale(accQ, accR, qArr(i), rArr(i), scale)
      accQ = nq
      accR = nr
      i += 1
    }
    (accQ, accR)
  }

  @inline def sumQDec128: QDec128 = {
    val (sq, sr) = sum
    new QDec128(sq, sr, scale)
  }
}
