package org.quimera.labs.financial.benchmark

import org.openjdk.jmh.annotations._
import org.openjdk.jmh.infra.Blackhole
import java.util.concurrent.TimeUnit
import java.math.{BigDecimal => JBigDecimal, MathContext, RoundingMode}
import org.quimera.labs.financial.engine.{QDec128, QScale, QDec128ColumnarVector, QuimeraCategoricalDecimal}
import org.quimera.labs.financial.engine.QuimeraCategoricalDecimal.QFactor64

/**
 * =====================================================================================
 * JMH BENCHMARK: Exponencial Q128 vs java.math.BigDecimal vs Math.exp
 * =====================================================================================
 * Compara a latência e eficiência de cálculo da função exponencial exp(x) para fatores
 * acumulados do FinancialKernel entre:
 *
 * 1. Q128 Bare-Metal expFactor64 (Zero Heap, registrador Long de 64 bits, escala 16)
 * 2. QDec128.exp (Value Class AnyVal 128-bit, redução de argumento x = k + f e Horner)
 * 3. QuimeraCategoricalDecimal.exp128 (Bare-metal tuple Long, Long na fibra E16)
 * 4. java.math.BigDecimal via Taylor Series (18 casas decimais, MathContext DECIMAL64)
 * 5. java.math.BigDecimal via Taylor Series (34 casas decimais, MathContext DECIMAL128)
 * 6. java.math.BigDecimal via Horner Scheme (Mesmo algoritmo do Q128, penalidade pura de heap)
 * 7. Math.exp (FPU IEEE-754 Double de 64 bits - baseline de precisão limitada a 53 mantissa)
 * 8. QDec128ColumnarVector.expFactor64InPlace vs Array[JBigDecimal] (Batch 1.000 elementos)
 */
@State(Scope.Thread)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@Warmup(iterations = 2, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 3, time = 1, timeUnit = TimeUnit.SECONDS)
@Fork(1)
class Q128ExpJmhBenchmark {

  // --- Constantes Matemáticas e MathContext para BigDecimal ---
  private val mc16 = new MathContext(18, RoundingMode.HALF_EVEN)
  private val mc34 = MathContext.DECIMAL128
  private val bdE1 = new JBigDecimal("2.718281828459045235360287471352662")

  // --- Cenário 1: CDI Diário (x = 0.00040168) ---
  private val rawCdiDailyR = 4016800000000L // 0.00040168 * 10^16
  private var qdecCdiDaily: QDec128 = _
  private var factorCdiDaily: QFactor64 = _
  private var bdCdiDaily: JBigDecimal = _
  private val doubleCdiDaily: Double = 0.00040168

  // --- Cenário 2: Acúmulo de 1 Ano CDI (x = 0.1012) ---
  private val raw1YearR = 1012000000000000L // 0.1012 * 10^16
  private var qdec1Year: QDec128 = _
  private var factor1Year: QFactor64 = _
  private var bd1Year: JBigDecimal = _
  private val double1Year: Double = 0.1012

  // --- Cenário 3: Longo Prazo / 35 Anos (x = 2.50 -> e^x ~ 12.18) ---
  private val raw35YearsQ = 2L
  private val raw35YearsR = 5000000000000000L // 2.50 * 10^16
  private var qdec35Years: QDec128 = _
  private var bd35Years: JBigDecimal = _
  private val double35Years: Double = 2.50

  // --- Cenário 4: Deságio / Spread Negativo (x = -0.05) ---
  private val rawNegR = -500000000000000L // -0.05 * 10^16
  private var qdecNeg: QDec128 = _
  private var factorNeg: QFactor64 = _
  private var bdNeg: JBigDecimal = _
  private val doubleNeg: Double = -0.05

  // --- Vetores para Processamento em Lote (Batch de 1.000 contratos) ---
  private val batchSize = 1000
  private var vectorQ128: QDec128ColumnarVector = _
  private var arrayBigDecimal: Array[JBigDecimal] = _

  @Setup(Level.Trial)
  def setupTrial(): Unit = {
    // Cenário 1
    qdecCdiDaily   = QDec128(0L, rawCdiDailyR, QScale.INTERNAL)
    factorCdiDaily = new QFactor64(rawCdiDailyR)
    bdCdiDaily     = new JBigDecimal("0.0004016800000000")

    // Cenário 2
    qdec1Year   = QDec128(0L, raw1YearR, QScale.INTERNAL)
    factor1Year = new QFactor64(raw1YearR)
    bd1Year     = new JBigDecimal("0.1012000000000000")

    // Cenário 3
    qdec35Years = QDec128(raw35YearsQ, raw35YearsR, QScale.INTERNAL)
    bd35Years   = new JBigDecimal("2.5000000000000000")

    // Cenário 4
    qdecNeg   = QDec128(0L, rawNegR, QScale.INTERNAL)
    factorNeg = new QFactor64(rawNegR)
    bdNeg     = new JBigDecimal("-0.0500000000000000")

    // Batch 1.000
    vectorQ128      = new QDec128ColumnarVector(batchSize, QScale.INTERNAL)
    arrayBigDecimal = new Array[JBigDecimal](batchSize)
    var i = 0
    while (i < batchSize) {
      val rate = 4016800000000L + (i * 1000000L) // pequenas variações
      vectorQ128.set(i, 0L, rate)
      arrayBigDecimal(i) = new JBigDecimal(s"0.00040168${i}")
      i += 1
    }
  }

  // ===================================================================================
  // HELPERS: Algoritmos de Exponencial em BigDecimal
  // ===================================================================================

  /**
   * Expansão clássica da Série de Taylor em BigDecimal:
   * sum_{n=0}^N x^n / n!
   */
  private def bigDecimalExpTaylor(x: JBigDecimal, mc: MathContext, maxTerms: Int = 18): JBigDecimal = {
    var sum = JBigDecimal.ONE
    var term = JBigDecimal.ONE
    var n = 1
    while (n <= maxTerms) {
      term = term.multiply(x, mc).divide(JBigDecimal.valueOf(n), mc)
      sum = sum.add(term, mc)
      n += 1
    }
    sum
  }

  /**
   * Esquema de Horner em BigDecimal (mesma formulação polinomial do Q128, demonstrando
   * o impacto exclusivo das alocações e despacho dinâmico do BigDecimal).
   */
  private def bigDecimalExpHorner(x: JBigDecimal, mc: MathContext): JBigDecimal = {
    val isNeg = x.signum() < 0
    val absX = if (isNeg) x.negate() else x
    val k = absX.longValue()
    val f = absX.subtract(JBigDecimal.valueOf(k))

    var v = JBigDecimal.ONE
    var i = 18
    while (i >= 1) {
      val step = f.divide(JBigDecimal.valueOf(i), mc)
      v = JBigDecimal.ONE.add(v.multiply(step, mc), mc)
      i -= 1
    }

    val res = if (k > 0) {
      var eK = JBigDecimal.ONE
      var j = 0
      while (j < k) {
        eK = eK.multiply(bdE1, mc)
        j += 1
      }
      v.multiply(eK, mc)
    } else {
      v
    }

    if (isNeg) JBigDecimal.ONE.divide(res, mc) else res
  }

  // ===================================================================================
  // 1. BENCHMARKS: Cenário CDI Diário (x = 0.00040168)
  // ===================================================================================

  @Benchmark
  def q128_expFactor64_CdiDaily(): Long = {
    QuimeraCategoricalDecimal.expFactor64(rawCdiDailyR)
  }

  @Benchmark
  def q128_qDec128_CdiDaily(): QDec128 = {
    qdecCdiDaily.exp
  }

  @Benchmark
  def q128_exp128_CdiDaily(): (Long, Long) = {
    QuimeraCategoricalDecimal.exp128(0L, rawCdiDailyR)
  }

  @Benchmark
  def bigDecimal_taylor16_CdiDaily(): JBigDecimal = {
    bigDecimalExpTaylor(bdCdiDaily, mc16, 8) // Para x < 10^-3, 8 termos bastam
  }

  @Benchmark
  def bigDecimal_taylor34_CdiDaily(): JBigDecimal = {
    bigDecimalExpTaylor(bdCdiDaily, mc34, 18)
  }

  @Benchmark
  def bigDecimal_horner16_CdiDaily(): JBigDecimal = {
    bigDecimalExpHorner(bdCdiDaily, mc16)
  }

  @Benchmark
  def math_exp_CdiDaily(): Double = {
    Math.exp(doubleCdiDaily)
  }

  // ===================================================================================
  // 2. BENCHMARKS: Cenário 1 Ano Acumulado (x = 0.1012)
  // ===================================================================================

  @Benchmark
  def q128_expFactor64_1Year(): Long = {
    QuimeraCategoricalDecimal.expFactor64(raw1YearR)
  }

  @Benchmark
  def q128_qDec128_1Year(): QDec128 = {
    qdec1Year.exp
  }

  @Benchmark
  def bigDecimal_taylor16_1Year(): JBigDecimal = {
    bigDecimalExpTaylor(bd1Year, mc16, 14)
  }

  @Benchmark
  def bigDecimal_horner16_1Year(): JBigDecimal = {
    bigDecimalExpHorner(bd1Year, mc16)
  }

  @Benchmark
  def math_exp_1Year(): Double = {
    Math.exp(double1Year)
  }

  // ===================================================================================
  // 3. BENCHMARKS: Cenário Longo Prazo 35 Anos (x = 2.50)
  // ===================================================================================

  @Benchmark
  def q128_qDec128_35Years(): QDec128 = {
    qdec35Years.exp
  }

  @Benchmark
  def q128_exp128_35Years(): (Long, Long) = {
    QuimeraCategoricalDecimal.exp128(raw35YearsQ, raw35YearsR)
  }

  @Benchmark
  def bigDecimal_taylor16_35Years(): JBigDecimal = {
    bigDecimalExpTaylor(bd35Years, mc16, 20)
  }

  @Benchmark
  def bigDecimal_horner16_35Years(): JBigDecimal = {
    bigDecimalExpHorner(bd35Years, mc16)
  }

  @Benchmark
  def math_exp_35Years(): Double = {
    Math.exp(double35Years)
  }

  // ===================================================================================
  // 4. BENCHMARKS: Cenário Negativo / Deflação (x = -0.05)
  // ===================================================================================

  @Benchmark
  def q128_qDec128_Negative(): QDec128 = {
    qdecNeg.exp
  }

  @Benchmark
  def bigDecimal_taylor16_Negative(): JBigDecimal = {
    bigDecimalExpTaylor(bdNeg, mc16, 14)
  }

  @Benchmark
  def math_exp_Negative(): Double = {
    Math.exp(doubleNeg)
  }

  // ===================================================================================
  // 5. BENCHMARKS: Processamento em Lote / Vetor Colunar (1.000 Contratos)
  // ===================================================================================

  @Benchmark
  def vector_q128_exp_Batch1000(bh: Blackhole): Unit = {
    var i = 0
    var acc = 0L
    while (i < batchSize) {
      val res = QuimeraCategoricalDecimal.expFactor64(vectorQ128.rArr(i))
      acc ^= res
      i += 1
    }
    bh.consume(acc)
  }

  @Benchmark
  def array_bigDecimal_exp_Batch1000(bh: Blackhole): Unit = {
    var i = 0
    var acc = JBigDecimal.ZERO
    while (i < batchSize) {
      val res = bigDecimalExpTaylor(arrayBigDecimal(i), mc16, 8)
      acc = acc.add(res)
      i += 1
    }
    bh.consume(acc)
  }
}
