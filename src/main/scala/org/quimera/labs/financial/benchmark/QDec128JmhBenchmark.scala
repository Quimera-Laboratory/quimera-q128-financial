package org.quimera.labs.financial.benchmark

import org.openjdk.jmh.annotations._
import org.openjdk.jmh.infra.Blackhole
import java.util.concurrent.TimeUnit
import java.math.{BigDecimal => JBigDecimal, RoundingMode}
import org.quimera.labs.financial.engine.{QDec128, QInt128, QScale, QDec128ColumnarVector, QuimeraCategoricalDecimal}
import org.quimera.labs.financial.engine.QuimeraCategoricalDecimal.QFactor64

/**
 * =====================================================================================
 * JMH BENCHMARK: Q128 (QDec128, QInt128, QDec128ColumnarVector) vs java.math.BigDecimal
 * =====================================================================================
 * Compara a latência e throughput de operações financeiras de 128 bits entre:
 * 1. Q128 Bare-Metal / Categórico (Zero Heap Allocation, registradores RDX:RAX, SIMD-friendly)
 * 2. java.math.BigDecimal / BigInt (Heap allocation, ponteiros, representação clássica da JVM)
 */
@State(Scope.Thread)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@Warmup(iterations = 2, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 3, time = 1, timeUnit = TimeUnit.SECONDS)
@Fork(1)
class QDec128JmhBenchmark {

  // --- Amostras QDec128 ---
  private var decA: QDec128 = _
  private var decB: QDec128 = _
  private var factor64: QFactor64 = _
  private var decCents: QDec128 = _
  private var decVna: QDec128 = _

  // --- Amostras Primitivas Bare-Metal (Long, Long) ---
  private var rawQ1: Long = _
  private var rawR1: Long = _
  private var rawQ2: Long = _
  private var rawR2: Long = _
  private var rawFactorQ: Long = _
  private var rawFactorR: Long = _

  // --- Amostras java.math.BigDecimal ---
  private var bdA: JBigDecimal = _
  private var bdB: JBigDecimal = _
  private var bdFactor: JBigDecimal = _
  private var bdCents: JBigDecimal = _
  private var bdVna: JBigDecimal = _
  private var bdDivisor: JBigDecimal = _

  // --- Amostras QInt128 vs BigInt ---
  private var qintA: QInt128 = _
  private var qintB: QInt128 = _
  private var biA: BigInt = _
  private var biB: BigInt = _

  // --- Estruturas Colunares / Batch (10.000 elementos) ---
  private val vectorSize = 10000
  private var qDecVector: QDec128ColumnarVector = _
  private var bdArray: Array[JBigDecimal] = _

  private var counter: Long = 0L

  @Setup(Level.Trial)
  def setupTrial(): Unit = {
    // R$ 50.000.000.000,7500000000000000 (R$ 50 Bilhões com 16 casas decimais)
    rawQ1 = 50000000000L
    rawR1 = 7500000000000000L
    decA  = QDec128(rawQ1, rawR1, QScale.INTERNAL)
    bdA   = new JBigDecimal("50000000000.7500000000000000")

    // Fator diário CDI acumulado: 1.0004016800000000
    rawQ2 = 1L
    rawR2 = 4016800000000L
    decB  = QDec128(rawQ2, rawR2, QScale.INTERNAL)
    bdB   = new JBigDecimal("1.0004016800000000")

    rawFactorQ = 1L
    rawFactorR = 4016800000000L
    factor64   = new QFactor64(10004016800000000L)
    bdFactor   = new JBigDecimal("1.0004016800000000")

    // Fibra Cents (scale 2) e VNA (scale 6)
    decCents = QDec128.fromString("1000.50", QScale.CENTS)
    bdCents  = new JBigDecimal("1000.50")

    decVna   = QDec128.fromString("4326.367814", QScale.VNA)
    bdVna    = new JBigDecimal("4326.367814")

    bdDivisor = new JBigDecimal("1000")

    // QInt128 vs BigInt
    qintA = QInt128.fromLong(1000000000000L)
    qintB = QInt128.fromLong(500000000000L)
    biA   = BigInt("1000000000000")
    biB   = BigInt("500000000000")

    // Vetor colunar de 10.000 posições
    qDecVector = new QDec128ColumnarVector(vectorSize, QScale.INTERNAL)
    bdArray    = new Array[JBigDecimal](vectorSize)
    var i = 0
    while (i < vectorSize) {
      val q = 1000L + (i % 500)
      val r = 5000000000000000L + (i * 1000000000L)
      qDecVector.set(i, q, r)
      bdArray(i) = new JBigDecimal(f"$q%d.$r%016d")
      i += 1
    }
  }

  // ===================================================================================
  // 1. ADIÇÃO (ADDITION): QDec128 vs BigDecimal vs Bare-Metal Primitive
  // ===================================================================================

  @Benchmark
  def qDec128Add(): QDec128 = {
    decA + decB
  }

  @Benchmark
  def bigDecimalAdd(): JBigDecimal = {
    bdA.add(bdB)
  }

  @Benchmark
  def bareMetalAddQuarter(): (Long, Long) = {
    QuimeraCategoricalDecimal.add128Quarter(rawQ1, rawR1, rawQ2, rawR2)
  }

  // ===================================================================================
  // 2. SUBTRAÇÃO (SUBTRACTION): QDec128 vs BigDecimal vs Bare-Metal Primitive
  // ===================================================================================

  @Benchmark
  def qDec128Subtract(): QDec128 = {
    decA - decB
  }

  @Benchmark
  def bigDecimalSubtract(): JBigDecimal = {
    bdA.subtract(bdB)
  }

  @Benchmark
  def bareMetalSubQuarter(): (Long, Long) = {
    QuimeraCategoricalDecimal.sub128Quarter(rawQ1, rawR1, rawQ2, rawR2)
  }

  // ===================================================================================
  // 3. MULTIPLICAÇÃO TRUNCADA NA 16a CASA (B3 TRUNCATED MULTIPLICATION)
  // ===================================================================================

  @Benchmark
  def qDec128Multiply(): QDec128 = {
    decA * decB
  }

  @Benchmark
  def bigDecimalMultiply(): JBigDecimal = {
    bdA.multiply(bdB).setScale(16, RoundingMode.DOWN)
  }

  @Benchmark
  def bareMetalMul16Safe(): (Long, Long) = {
    QuimeraCategoricalDecimal.mul128Trunc16(rawQ1, rawR1, rawQ2, rawR2)
  }

  @Benchmark
  def qDec128MulFactor64(): QDec128 = {
    decA * factor64
  }

  // ===================================================================================
  // 4. DIVISÃO TRUNCADA NA 16a CASA (TRUNCATED DIVISION)
  // ===================================================================================

  @Benchmark
  def qDec128Divide(): QDec128 = {
    decA / decB
  }

  @Benchmark
  def bigDecimalDivide(): JBigDecimal = {
    bdA.divide(bdB, 16, RoundingMode.DOWN)
  }

  @Benchmark
  def bareMetalDiv16(): (Long, Long) = {
    QuimeraCategoricalDecimal.div128Trunc16(rawQ1, rawR1, rawQ2, rawR2)
  }

  @Benchmark
  def qDec128DivByLong(): QDec128 = {
    decA / 1000L
  }

  @Benchmark
  def bigDecimalDivByLong(): JBigDecimal = {
    bdA.divide(bdDivisor, 16, RoundingMode.DOWN)
  }

  // ===================================================================================
  // 5. MUDANÇA DE ESCALA REGULATÓRIA (RESCALING / PULLBACK & PUSHFORWARD)
  // ===================================================================================

  @Benchmark
  def qDec128ToCents(): QDec128 = {
    decA.toCents
  }

  @Benchmark
  def bigDecimalToCents(): JBigDecimal = {
    bdA.setScale(2, RoundingMode.DOWN)
  }

  @Benchmark
  def qDec128ToVna(): QDec128 = {
    decA.toVna
  }

  @Benchmark
  def bigDecimalToVna(): JBigDecimal = {
    bdA.setScale(6, RoundingMode.DOWN)
  }

  @Benchmark
  def qDec128ToFactorB3(): QDec128 = {
    decA.toFactorB3
  }

  @Benchmark
  def bigDecimalToFactorB3(): JBigDecimal = {
    bdA.setScale(8, RoundingMode.DOWN)
  }

  // ===================================================================================
  // 6. COPRODUTO FIBRADO (HETEROGENEOUS ADDITION BETWEEN DIFFERENT SCALES)
  // ===================================================================================

  @Benchmark
  def qDec128HeterogeneousAdd(): QDec128 = {
    decCents + decVna
  }

  @Benchmark
  def bigDecimalHeterogeneousAdd(): JBigDecimal = {
    bdCents.add(bdVna)
  }

  // ===================================================================================
  // 7. COMPARAÇÃO TOTAL (ORDERING / COMPARE)
  // ===================================================================================

  @Benchmark
  def qDec128Compare(): Int = {
    decA.compare(decB)
  }

  @Benchmark
  def bigDecimalCompare(): Int = {
    bdA.compareTo(bdB)
  }

  // ===================================================================================
  // 8. ARITMÉTICA INTEIRA 128-BITS: QInt128 vs scala.math.BigInt
  // ===================================================================================

  @Benchmark
  def qInt128Add(): QInt128 = {
    qintA + qintB
  }

  @Benchmark
  def bigIntAdd(): BigInt = {
    biA + biB
  }

  // ===================================================================================
  // 9. PROCESSAMENTO EM LOTE COLUNAR (10.000 ELEMENTOS REDUÇÃO / SOMA)
  // ===================================================================================

  @Benchmark
  def qDec128VectorSum(): (Long, Long) = {
    qDecVector.sum
  }

  @Benchmark
  def bigDecimalArraySum(): JBigDecimal = {
    var acc = JBigDecimal.ZERO
    var i = 0
    val len = bdArray.length
    while (i < len) {
      acc = acc.add(bdArray(i))
      i += 1
    }
    acc
  }

  // ===================================================================================
  // 10. MULTIPLICAÇÃO EM LOTE IN-PLACE (100 ELEMENTOS COMPOUNDING COM BOUND CHECK)
  // ===================================================================================

  @Benchmark
  def qDec128VectorMulFactor(bh: Blackhole): Unit = {
    val fq = rawFactorQ
    val fr = rawFactorR
    var i = 0
    while (i < 100) {
      val (nq, nr) = QuimeraCategoricalDecimal.mul128Trunc16(qDecVector.qArr(i), qDecVector.rArr(i), fq, fr)
      qDecVector.qArr(i) = (nq & 0xFFFFFL) + 1000L // Normaliza para evitar overflow em benchmarking contínuo
      qDecVector.rArr(i) = nr
      i += 1
    }
    bh.consume(qDecVector.qArr(0))
  }

  @Benchmark
  def bigDecimalArrayMulFactor(bh: Blackhole): Unit = {
    val factor = bdFactor
    var i = 0
    while (i < 100) {
      val res = bdArray(i).multiply(factor).setScale(16, RoundingMode.DOWN)
      bdArray(i) = if (res.longValue() > 1000000L) new JBigDecimal("1000.5000000000000000") else res
      i += 1
    }
    bh.consume(bdArray(0))
  }

  // ===================================================================================
  // 11. EXPONENCIAL (EXP): QDec128 vs Bare-Metal expFactor64 vs BigDecimal vs Math.exp
  // ===================================================================================

  @Benchmark
  def qDec128Exp(): QDec128 = {
    decB.exp
  }

  @Benchmark
  def bareMetalExpFactor64(): Long = {
    QuimeraCategoricalDecimal.expFactor64(rawFactorR)
  }

  @Benchmark
  def bigDecimalExp(): JBigDecimal = {
    val mc = new java.math.MathContext(18, RoundingMode.HALF_EVEN)
    var sum = JBigDecimal.ONE
    var term = JBigDecimal.ONE
    var n = 1
    while (n <= 8) {
      term = term.multiply(bdB, mc).divide(JBigDecimal.valueOf(n), mc)
      sum = sum.add(term, mc)
      n += 1
    }
    sum
  }

  @Benchmark
  def mathExp(): Double = {
    Math.exp(0.00040168)
  }
}
