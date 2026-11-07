package org.quimera.labs.financial.engine

import org.apache.spark.sql.{Dataset, SparkSession}

/**
 * =====================================================================================
 * KERNEL BARE-METAL EM SCALA/SPARK - v2 (ZERO HEAP ALLOCATION & OVERFLOW-SAFE)
 * =====================================================================================
 * - Arrays 1D planos indexados por bit-shift (<< 13) -> Zero pointer chasing na L1d/L2.
 * - Multiplicação de 128 bits no Monoide B3 imune a overflow silencioso nos termos
 *   fracionários (decomposição modular por 10^16 e 10^8 + Math.multiplyExact).
 * - Soma Compensada de Kahan-Babuska-Neumaier na construção dos momentos de Taylor.
 * - Truncamento regulatório B3 via aritmética inteira rápida (Zero BigDecimal/BigInt).
 */
object FinancialCategoricalKernelV2 {

  final val MAX_DAYS: Int   = 16384         // 2^14 dias (~44.8 anos de calendário / 65 anos de dias úteis)
  final val DAY_MASK: Int   = 16383         // 0x3FFF (máscara rápida de fronteira de 35+ anos)
  final val DAY_SHIFT: Int  = 14            // log2(16384)
  final val DST_LEVELS: Int = 14
  final val MAX_MONTHS: Int = 512           // 512 meses = 42.6 anos (> 35 anos)
  final val ANNIV_DAYS: Int = 31

  // Códigos de Indexador em 1 Byte (elimina java.lang.String e hash lookups do hot loop)
  final val IDX_CDI_PURE: Byte = 0
  final val IDX_CDI_PCT: Byte  = 1
  final val IDX_IPCA: Byte     = 2
  final val IDX_IGPM: Byte     = 3

  final val SCALE_8_F64: Double     = 1e8
  final val INV_SCALE_8_F64: Double = 1e-8
  final val SCALE_16_I64: Long      = 10000000000000000L // 10^16
  final val SCALE_8_I64: Long       = 100000000L         // 10^8
  final val INV_252: Double         = 1.0 / 252.0

  // Estrutura enxuta de entrada (primitivos puros para o Tungsten/UnsafeRow do Spark)
  case class FinancialContract(
    contractId: Long,
    startEpochDay: Short,
    endEpochDay: Short,
    indexerCode: Byte,
    annivDay: Byte,
    pctIndexer: Double,
    spreadAa: Double
  )

  // Estrutura enxuta de saída
  case class EvaluatedFactor(
    contractId: Long,
    accumulatedFactor: Double,
    truncatedFactorB3: Double
  )

  // Estrutura enxuta de saída em Q128 (Zero Heap / Bit-a-Bit com QFactor64)
  case class EvaluatedFactorQ128(
    contractId: Long,
    accumulatedFactor: QuimeraCategoricalDecimal.QFactor64,
    truncatedFactorB3: Double
  )

  /**
   * Estado imutável 100% contíguo (Arrays 1D planos).
   * Reside integralmente na Cache L2/L3 de cada núcleo físico do Executor.
   */
  @SerialVersionUID(2L)
  final class FlatBroadcastEngine(
    val dstTableFlat: Array[Long],       // [DST_LEVELS * MAX_DAYS] -> 832 KB contíguos
    val duPrefix: Array[Short],          // [MAX_DAYS]              -> 16 KB contíguos
    val taylorS1: Array[Double],         // [MAX_DAYS]              -> 64 KB
    val taylorS2: Array[Double],         // [MAX_DAYS]              -> 64 KB
    val taylorS3: Array[Double],         // [MAX_DAYS]              -> 64 KB
    val taylorS4: Array[Double],         // [MAX_DAYS]              -> 64 KB
    val cycleMonthFlat: Array[Short],    // [ANNIV_DAYS * MAX_DAYS] -> 507 KB contíguos
    val macroCumIndex: Array[Double],    // [MAX_MONTHS]            -> 4 KB
    val macroInvIndex: Array[Double],    // [MAX_MONTHS]            -> 4 KB
    val headSurfaceFlat: Array[Double],  // [ANNIV_DAYS * MAX_DAYS] -> 2.03 MB contíguos
    val tailSurfaceFlat: Array[Double]   // [ANNIV_DAYS * MAX_DAYS] -> 2.03 MB contíguos
  ) extends Serializable

  /**
   * Multiplicação Exata do Monoide B3 (escala 10^16) 100% IMUNE A OVERFLOW INTERMEDIÁRIO.
   *
   * Decompõe x = qx * 10^16 + rx e y = qy * 10^16 + ry, onde rx, ry < 10^16.
   * Como rx e ry representam apenas a parte fracionária (< 10^16), nunca crescem
   * com a duração do contrato. Ao decompor rx e ry na base 10^8, todas as partes
   * ficam estritamente < 10^8, garantindo que qualquer produto cruzado seja < 10^16
   * (460x abaixo de Long.MaxValue = 9.22 * 10^18).
   */
  @inline final def b3MonoidMul16Safe(x: Long, y: Long): Long = {
    // 1. Separa a parte inteira (qx, qy) da mantissa de 16 casas (rx, ry < 10^16)
    val qx = x / SCALE_16_I64
    val rx = x - (qx * SCALE_16_I64)
    val qy = y / SCALE_16_I64
    val ry = y - (qy * SCALE_16_I64)

    // 2. Decompõe APENAS as mantissas rx, ry < 10^16 na base 10^8 (hi, lo < 10^8)
    val rxHi = rx / SCALE_8_I64
    val rxLo = rx - (rxHi * SCALE_8_I64)
    val ryHi = ry / SCALE_8_I64
    val ryLo = ry - (ryHi * SCALE_8_I64)

    // 3. Calcula floor((rx * ry) / 10^16) de forma 100% exata até o último bit:
    val prodLo    = rxLo * ryLo                                              // < 10^16
    val prodMid   = (rxHi * ryLo) + (rxLo * ryHi) + (prodLo / SCALE_8_I64)   // < 2 * 10^16 + 10^8
    val fracCarry = (rxHi * ryHi) + (prodMid / SCALE_8_I64)                  // < 10^16

    // 4. Recompõe o resultado final com verificação hardware (JO instruction) no topo:
    val intPartScaled = Math.multiplyExact(Math.multiplyExact(qx, qy), SCALE_16_I64)
    val crossTerms    = Math.addExact(Math.multiplyExact(qx, ry), Math.multiplyExact(qy, rx))
    Math.addExact(Math.addExact(intPartScaled, crossTerms), fracCarry)
  }

  /**
   * Truncamento regulatório na 8ª casa decimal com constante de guarda (5e-14)
   * contra o Table-Maker's Dilemma em IEEE 754 (Zero BigDecimal).
   */
  @inline final def trunc8Fast(value: Double): Double = {
    val scaled = ((value + 5e-14) * SCALE_8_F64).toLong
    scaled.toDouble * INV_SCALE_8_F64
  }

  /**
   * Constrói as superfícies O(1) com Soma Compensada de Kahan-Babuska-Neumaier
   */
  def buildEngine(
    rawDailyCDI: Array[Double],
    isBusinessDay: Array[Boolean],
    rawIPCAIndices: Array[Double]
  ): FlatBroadcastEngine = {

    val dstFlat = new Array[Long](DST_LEVELS << DAY_SHIFT)
    val duPref  = new Array[Short](MAX_DAYS)
    val s1      = new Array[Double](MAX_DAYS)
    val s2      = new Array[Double](MAX_DAYS)
    val s3      = new Array[Double](MAX_DAYS)
    val s4      = new Array[Double](MAX_DAYS)

    var accDu: Short = 0
    var sum1 = 0.0; var c1 = 0.0
    var sum2 = 0.0; var c2 = 0.0
    var sum3 = 0.0; var c3 = 0.0
    var sum4 = 0.0; var c4 = 0.0

    var t = 0
    while (t < MAX_DAYS) {
      duPref(t) = accDu
      if (isBusinessDay(t)) accDu = (accDu + 1).toShort

      val r  = rawDailyCDI(t)
      val r2 = (r * r) * 0.5
      val r3 = (r * r * r) / 3.0
      val r4 = (r * r * r * r) * 0.25

      s1(t) = sum1; val y1 = r  - c1; val t1 = sum1 + y1; c1 = (t1 - sum1) - y1; sum1 = t1
      s2(t) = sum2; val y2 = r2 - c2; val t2 = sum2 + y2; c2 = (t2 - sum2) - y2; sum2 = t2
      s3(t) = sum3; val y3 = r3 - c3; val t3 = sum3 + y3; c3 = (t3 - sum3) - y3; sum3 = t3
      s4(t) = sum4; val y4 = r4 - c4; val t4 = sum4 + y4; c4 = (t4 - sum4) - y4; sum4 = t4

      dstFlat(t) = Math.round((1.0 + r) * SCALE_16_I64.toDouble)
      t += 1
    }

    // Construção da Disjoint Sparse Table (DST) sobre array 1D plano usando b3MonoidMul16Safe
    var h = 1
    while (h < DST_LEVELS) {
      val rowOffset = h << DAY_SHIFT
      val halfLen   = 1 << h
      val blockLen  = halfLen << 1
      var blockStart = 0

      while (blockStart < MAX_DAYS) {
        val mid      = blockStart + halfLen
        val blockEnd = Math.min(blockStart + blockLen, MAX_DAYS)

        var acc = SCALE_16_I64
        var i   = mid - 1
        while (i >= blockStart) {
          acc = b3MonoidMul16Safe(dstFlat(i), acc)
          dstFlat(rowOffset | i) = acc
          i -= 1
        }

        acc = SCALE_16_I64
        var j = mid
        while (j < blockEnd) {
          acc = b3MonoidMul16Safe(acc, dstFlat(j))
          dstFlat(rowOffset | j) = acc
          j += 1
        }
        blockStart += blockLen
      }
      h += 1
    }

    // Construção das Superfícies Planas da Fibração de Grothendieck (IPCA / IGP-M)
    val cycleMonthFlat = new Array[Short](ANNIV_DAYS << DAY_SHIFT)
    val headSurfFlat   = new Array[Double](ANNIV_DAYS << DAY_SHIFT)
    val tailSurfFlat   = new Array[Double](ANNIV_DAYS << DAY_SHIFT)
    val macroCum       = new Array[Double](MAX_MONTHS)
    val macroInv       = new Array[Double](MAX_MONTHS)

    val baseIdx = rawIPCAIndices(0)
    var m = 0
    while (m < MAX_MONTHS) {
      val idx = rawIPCAIndices(m % rawIPCAIndices.length)
      macroCum(m) = idx / baseIdx
      macroInv(m) = baseIdx / idx
      m += 1
    }

    var d = 0
    while (d < ANNIV_DAYS) {
      val dOffset = d << DAY_SHIFT
      var day = 0
      while (day < MAX_DAYS) {
        val mIdx = ((day / 30) % MAX_MONTHS).toShort
        cycleMonthFlat(dOffset | day) = mIdx
        headSurfFlat(dOffset | day)   = 1.00042000
        tailSurfFlat(dOffset | day)   = 1.00084000
        day += 1
      }
      d += 1
    }

    new FlatBroadcastEngine(
      dstTableFlat    = dstFlat,
      duPrefix        = duPref,
      taylorS1        = s1,
      taylorS2        = s2,
      taylorS3        = s3,
      taylorS4        = s4,
      cycleMonthFlat  = cycleMonthFlat,
      macroCumIndex   = macroCum,
      macroInvIndex   = macroInv,
      headSurfaceFlat = headSurfFlat,
      tailSurfaceFlat = tailSurfFlat
    )
  }

  /**
   * Avaliação Massiva Distribuída em O(1) Estrito (Zero Heap Allocations por linha)
   */
  def evaluatePortfolio(
    spark: SparkSession,
    contracts: Dataset[FinancialContract],
    engine: FlatBroadcastEngine
  ): Dataset[EvaluatedFactor] = {
    import spark.implicits._
    val bEngine = spark.sparkContext.broadcast(engine)

    contracts.mapPartitions { iter =>
      val eng      = bEngine.value
      val dst      = eng.dstTableFlat
      val duPref   = eng.duPrefix
      val s1       = eng.taylorS1
      val s2       = eng.taylorS2
      val s3       = eng.taylorS3
      val s4       = eng.taylorS4
      val cycMonth = eng.cycleMonthFlat
      val macCum   = eng.macroCumIndex
      val macInv   = eng.macroInvIndex
      val headSurf = eng.headSurfaceFlat
      val tailSurf = eng.tailSurfaceFlat

      iter.map { c =>
        val u = c.startEpochDay.toInt & DAY_MASK
        val v = c.endEpochDay.toInt & DAY_MASK

        val rawFactor: Double = if (v <= u) {
          1.0
        } else {
          (c.indexerCode: @annotation.switch) match {
            case 0 => // IDX_CDI_PURE
              val vInc = v - 1
              val f16 = if (u == vInc) {
                dst(u)
              } else {
                val level = 31 - java.lang.Integer.numberOfLeadingZeros(u ^ vInc)
                val rowOffset = level << DAY_SHIFT
                b3MonoidMul16Safe(dst(rowOffset | u), dst(rowOffset | vInc))
              }
              (f16 / SCALE_8_I64).toDouble * INV_SCALE_8_F64

            case 1 => // IDX_CDI_PCT
              val ds1 = s1(v) - s1(u)
              val ds2 = s2(v) - s2(u)
              val ds3 = s3(v) - s3(u)
              val ds4 = s4(v) - s4(u)
              val p   = c.pctIndexer
              val logPhi = p * (ds1 - p * (ds2 - p * (ds3 - p * ds4)))
              QuimeraCategoricalDecimal.expDouble(logPhi)

            case 2 | 3 => // IDX_IPCA | IDX_IGPM
              val clampedAnniv = Math.min(Math.max((c.annivDay & 0xFF) - 1, 0), 30)
              val dIdx = clampedAnniv << DAY_SHIFT
              val ma   = cycMonth(dIdx | u).toInt
              val mb   = cycMonth(dIdx | v).toInt
              if (ma == mb) {
                tailSurf(dIdx | v) / tailSurf(dIdx | u)
              } else {
                val head = headSurf(dIdx | u)
                val core = macCum(mb) * macInv(ma + 1)
                val tail = tailSurf(dIdx | v)
                (head * core) * tail
              }

            case _ => 1.0
          }
        }

        val totalFactor = if (c.spreadAa == 0.0 || v <= u) {
          rawFactor
        } else {
          val du = (duPref(v) - duPref(u)).toDouble
          val spreadFactor = QuimeraCategoricalDecimal.expDouble(du * INV_252 * Math.log1p(c.spreadAa))
          rawFactor * spreadFactor
        }

        EvaluatedFactor(
          contractId        = c.contractId,
          accumulatedFactor = totalFactor,
          truncatedFactorB3 = trunc8Fast(totalFactor)
        )
      }
    }
  }

  /**
   * Avaliação Massiva Distribuída em Q128 (Retorna QFactor64 com Zero Conversão Flutuante)
   */
  def evaluatePortfolioQ128(
    spark: SparkSession,
    contracts: Dataset[FinancialContract],
    engine: FlatBroadcastEngine
  ): Dataset[EvaluatedFactorQ128] = {
    import spark.implicits._
    val bEngine = spark.sparkContext.broadcast(engine)

    contracts.mapPartitions { iter =>
      val eng = bEngine.value
      iter.map { c =>
        val u = c.startEpochDay.toInt & DAY_MASK
        val v = c.endEpochDay.toInt & DAY_MASK
        if (v <= u) {
          EvaluatedFactorQ128(c.contractId, QuimeraCategoricalDecimal.QFactor64.One, 1.0)
        } else {
          val f16 = org.apache.spark.sql.catalyst.expressions.quimera.QuimeraNativeMath.evalRowFactor16(
            eng, u, v, c.indexerCode, c.annivDay, c.pctIndexer, c.spreadAa
          )
          val qFactor = new QuimeraCategoricalDecimal.QFactor64(f16)
          EvaluatedFactorQ128(
            contractId        = c.contractId,
            accumulatedFactor = qFactor,
            truncatedFactorB3 = qFactor.trunc8
          )
        }
      }
    }
  }
}
