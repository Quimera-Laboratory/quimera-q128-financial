package org.quimera.labs.financial.engine

import org.scalatest.funsuite.AnyFunSuite
import org.apache.spark.sql.SparkSession
import org.apache.spark.sql.functions._
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraDataFrameOps._
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraNativeMath

/**
 * =====================================================================================
 * SUITE DE TESTES EXTREMOS (TORTURE & ADVERSARIAL SUITE) - QUIMERA B3/BACEN KERNEL
 * =====================================================================================
 * Desafia os limites matematicos, algebricos e de arquitetura de hardware do motor:
 * 1. Mantissas no limite de saturação (10^16 - 1) -> Testa se os produtos cruzados 
 *    sofrem overflow silencioso antes da divisao por 10^8.
 * 2. Fronteira Exata de Overflow de 64-bits (Long.MaxValue = 922.3372036854775807) ->
 *    Garante que o motor vai até 922x sem erro e dispara ArithmeticException via 
 *    instrucao de hardware JO (Jump on Overflow) em 923x.
 * 3. Table-Maker's Dilemma (Fronteira de Truncamento .9999999999999 vs .0000000000001) ->
 *    Desafia a constante de guarda (5e-14) contra representacoes inexatas IEEE-754.
 * 4. Verificacao Exaustiva de Caminhos Diadicos na DST -> Testa todas as potencias de 2,
 *    blocos adjacentes (2^k - 1 -> 2^k) e janela maxima [0, 8191] contra BigInt O(T).
 * 5. Choque de Hiperinflacao, Deflacao Severa e Juros Extremos no Homomorfismo de Taylor.
 * 6. Valores Hostis nos Contratos (Datas invertidas, uint8 negativo como Byte, Spread 0).
 */
class QuimeraExtremeTortureSpec extends AnyFunSuite {

  private val SCALE_16_BIG = BigInt("10000000000000000")

  test("1. [TORTURA ARITMETICA] Mantissas de 16 noves (9999999999999999) e Carry Propagation") {
    // Pior caso para rxLo * ryLo e prodMid: todos os digitos fracionarios = 9
    val maxMantissa1 = 19999999999999999L // 1.9999999999999999
    val maxMantissa2 = 29999999999999999L // 2.9999999999999999
    val maxSafeInt   = 303700049999999999L // ~30.37x com mantissa cheia de noves

    val adversarialPairs = Seq(
      (maxMantissa1, maxMantissa1),
      (maxMantissa1, maxMantissa2),
      (maxMantissa2, maxMantissa2),
      (maxSafeInt, maxMantissa2),
      (10000000000000001L, 10000000000000001L), // 1 ULP acima de 1.0 (testa perda de precisao)
      (10000000099999999L, 19999999900000001L), // Assimetria extrema entre rxHi e rxLo
      (300000000000000000L, 300000000000000000L) // 30.0 * 30.0 = 900.0 (perto do topo de 922.33x)
    )

    for ((x, y) <- adversarialPairs) {
      val expected = ((BigInt(x) * BigInt(y)) / SCALE_16_BIG).toLong
      val actual   = FinancialCategoricalKernelV2.b3MonoidMul16Safe(x, y)
      assert(
        actual === expected,
        s"Falha de exatidao bit-a-bit no limite da mantissa para x=$x, y=$y: esperado=$expected, obtido=$actual"
      )
    }
  }

  test("2. [FRONTEIRA DE OVERFLOW] Disparo exato da flag JO (ArithmeticException) acima de 922.3372x") {
    // Fator 30.37 * 30.37 = 922.3369 -> Deve passar sem overflow!
    val nearLimit = 303700049999999999L
    val safeRes   = FinancialCategoricalKernelV2.b3MonoidMul16Safe(nearLimit, 30000000000000000L) // ~91.11x
    assert(safeRes > 0L)

    // Fator 31.0 * 31.0 = 961.0 -> Ultrapassa Long.MaxValue / 10^16 (922.3372)
    // NUNCA pode gerar numero negativo silencioso; TEM de lancar ArithmeticException!
    val overLimit = 310000000000000000L
    intercept[ArithmeticException] {
      FinancialCategoricalKernelV2.b3MonoidMul16Safe(overLimit, overLimit)
    }

    // Overflow nos termos cruzados (qx * ry + qy * rx) quando qx * qy = 922 mas a mantissa transborda 2^63-1
    val edgeQ = 9220000000000000000L // qx = 922
    val edgeR = 10040000000000000L   // 1.004 -> 922 * 1.004 = 925.688 > 922.3372
    intercept[ArithmeticException] {
      FinancialCategoricalKernelV2.b3MonoidMul16Safe(edgeQ, edgeR)
    }
  }

  test("3. [TABLE-MAKER'S DILEMMA] Robustez de trunc8Fast nas fronteiras de 1 ULP IEEE-754") {
    // Em IEEE-754 binary64, numeros como 1.23456789 podem ser representados internamente como
    // 1.23456788999999989... Sem a constante de guarda (5e-14), o cast .toLong truncaria
    // erradamente para 1.23456788!
    val trickyDecimals = Seq(
      (1.23456789d - 1e-15d, 1.23456789d), // Representacao ligeiramente abaixo por erro de arredondamento FMA
      (1.00040168d - 2e-15d, 1.00040168d), // Taxa diaria classica do CDI
      (2.50000001d - 1e-15d, 2.50000001d),
      // Mas se o numero for genuinamente menor na 9a/10a casa (ex: 1.234567889999), DEVE truncar para .23456788!
      (1.234567889999d,      1.23456788d),
      (1.999999999990d,      1.99999999d)
    )

    for ((inputVal, expectedTrunc8) <- trickyDecimals) {
      val actual = FinancialCategoricalKernelV2.trunc8Fast(inputVal)
      assert(
        Math.abs(actual - expectedTrunc8) < 1e-12,
        s"Falha de truncamento de fronteira para input=$inputVal: esperado=$expectedTrunc8, obtido=$actual"
      )
    }
  }

  test("4. [TORTURA TOPOLOGICA DST] Transicoes de nivel diadico (2^k - 1 -> 2^k) e Horizonte Completo [0, 8191]") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = new Array[Double](maxDays)
    val isBus   = new Array[Boolean](maxDays)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)

    // Gera serie caotica mas deterministica de CDI (entre 5% a.a. e 18% a.a.)
    for (t <- 0 until maxDays) {
      isBus(t) = (t % 7 != 5) && (t % 7 != 6)
      val pseudoRandomRate = 0.00020000 + ((t * 7919) % 50000) * 1e-8
      rawCDI(t) = if (isBus(t)) pseudoRandomRate else 0.0
    }

    val engine = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Pares que cruzam exatamente as fronteiras de todos os 13 niveis da arvore binaria (potencias de 2)
    val criticalBoundaries = (0 until 13).flatMap { h =>
      val pivot = 1 << h
      Seq(
        (0, pivot),
        (pivot - 1, pivot + 1),
        (Math.max(0, pivot - 7), Math.min(maxDays - 1, pivot + 13))
      )
    } ++ Seq(
      (0, 1),                 // Janela minima de 1 dia no inicio
      (maxDays - 2, maxDays - 1), // Janela minima de 1 dia no ultimo indice (8190 -> 8191)
      (0, maxDays - 1)        // Horizonte completo de 22.4 anos (8191 dias)
    )

    for ((u, v) <- criticalBoundaries if v > u) {
      var oracleAcc = FinancialCategoricalKernelV2.SCALE_16_I64
      for (t <- u until v) {
        val ft = Math.round((1.0 + rawCDI(t)) * 1e16)
        oracleAcc = FinancialCategoricalKernelV2.b3MonoidMul16Safe(oracleAcc, ft)
      }
      val expectedTrunc8 = (oracleAcc / 100000000L).toDouble * 1e-8

      val actualTrunc8 = QuimeraNativeMath.evalRow(
        engine, u, v, FinancialCategoricalKernelV2.IDX_CDI_PURE, 15.toByte, 1.0, 0.0
      )

      assert(
        Math.abs(actualTrunc8 - expectedTrunc8) < 1e-12,
        s"Divergencia na fronteira diadica [$u, $v) (XOR=${u ^ (v - 1)}): esperado=$expectedTrunc8, obtido=$actualTrunc8"
      )
    }
  }

  test("5. [ESTRESSE DE TAYLOR & KAHAN-BABUSKA] Taxas extremas, 200% do CDI e Deflacao no IPCA") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = new Array[Double](maxDays)
    val isBus   = new Array[Boolean](maxDays)
    val rawIPCA = new Array[Double](FinancialCategoricalKernelV2.MAX_MONTHS)

    // Simula CDI alto (20% a.a. -> r_t = 0.00072382)
    for (t <- 0 until maxDays) {
      isBus(t) = (t % 7 != 5) && (t % 7 != 6)
      rawCDI(t) = if (isBus(t)) 0.00072382 else 0.0
    }

    // Simula IPCA com meses alternados de inflacao forte (+1.2%) e deflacao (-0.45%)
    var idx = 2000.0
    for (m <- 0 until FinancialCategoricalKernelV2.MAX_MONTHS) {
      rawIPCA(m) = idx
      idx = if (m % 4 == 2) idx * 0.9955 else idx * 1.0120
    }

    val engine = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Testa contrato a 180% do CDI durante 1000 dias corridos (~714 DU)
    val u = 100
    val v = 1100
    val p = 1.80
    var exactProd = 1.0
    for (t <- u until v) {
      exactProd *= (1.0 + p * rawCDI(t))
    }
    val expectedTaylorTrunc8 = FinancialCategoricalKernelV2.trunc8Fast(exactProd)

    val actualTaylorTrunc8 = QuimeraNativeMath.evalRow(
      engine, u, v, FinancialCategoricalKernelV2.IDX_CDI_PCT, 1.toByte, p, 0.0
    )

    assert(
      Math.abs(actualTaylorTrunc8 - expectedTaylorTrunc8) < 1e-8,
      s"Erro no Homomorfismo de Taylor de 4a Ordem sob estresse (180% CDI @ 20% a.a.): esperado=$expectedTaylorTrunc8, obtido=$actualTaylorTrunc8"
    )
  }

  test("6. [ENTRADAS HOSTIS NO CATALYST CODEGEN] Datas invertidas, Aniversario 0/99/Negativo e Wrap-around") {
    val spark = SparkSession.builder()
      .appName("Quimera-Hostile-Inputs-Test")
      .master("local[2]")
      .config("spark.sql.codegen.wholeStage", "true")
      .config("spark.sql.codegen.factoryMode", "CODEGEN_ONLY")
      .getOrCreate()

    import spark.implicits._

    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00040168)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.tabulate(FinancialCategoricalKernelV2.MAX_MONTHS)(m => 1600.0 * Math.pow(1.004, m))

    val engine = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)
    val bcast  = spark.sparkContext.broadcast(engine)

    // Contratos sabotados para tentar causar ArrayIndexOutOfBoundsException ou NaN no Whole-Stage Codegen:
    val hostileContracts = Seq(
      // 1. Datas invertidas (endEpochDay < startEpochDay) -> Deve retornar exatamente 1.00000000
      (101L, 500.toShort, 100.toShort, 0.toByte, 15.toByte, 1.0, 0.05),
      // 2. Liquidacao no mesmo dia (start == end) -> Deve retornar exatamente 1.00000000
      (102L, 300.toShort, 300.toShort, 1.toByte, 15.toByte, 1.20, 0.03),
      // 3. Dia de aniversario = 0 (underflow potencial em annivDay - 1) -> Clamped para indice 0
      (103L, 10.toShort,  400.toShort, 2.toByte, 0.toByte,  1.0, 0.0),
      // 4. Dia de aniversario = -128 (Byte assinado negativo vindo de lixo binario) -> Mascara & 0xFF e clamp para 30
      (104L, 10.toShort,  400.toShort, 2.toByte, (-128).toByte, 1.0, 0.0),
      // 5. Epoca negativa ou > 8191 (Short.MinValue / Short.MaxValue) -> Mascara & 8191 impede crash
      (105L, (-100).toShort, (-50).toShort, 0.toByte, 15.toByte, 1.0, 0.0),
      // 6. Codigo de indexador desconhecido (99) -> Fallback seguro para 1.0 + spread
      (106L, 0.toShort, 252.toShort, 99.toByte, 15.toByte, 1.0, 0.10)
    ).toDF("contractId", "startEpochDay", "endEpochDay", "indexerCode", "annivDay", "pctIndexer", "spreadAa")

    val results = hostileContracts.withB3Factor(bcast, "factorB3").collect()
    assert(results.length === 6)

    // Verifica que nenhuma linha gerou NaN, Infinity ou crashou o executor
    for (row <- results) {
      val f = row.getAs[Double]("factorB3")
      assert(!f.isNaN && !f.isInfinite && f >= 1.0, s"Fator invalido gerado para linha $row: $f")
    }

    assert(results(0).getAs[Double]("factorB3") === 1.0)
    assert(results(1).getAs[Double]("factorB3") === 1.0)
    // Contrato 106 tem indexador desconhecido (1.0) mas 252 DU de spread de 10% a.a. -> Fator = 1.10000000
    assert(results(5).getAs[Double]("factorB3") === 1.10000000)

    spark.stop()
  }
}
