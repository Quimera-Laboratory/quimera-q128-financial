package org.quimera.labs.financial.engine

import org.scalatest.funsuite.AnyFunSuite
import org.apache.spark.sql.SparkSession
import org.apache.spark.sql.functions._
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraDataFrameOps._
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraNativeMath

/**
 * =====================================================================================
 * OS 20 CENARIOS DE BORDA "EXTREMO DO EXTREMO" (ADVERSARIAL TORTURE SUITE v3)
 * =====================================================================================
 * Projetados especificamente para tentar quebrar a aritmetica de 128-bits emulada,
 * expor nao-associatividade na Disjoint Sparse Table (DST), provocar cancelamento
 * catastrofico em IEEE-754 (Kahan-Babuska), testar limites de indices na Fibracao
 * de Grothendieck e sabotar o bytecode gerado pelo Catalyst Whole-Stage Codegen.
 */
class QuimeraTwentyExtremeScenariosSpec extends AnyFunSuite {

  private val SCALE_16_BIG = BigInt("10000000000000000")
  private val SCALE_16_L   = 10000000000000000L

  // -----------------------------------------------------------------------------------
  // BLOCO I: ARITMETICA DE PONTO FIXO 128-BITS & MONOIDE B3 (CENARIOS 1 A 5)
  // -----------------------------------------------------------------------------------

  test("Cenario 01: [QUANTUM DUST] Produto de dois fatores de 1 ULP (1 + 10^-16) -> Aniquilacao Sub-Quantica") {
    // (1 + 10^-16) * (1 + 10^-16) = 1 + 2*10^-16 + 10^-32.
    // O termo 10^-32 deve ser truncado para zero sem afetar o carry de 2*10^-16.
    val onePlusUlp = SCALE_16_L + 1L
    val actual     = FinancialCategoricalKernelV2.b3MonoidMul16Safe(onePlusUlp, onePlusUlp)
    val expected   = SCALE_16_L + 2L
    assert(actual === expected)
  }

  test("Cenario 02: [CARRY CASCADE] Propagacao de vai-um em cascata de prodLo -> prodMid -> fracCarry -> intPart") {
    // Escolhemos rx e ry tais que rxLo * ryLo gere o maior carry possivel e prodMid cruze exatamente 10^8
    val x = 19999999999999999L // 1.99999999_99999999
    val y = 19999999999999999L // 1.99999999_99999999
    val expected = ((BigInt(x) * BigInt(y)) / SCALE_16_BIG).toLong // 3.9999999999999996
    val actual   = FinancialCategoricalKernelV2.b3MonoidMul16Safe(x, y)
    assert(actual === expected)
  }

  test("Cenario 03: [MAX LONG ROOF] Operacao a exatos 1 ULP abaixo de Long.MaxValue (922.3372036854775807)") {
    // Long.MaxValue = 9223372036854775807L. Multiplicado pela identidade 1.0 (10^16),
    // nao pode estourar em nenhum termo intermediario e deve retornar exatamente Long.MaxValue!
    val maxLong  = Long.MaxValue
    val identity = SCALE_16_L
    val actual   = FinancialCategoricalKernelV2.b3MonoidMul16Safe(maxLong, identity)
    assert(actual === maxLong)
    assert(FinancialCategoricalKernelV2.b3MonoidMul16Safe(identity, maxLong) === maxLong)
  }

  test("Cenario 04: [CROSS-TERM OVERFLOW] qx * qy cabe em Long, mas qx * ry + qy * rx transborda 2^63 - 1") {
    // qx = 922, qy = 1 -> qx * qy * 10^16 = 9.22 * 10^18 (Cabe em Long.MaxValue = 9.223372 * 10^18).
    // Mas se ry = 0.004 * 10^16, o termo cruzado qx * ry = 922 * 0.004 = 3.688, somando 925.688 > 922.3372!
    val x = 9220000000000000000L // 922.0
    val y = 10040000000000000L   // 1.004
    intercept[ArithmeticException] {
      FinancialCategoricalKernelV2.b3MonoidMul16Safe(x, y)
    }
  }

  test("Cenario 05: [DEFLACAO EXTREMA SUB-UNITARIA] Fator acumulado < 1.0 (qx = 0, rx > 0) sob IGP-M negativo") {
    // Se um indice acumular queda de 50% (fator 0.5000000000000000 -> qx = 0, rx = 5 * 10^15),
    // testa se a decomposicao funciona quando a parte inteira qx e qy sao ZERO!
    val half1 = 5000000000000000L // 0.50
    val half2 = 5000000000000000L // 0.50
    val actual = FinancialCategoricalKernelV2.b3MonoidMul16Safe(half1, half2)
    assert(actual === 2500000000000000L) // 0.25 exato!
  }

  // -----------------------------------------------------------------------------------
  // BLOCO II: TOPOLOGIA DA DISJOINT SPARSE TABLE - DST (CENARIOS 6 A 10)
  // -----------------------------------------------------------------------------------

  test("Cenario 06: [GRANDE Cisma DIADICO] Transicao central da arvore [4095, 4097) onde XOR = 8191 (Todos os 13 bits = 1)") {
    // u = 4095 (0111111111111_2) e v - 1 = 4096 (1000000000000_2).
    // u ^ (v - 1) = 8191 (1111111111111_2) -> Forca o salto imediato para o nivel mais alto (level = 12) para apenas 2 dias!
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.tabulate(maxDays)(t => 0.00030000 + (t % 97) * 1e-7)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    val f4095 = Math.round((1.0 + rawCDI(4095)) * 1e16)
    val f4096 = Math.round((1.0 + rawCDI(4096)) * 1e16)
    val expected = (FinancialCategoricalKernelV2.b3MonoidMul16Safe(f4095, f4096) / 100000000L).toDouble * 1e-8

    val actual = QuimeraNativeMath.evalRow(eng, 4095, 4097, 0.toByte, 15.toByte, 1.0, 0.0)
    assert(Math.abs(actual - expected) === 0.0)
  }

  test("Cenario 07: [HORIZONTE MAXIMO DE 22.4 ANOS] Janela [0, 8191) cobrindo a totalidade da matriz DST") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00025000)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    var seqAcc = SCALE_16_L
    for (t <- 0 until 8191) {
      seqAcc = FinancialCategoricalKernelV2.b3MonoidMul16Safe(seqAcc, eng.dstTableFlat(t))
    }
    val expected = (seqAcc / 100000000L).toDouble * 1e-8
    val actual   = QuimeraNativeMath.evalRow(eng, 0, 8191, 0.toByte, 15.toByte, 1.0, 0.0)
    assert(Math.abs(actual - expected) <= 1e-8)
  }

  test("Cenario 08: [FERIADO PERPETUO / PANDEMIA] 1000 dias consecutivos sem dias uteis (isBusinessDay = false)") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.0)
    val isBus   = Array.fill(maxDays)(false) // Zero dias uteis!
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Mesmo com spreadAa = 15% a.a. e 150% do CDI, como DU = 0 e r_t = 0, o fator DEVE ser cravado em 1.00000000!
    val fCdiPure = QuimeraNativeMath.evalRow(eng, 100, 1100, 0.toByte, 15.toByte, 1.0, 0.15)
    val fCdiPct  = QuimeraNativeMath.evalRow(eng, 100, 1100, 1.toByte, 15.toByte, 1.5, 0.15)
    assert(fCdiPure === 1.00000000d)
    assert(fCdiPct  === 1.00000000d)
  }

  test("Cenario 09: [IMPULSO DIRAC NO PIVOT] Taxa 0% em 8190 dias e choque de +5% num unico dia exatamente no pivo 2048") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.0)
    rawCDI(2048) = 0.05000000 // Choque isolado no dia 2048
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Qualquer intervalo que inclua 2048 deve dar 1.05; qualquer intervalo que termine em 2048 ou comece em 2049 deve dar 1.0!
    assert(QuimeraNativeMath.evalRow(eng, 100, 2048, 0.toByte, 15.toByte, 1.0, 0.0) === 1.00000000d)
    assert(QuimeraNativeMath.evalRow(eng, 100, 2049, 0.toByte, 15.toByte, 1.0, 0.0) === 1.05000000d)
    assert(QuimeraNativeMath.evalRow(eng, 2048, 5000, 0.toByte, 15.toByte, 1.0, 0.0) === 1.05000000d)
    assert(QuimeraNativeMath.evalRow(eng, 2049, 5000, 0.toByte, 15.toByte, 1.0, 0.0) === 1.00000000d)
  }

  test("Cenario 10: [SINGLETON BOUNDARY] Operacao de 1 unico dia no ultimo slot enderecavel da tabela [8190, 8191)") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.0)
    rawCDI(8190) = 0.00065432
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    val actual = QuimeraNativeMath.evalRow(eng, 8190, 8191, 0.toByte, 15.toByte, 1.0, 0.0)
    assert(actual === 1.00065432d)
  }

  // -----------------------------------------------------------------------------------
  // BLOCO III: SOMA COMPENSADA DE KAHAN-BABUSKA & JATOS DE TAYLOR (CENARIOS 11 A 14)
  // -----------------------------------------------------------------------------------

  test("Cenario 11: [CANCELAMENTO CATASTROFICO IEEE-754] Taxa gigante no dia 0 seguida de 8000 micro-taxas de 10^-8") {
    // Sem Kahan-Babuska, somar 10^-8 a um acumulador grande perde os bits baixos da mantissa IEEE-754.
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(1e-8)
    rawCDI(0)   = 0.50 // Salto enorme no dia 0 para deslocar o expoente de ponto flutuante
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Consulta o intervalo [1, 8001) que NAO inclui o dia 0, mas subtrai s1(8001) - s1(1)!
    // 8000 dias * 10^-8 = 0.00008000 -> Fator = exp(0.00008) ~ 1.00008000
    val actual = QuimeraNativeMath.evalRow(eng, 1, 8001, 1.toByte, 15.toByte, 1.0, 0.0)
    assert(actual === 1.00008000d)
  }

  test("Cenario 12: [ZERO PERCENT CDI] Contrato estruturado com pctIndexer = 0.0% mas Spread = 12% a.a.") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00050000)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Em 252 DU, com 0% do CDI + 12% de spread, o fator deve ser exatamente 1.12000000!
    val actual = QuimeraNativeMath.evalRow(eng, 100, 352, 1.toByte, 15.toByte, 0.0, 0.12)
    assert(actual === 1.12000000d)
  }

  test("Cenario 13: [SUPER-LEVERAGED CDI] Contrato alavancado a 300% do CDI (p = 3.0) em regime de juros altos") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00055000)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    val p = 3.0
    var exact = 1.0
    for (_ <- 0 until 252) exact *= (1.0 + p * 0.00055000)
    val expected = FinancialCategoricalKernelV2.trunc8Fast(exact)
    val actual   = QuimeraNativeMath.evalRow(eng, 0, 252, 1.toByte, 15.toByte, p, 0.0)
    assert(Math.abs(actual - expected) <= 1e-8)
  }

  test("Cenario 14: [DESAGIO / SPREAD NEGATIVO] Operacao com spread negativo (-2.50% a.a.) via Math.log1p") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.0)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // 252 DU com spread de -2.50% a.a. -> Fator = 1.0 - 0.025 = 0.97500000
    val actual = QuimeraNativeMath.evalRow(eng, 0, 252, 0.toByte, 15.toByte, 1.0, -0.025)
    assert(actual === 0.97500000d)
  }

  // -----------------------------------------------------------------------------------
  // BLOCO IV: FIBRACAO DE GROTHENDIECK - IPCA / IGP-M (CENARIOS 15 A 17)
  // -----------------------------------------------------------------------------------

  test("Cenario 15: [INTRACICLO DE 1 DIA] Emissao e liquidacao dentro do mesmo mes de aniversario (ma == mb)") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.0)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(2000.0)
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Dias 5 e 10 pertencem ambos ao ciclo mensal 0 (5 / 30 == 0 e 10 / 30 == 0 -> ma == mb == 0)
    // Como tailSurface e constante no mock de buildEngine, tail(v) / tail(u) = 1.00000000
    val actual = QuimeraNativeMath.evalRow(eng, 5, 10, 2.toByte, 15.toByte, 1.0, 0.0)
    assert(actual === 1.00000000d)
  }

  test("Cenario 16: [TRANSICAO IMEDIATA DE ANIVERSARIO] Operacao que cruza exatamente 1 fronteira mensal (mb == ma + 1)") {
    // Quando mb == ma + 1, o nucleo macroCumIndex(mb) * macroInvIndex(ma + 1) avalia
    // macroCumIndex(ma + 1) * macroInvIndex(ma + 1) == 1.0, deixando apenas Head * Tail!
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.0)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.tabulate(FinancialCategoricalKernelV2.MAX_MONTHS)(m => 1000.0 * (1.0 + m * 0.01))
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Dia 29 (m=0) para Dia 31 (m=1) -> mb = 1, ma + 1 = 1
    val actual   = QuimeraNativeMath.evalRow(eng, 29, 31, 2.toByte, 15.toByte, 1.0, 0.0)
    val expected = FinancialCategoricalKernelV2.trunc8Fast(1.00042000 * 1.00084000)
    assert(actual === expected)
  }

  test("Cenario 17: [COLAPSO DE DEFLACAO SEVERA IGP-M] Queda de 30% no numero-indice entre ma e mb") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.0)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)
    rawIPCA(1)  = 1000.0
    rawIPCA(10) = 700.0 // Queda de 30% no indice acumulado!
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // u = 10 (ma = 0 -> ma + 1 = 1), v = 305 (mb = 10)
    val actual   = QuimeraNativeMath.evalRow(eng, 10, 305, 3.toByte, 31.toByte, 1.0, 0.0)
    val expected = FinancialCategoricalKernelV2.trunc8Fast(1.00042000 * (700.0 / 1000.0) * 1.00084000)
    assert(actual === expected)
  }

  // -----------------------------------------------------------------------------------
  // BLOCO V: TORTURA DO CATALYST WHOLE-STAGE CODEGEN & TUNGSTEN (CENARIOS 18 A 20)
  // -----------------------------------------------------------------------------------

  test("Cenario 18: [BYTECODE FUSION TORTURE] Encadeamento de multiplas colunas QuimeraFactorExpression no mesmo Stage") {
    val spark = SparkSession.builder()
      .appName("Quimera-MultiColumn-Fusion-Torture")
      .master("local[2]")
      .config("spark.sql.codegen.wholeStage", "true")
      .config("spark.sql.codegen.factoryMode", "CODEGEN_ONLY")
      .getOrCreate()

    import spark.implicits._

    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val eng = FinancialCategoricalKernelV2.buildEngine(
      Array.fill(maxDays)(0.00040168),
      Array.fill(maxDays)(true),
      Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(2000.0)
    )
    val bcast = spark.sparkContext.broadcast(eng)

    // Testa se ctx.freshName("u") e ctx.addMutableState evitam colisao de variaveis Java
    // quando o utilizador injeta DUAS ou MAIS colunas de fator B3 no mesmo SELECT/Project!
    val df = Seq((1L, 100.toShort, 604.toShort, 0.toByte, 1.toByte, 15.toByte, 1.15, 0.0))
      .toDF("id", "startEpochDay", "endEpochDay", "idxCdiPure", "idxCdiPct", "annivDay", "pctIndexer", "spreadAa")

    val dfDual = df
      .withB3Factor(bcast, outputColName = "factorPure", indexerCodeCol = "idxCdiPure")
      .withB3Factor(bcast, outputColName = "factorPct",  indexerCodeCol = "idxCdiPct")

    val row = dfDual.collect()(0)
    assert(row.getAs[Double]("factorPure") === 1.22434507d)
    assert(row.getAs[Double]("factorPct")  > row.getAs[Double]("factorPure"))

    spark.stop()
  }

  test("Cenario 19: [PARTICOES VAZIAS & SKEW EXTREMO] 99 particoes vazias e 1 particao concentrada") {
    val spark = SparkSession.builder()
      .appName("Quimera-Empty-Partitions-Torture")
      .master("local[4]")
      .config("spark.sql.codegen.wholeStage", "true")
      .getOrCreate()

    import spark.implicits._

    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val eng = FinancialCategoricalKernelV2.buildEngine(
      Array.fill(maxDays)(0.00040168),
      Array.fill(maxDays)(true),
      Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(2000.0)
    )
    val bcast = spark.sparkContext.broadcast(eng)

    val dfSkewed = spark.range(0L, 100L, 1L, 100)
      .filter(col("id") < 5L) // Deixa 95% das particoes completamente vazias!
      .select(
        col("id").alias("contractId"),
        lit(100.toShort).alias("startEpochDay"),
        lit(604.toShort).alias("endEpochDay"),
        lit(0.toByte).alias("indexerCode"),
        lit(15.toByte).alias("annivDay"),
        lit(1.0).alias("pctIndexer"),
        lit(0.0).alias("spreadAa")
      )
      .withB3Factor(bcast, "factorB3")

    val rows = dfSkewed.collect()
    assert(rows.length === 5)
    assert(rows.forall(_.getAs[Double]("factorB3") === 1.22434507d))

    spark.stop()
  }

  test("Cenario 20: [CAOS ADVERSARIAL FUZZING] 10.000 combinacoes pseudo-aleatorias contra Oraculo BigDecimal") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.tabulate(maxDays)(t => ((t * 131071) % 60000) * 1e-8)
    val isBus   = Array.tabulate(maxDays)(t => (t % 7 != 5) && (t % 7 != 6))
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1500.0)
    val eng     = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    val rng = new java.util.Random(42L)
    for (_ <- 1 to 10000) {
      val u = rng.nextInt(maxDays - 2)
      val v = u + 1 + rng.nextInt(Math.min(500, maxDays - 1 - u))

      // Oraculo BigInt passo a passo
      var oracle16 = SCALE_16_BIG
      for (t <- u until v) {
        val ft = BigInt(Math.round((1.0 + rawCDI(t)) * 1e16))
        oracle16 = (oracle16 * ft) / SCALE_16_BIG
      }
      val expectedTrunc8 = (oracle16 / BigInt(100000000L)).toDouble * 1e-8
      val actualTrunc8   = QuimeraNativeMath.evalRow(eng, u, v, 0.toByte, 15.toByte, 1.0, 0.0)

      assert(
        Math.abs(actualTrunc8 - expectedTrunc8) <= 1e-8,
        s"Fuzzing falhou em [$u, $v): esperado=$expectedTrunc8, obtido=$actualTrunc8"
      )
    }
  }
}
