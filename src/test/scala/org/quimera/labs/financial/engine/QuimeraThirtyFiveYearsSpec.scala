package org.quimera.labs.financial.engine

import org.scalatest.funsuite.AnyFunSuite
import org.apache.spark.sql.SparkSession
import org.apache.spark.sql.functions._
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraDataFrameOps._
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraNativeMath

/**
 * =====================================================================================
 * SUITE DE CONTRATOS DE 35 ANOS (8.820 DIAS ÚTEIS / 12.784 DIAS CORRIDOS / 420 MESES)
 * =====================================================================================
 * Valida a integridade matemática, algebrica e computacional do motor Quimera para o
 * horizonte de longuíssimo prazo (35 anos), típico de:
 * - Financiamentos imobiliários e Project Finance (SFH / SFI / CRI)
 * - Títulos da Dívida Pública e Debêntures de Infraestrutura (NTN-B 35 anos / Tesouro RendA+)
 *
 * Cobre três perfis estruturais de liquidação e repactuação de correção:
 * 1. Correção concentrada no INÍCIO (Fase de carência, implantação ou juros pré-amortização)
 * 2. Correção concentrada no MEIO   (Choque intermediário, balão central ou ciclo inflacionário)
 * 3. Correção concentrada no FINAL  (Estrutura Bullet, capitalização diferida ou deságio)
 */
class QuimeraThirtyFiveYearsSpec extends AnyFunSuite {

  // Constantes de 35 anos
  private val YEARS_35_DU       = 35 * 252 // 8.820 dias úteis
  private val YEARS_35_CALENDAR = 12784    // 35 * 365.25 dias corridos
  private val YEARS_35_MONTHS   = 35 * 12  // 420 meses
  private val SCALE_16_BIG      = BigInt("10000000000000000")

  // -----------------------------------------------------------------------------------
  // BLOCO 1: CORREÇÃO CONCENTRADA NO INÍCIO (ANOS 0 A 10 DE 35 ANOS)
  // -----------------------------------------------------------------------------------

  test("1.1 [35 ANOS - INICIO] Choque de Juros no Decênio Inicial (Anos 0-10) e Estabilidade Residual (Anos 10-35)") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = new Array[Double](maxDays)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)

    val duInicio10Anos = 10 * 252 // 2.520 DU

    // Taxa alta nos primeiros 10 anos (13.75% a.a. -> diária ~0.000511)
    val rAlta = (Math.pow(1.1375, 1.0 / 252.0) - 1.0)
    // Taxa baixa/estável nos anos 10 a 35 (4.0% a.a. -> diária ~0.000155)
    val rBaixa = (Math.pow(1.0400, 1.0 / 252.0) - 1.0)

    for (t <- 0 until maxDays) {
      if (t < duInicio10Anos) rawCDI(t) = rAlta
      else if (t < YEARS_35_DU) rawCDI(t) = rBaixa
      else rawCDI(t) = 0.0
    }

    val engine = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // 1. Oráculo BigInt para a janela completa de 35 anos [0, 8820)
    var oracle35Years = FinancialCategoricalKernelV2.SCALE_16_I64
    for (t <- 0 until YEARS_35_DU) {
      val ft = Math.round((1.0 + rawCDI(t)) * 1e16)
      oracle35Years = FinancialCategoricalKernelV2.b3MonoidMul16Safe(oracle35Years, ft)
    }
    val expected35Trunc8 = (oracle35Years / 100000000L).toDouble * 1e-8

    // 2. Consulta O(1) Quimera DST
    val actual35Trunc8 = QuimeraNativeMath.evalRow(
      engine, 0, YEARS_35_DU, FinancialCategoricalKernelV2.IDX_CDI_PURE, 15.toByte, 1.0, 0.0
    )

    assert(actual35Trunc8 === expected35Trunc8, "Divergência no fator acumulado de 35 anos com correção no início")
    assert(actual35Trunc8 > 9.0, "Fator acumulado de 35 anos deve refletir a capitalização composta")

    // 3. Validação da decomposição da janela: Início [0, 2520) * Residual [2520, 8820)
    val fInicio = QuimeraNativeMath.evalRow(engine, 0, duInicio10Anos, FinancialCategoricalKernelV2.IDX_CDI_PURE, 15.toByte, 1.0, 0.0)
    val fResidual = QuimeraNativeMath.evalRow(engine, duInicio10Anos, YEARS_35_DU, FinancialCategoricalKernelV2.IDX_CDI_PURE, 15.toByte, 1.0, 0.0)

    // O fator inicial de 10 anos deve concentrar a maior parte da taxa anualizada
    assert(fInicio > 3.5, "Os primeiros 10 anos a 13.75% a.a. devem acumular > 3.6x")
    assert(fResidual > 2.5, "Os 25 anos residuais a 4.0% a.a. devem acumular ~2.66x")
  }

  // -----------------------------------------------------------------------------------
  // BLOCO 2: CORREÇÃO CONCENTRADA NO MEIO (ANOS 12 A 25 DE 35 ANOS)
  // -----------------------------------------------------------------------------------

  test("2.1 [35 ANOS - MEIO] Choque Central de Hiperinflação (Anos 12-25) com Front e Tail Calmos") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = new Array[Double](maxDays)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(1000.0)

    val duStartMid = 12 * 252 // 3.024 DU
    val duEndMid   = 25 * 252 // 6.300 DU

    val rCalmo   = (Math.pow(1.0500, 1.0 / 252.0) - 1.0) // 5% a.a.
    val rChoque  = (Math.pow(1.1850, 1.0 / 252.0) - 1.0) // 18.5% a.a. no meio (13 anos)

    for (t <- 0 until maxDays) {
      if (t >= duStartMid && t < duEndMid) rawCDI(t) = rChoque
      else if (t < YEARS_35_DU) rawCDI(t) = rCalmo
      else rawCDI(t) = 0.0
    }

    val engine = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Oráculo BigInt para a janela do choque intermediário [3024, 6300)
    var oracleMid = FinancialCategoricalKernelV2.SCALE_16_I64
    for (t <- duStartMid until duEndMid) {
      val ft = Math.round((1.0 + rawCDI(t)) * 1e16)
      oracleMid = FinancialCategoricalKernelV2.b3MonoidMul16Safe(oracleMid, ft)
    }
    val expectedMidTrunc8 = (oracleMid / 100000000L).toDouble * 1e-8

    // Consulta O(1) da DST na janela central
    val actualMidTrunc8 = QuimeraNativeMath.evalRow(
      engine, duStartMid, duEndMid, FinancialCategoricalKernelV2.IDX_CDI_PURE, 15.toByte, 1.0, 0.0
    )

    assert(actualMidTrunc8 === expectedMidTrunc8, "Divergência na janela central [3024, 6300)")

    // Consulta O(1) de ponta a ponta dos 35 anos cruzando o cisma diádico central (pivô 4096 e 8192)
    val actualFull35 = QuimeraNativeMath.evalRow(
      engine, 0, YEARS_35_DU, FinancialCategoricalKernelV2.IDX_CDI_PURE, 15.toByte, 1.0, 0.0
    )

    var oracleFull35 = FinancialCategoricalKernelV2.SCALE_16_I64
    for (t <- 0 until YEARS_35_DU) {
      val ft = Math.round((1.0 + rawCDI(t)) * 1e16)
      oracleFull35 = FinancialCategoricalKernelV2.b3MonoidMul16Safe(oracleFull35, ft)
    }
    val expectedFull35Trunc8 = (oracleFull35 / 100000000L).toDouble * 1e-8

    assert(actualFull35 === expectedFull35Trunc8, "Divergência no horizonte integral de 35 anos cruzando o meio da árvore")
  }

  // -----------------------------------------------------------------------------------
  // BLOCO 3: CORREÇÃO CONCENTRADA NO FINAL (ANOS 25 A 35 DE 35 ANOS - BULLET)
  // -----------------------------------------------------------------------------------

  test("3.1 [35 ANOS - FINAL] Título Bullet / NTN-B 35 Anos com Aceleração no Decênio Final (Anos 25-35)") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00020000) // Base suave
    val isBus   = Array.fill(maxDays)(true)

    // Curva de IPCA projetada para 420 meses (35 anos)
    // Meses 0 a 300 (anos 0 a 25): inflação moderada ~0.30% ao mês
    // Meses 300 a 420 (anos 25 a 35): aceleração inflacionária ~1.00% ao mês
    val rawIPCA = new Array[Double](FinancialCategoricalKernelV2.MAX_MONTHS)
    var currIpca = 1000.0
    for (m <- 0 until FinancialCategoricalKernelV2.MAX_MONTHS) {
      rawIPCA(m) = currIpca
      if (m >= 300 && m < YEARS_35_MONTHS) currIpca *= 1.0100 // 1% ao mês no decênio final
      else if (m < YEARS_35_MONTHS) currIpca *= 1.0030        // 0.3% ao mês nos primeiros 25 anos
    }

    val engine = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Avalia o fator IPCA + Spread 6.00% a.a. nos últimos 10 anos (dias 9125 a 12775 corridos)
    val dayStartFinal = 25 * 365 // dia 9125
    val dayEndFinal   = 35 * 365 // dia 12775

    val factorFinalDecade = QuimeraNativeMath.evalRow(
      engine, dayStartFinal, dayEndFinal, FinancialCategoricalKernelV2.IDX_IPCA, 15.toByte, 1.0, 0.06
    )

    // Avalia o fator integral de 35 anos (dia 0 a dia 12775)
    val factorFull35 = QuimeraNativeMath.evalRow(
      engine, 0, dayEndFinal, FinancialCategoricalKernelV2.IDX_IPCA, 15.toByte, 1.0, 0.06
    )

    // Verifica que o decênio final acumulou de forma consistente e a Fibração O(1) não causou overflow
    assert(factorFinalDecade > 4.5, "O decênio final a 1% ao mês + spread 6% deve acumular > 4.5x")
    assert(factorFull35 > factorFinalDecade, "O fator total de 35 anos deve ser estritamente superior ao final")
    assert(!factorFull35.isInfinite && !factorFull35.isNaN, "Estabilidade numérica preservada em 35 anos")
  }

  // -----------------------------------------------------------------------------------
  // BLOCO 4: CARTEIRA PARALELA NO SPARK DATAFRAME (WHOLE-STAGE CODEGEN)
  // -----------------------------------------------------------------------------------

  test("4.1 [SPARK WSCG] Carteira Mista com Contratos de 35 Anos (Início, Meio, Fim e Integral)") {
    val spark = SparkSession.builder()
      .appName("Quimera-35Years-Spark-Test")
      .master("local[2]")
      .config("spark.sql.codegen.wholeStage", "true")
      .getOrCreate()

    import spark.implicits._

    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00035000) // ~9.2% a.a.
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.tabulate(FinancialCategoricalKernelV2.MAX_MONTHS)(m => 1000.0 * Math.pow(1.0045, m))
    val engine  = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)
    val bcast   = spark.sparkContext.broadcast(engine)

    // 4 Contratos representativos dos 35 anos:
    val contracts = Seq(
      (1L, 0.toShort,    2520.toShort, 0.toByte, 15.toByte, 1.00, 0.00), // Contrato A: Início (Anos 0-10)
      (2L, 3024.toShort, 6300.toShort, 0.toByte, 15.toByte, 1.00, 0.00), // Contrato B: Meio (Anos 12-25)
      (3L, 6300.toShort, 8820.toShort, 0.toByte, 15.toByte, 1.00, 0.00), // Contrato C: Fim (Anos 25-35)
      (4L, 0.toShort,    8820.toShort, 0.toByte, 15.toByte, 1.00, 0.00)  // Contrato D: 35 Anos Integral
    ).toDF("contractId", "startEpochDay", "endEpochDay", "indexerCode", "annivDay", "pctIndexer", "spreadAa")

    val evaluated = contracts.withB3Factor(bcast, "factorB3").collect()

    assert(evaluated.length === 4)
    val fInicio   = evaluated(0).getAs[Double]("factorB3")
    val fMeio     = evaluated(1).getAs[Double]("factorB3")
    val fFim      = evaluated(2).getAs[Double]("factorB3")
    val fIntegral = evaluated(3).getAs[Double]("factorB3")

    println(f"[35 ANOS SPARK] Fator Início (10a): $fInicio%.8f | Meio (13a): $fMeio%.8f | Fim (10a): $fFim%.8f | 35a Integral: $fIntegral%.8f")

    // Com taxa constante, 10 anos no início e 10 anos no fim devem ter fatores idênticos
    assert(fInicio === fFim, "Com taxa homogênea, 2520 DU no início e no fim devem ter paridade exata")
    assert(fIntegral > fMeio, "O fator integral de 35 anos deve superar o intervalo central de 13 anos")
    assert(fIntegral > 20.0, "Taxa de 9.2% a.a. em 35 anos deve acumular > 20x sem sofrer overflow")

    spark.stop()
  }
}
