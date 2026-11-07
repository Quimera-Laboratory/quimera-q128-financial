package org.quimera.labs.financial.engine

import org.scalatest.funsuite.AnyFunSuite
import org.apache.spark.sql.SparkSession
import org.apache.spark.sql.functions._
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraDataFrameOps._

class QuimeraRegulatoryParitySpec extends AnyFunSuite {

  test("Paridade Bit-a-Bit do Monoide B3 (b3MonoidMul16Safe) contra BigInt de precisao arbitraria") {
    val scale16 = BigInt("10000000000000000")
    // Fatores acumulados exigentes (incluindo valores altos > 100x para testar ausencia de overflow)
    val testValues = Seq(
      10004016800000000L, // 1.0004016800000000 (1 dia CDI 10.65%)
      12241856291827364L, // 1.2241856291827364
      45891283719283719L, // 4.5891283719283719
      250999999999999999L // 25.0999999999999999
    )

    for (x <- testValues; y <- testValues) {
      val expected = ((BigInt(x) * BigInt(y)) / scale16).toLong
      val actual   = FinancialCategoricalKernelV2.b3MonoidMul16Safe(x, y)
      assert(actual === expected, s"Divergencia para x=$x, y=$y: esperado $expected, obtido $actual")
    }
  }

  test("Paridade da Disjoint Sparse Table (DST O(1)) contra Acumulacao Sequencial B3 O(T)") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = new Array[Double](maxDays)
    val isBus   = new Array[Boolean](maxDays)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(2000.0)

    for (t <- 0 until maxDays) {
      isBus(t) = (t % 7 != 5) && (t % 7 != 6)
      rawCDI(t) = if (isBus(t)) 0.00040168 + ((t % 11) * 0.00000123) else 0.0
    }

    val engine = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Testa multiplas janelas [u, v) comparando o loop iterativo B3 com a consulta O(1) da DST
    val intervals = Seq((10, 11), (10, 25), (100, 604), (0, 2520), (500, 4095))
    for ((u, v) <- intervals) {
      var seqAcc = FinancialCategoricalKernelV2.SCALE_16_I64
      for (t <- u until v) {
        val ft = Math.round((1.0 + rawCDI(t)) * 1e16)
        seqAcc = FinancialCategoricalKernelV2.b3MonoidMul16Safe(seqAcc, ft)
      }
      val expectedTrunc8 = (seqAcc / 100000000L).toDouble * 1e-8

      // Consulta O(1) via QuimeraNativeMath
      val actualTrunc8 = org.apache.spark.sql.catalyst.expressions.quimera.QuimeraNativeMath.evalRow(
        engine, u, v, FinancialCategoricalKernelV2.IDX_CDI_PURE, 15.toByte, 1.0, 0.0
      )

      assert(Math.abs(actualTrunc8 - expectedTrunc8) < 1e-12,
        s"Falha na janela [$u, $v): esperado $expectedTrunc8, obtido $actualTrunc8")
    }
  }

  test("Integracao Transparente com Spark DataFrame via Catalyst Whole-Stage Codegen (Zero UDF)") {
    val spark = SparkSession.builder()
      .appName("Quimera-Catalyst-Test")
      .master("local[2]")
      .config("spark.sql.codegen.wholeStage", "true")
      .getOrCreate()

    import spark.implicits._

    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00040168)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.tabulate(FinancialCategoricalKernelV2.MAX_MONTHS)(m => 1600.0 * Math.pow(1.004, m))

    val engine = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)
    val bcast  = spark.sparkContext.broadcast(engine)

    val df = Seq(
      (1L, 100.toShort, 604.toShort, 0.toByte, 15.toByte, 1.0, 0.0),    // CDI 100% (504 DU)
      (2L, 50.toShort,  554.toShort, 1.toByte, 15.toByte, 1.15, 0.0),   // CDI 115% (504 DU)
      (3L, 0.toShort,   504.toShort, 2.toByte, 15.toByte, 1.0, 0.06)    // IPCA + 6% a.a.
    ).toDF("contractId", "startEpochDay", "endEpochDay", "indexerCode", "annivDay", "pctIndexer", "spreadAa")

    val res = df.withB3Factor(bcast, "factorB3").collect()
    assert(res.length === 3)
    assert(res(0).getAs[Double]("factorB3") === 1.22434507)
    assert(res(1).getAs[Double]("factorB3") > 1.25)
    assert(res(2).getAs[Double]("factorB3") > 1.18)

    spark.stop()
  }
}
