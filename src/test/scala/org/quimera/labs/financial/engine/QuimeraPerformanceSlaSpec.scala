package org.quimera.labs.financial.engine

import org.scalatest.funsuite.AnyFunSuite
import org.apache.spark.sql.SparkSession
import org.apache.spark.sql.functions._
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraDataFrameOps._
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraNativeMath

/**
 * =====================================================================================
 * SUITE DE SLA & MONITORAMENTO DE REGRESSAO QUANTITATIVA DE PERFORMANCE
 * =====================================================================================
 * Impede que commits futuros introduzam regressoes de throughput ou latencia.
 * Falha automaticamente a build se a taxa de processamento cair abaixo dos thresholds.
 */
class QuimeraPerformanceSlaSpec extends AnyFunSuite {

  private val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
  private val rawCDI  = Array.fill(maxDays)(0.00040168)
  private val isBus   = Array.fill(maxDays)(true)
  private val rawIPCA = Array.tabulate(FinancialCategoricalKernelV2.MAX_MONTHS)(m => 1600.0 * Math.pow(1.004, m))
  private val engine  = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

  test("1. [SLA CPU BARE-METAL] evalRow DST O(1) deve superar 12.000.000 ops/seg (< 83 ns/op)") {
    // Warmup JIT C2
    var i = 0
    while (i < 200000) {
      QuimeraNativeMath.evalRow(engine, 100, 604, FinancialCategoricalKernelV2.IDX_CDI_PURE, 15.toByte, 1.0, 0.0)
      i += 1
    }

    val totalOps = 10000000 // 10 Milhoes de operacoes
    val t0 = System.nanoTime()

    var j = 0
    var checksum = 0.0
    while (j < totalOps) {
      val u = (j & 2047) + 10
      val v = u + ((j & 511) + 1)
      checksum += QuimeraNativeMath.evalRow(engine, u, v, FinancialCategoricalKernelV2.IDX_CDI_PURE, 15.toByte, 1.0, 0.0)
      j += 1
    }

    val elapsedSec = (System.nanoTime() - t0) / 1e9
    val throughput = (totalOps.toDouble / elapsedSec).toLong
    val nsPerOp    = (elapsedSec * 1e9) / totalOps

    println(f"[SLA BARE-METAL] DST O(1): $throughput%,d ops/s ($nsPerOp%.2f ns/op) - Checksum: $checksum%.2f")

    val minThroughput = if (sys.env.contains("GITHUB_ACTIONS")) 5000000L else 12000000L
    assert(throughput >= minThroughput, s"Regressao de Performance Bare-Metal: $throughput ops/s < SLA $minThroughput ops/s")
  }

  test("2. [SLA SPARK DATASET] Processamento Spark Tungsten de 1.000.000 contratos dentro do SLA (< 2500 ms)") {
    val spark = SparkSession.builder()
      .appName("Quimera-SLA-Spark-Test")
      .master("local[*]")
      .config("spark.sql.codegen.wholeStage", "true")
      .getOrCreate()

    import spark.implicits._

    val bcast = spark.sparkContext.broadcast(engine)
    val totalContracts = 1000000L

    val df = spark.range(0L, totalContracts, 1L, spark.sparkContext.defaultParallelism)
      .select(
        col("id").alias("contractId"),
        ((col("id") * 17) % 3000 + 100).cast("short").alias("startEpochDay"),
        ((col("id") * 17) % 3000 + 804).cast("short").alias("endEpochDay"),
        (col("id") % 3).cast("byte").alias("indexerCode"),
        lit(15.toByte).alias("annivDay"),
        lit(1.0).alias("pctIndexer"),
        lit(0.0).alias("spreadAa")
      )
      .withB3Factor(bcast, "factorB3")

    // Warmup Spark
    df.limit(1000).collect()

    val t0 = System.nanoTime()
    val processedCount = df.agg(count("factorB3")).collect()(0).getLong(0)
    val elapsedMs = (System.nanoTime() - t0) / 1e6
    val throughput = (processedCount.toDouble / (elapsedMs / 1000.0)).toLong

    println(f"[SLA SPARK TUNGSTEN] 1M Contratos processados em $elapsedMs%.2f ms ($throughput%,d contratos/s)")

    spark.stop()

    val maxElapsedMs = if (sys.env.contains("GITHUB_ACTIONS")) 8000.0 else 2500.0
    assert(processedCount === totalContracts)
    assert(elapsedMs < maxElapsedMs, s"Regressao de SLA Spark: $elapsedMs ms excedeu o limite de $maxElapsedMs ms")
  }
}
