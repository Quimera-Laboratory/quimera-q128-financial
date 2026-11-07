package org.quimera.labs.financial.engine

import org.apache.spark.sql.SparkSession
import org.apache.spark.sql.functions._
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraDataFrameOps._

/**
 * Aplicacao Principal de Benchmark e Validacao Regulatoria B3/BACEN (40 Milhoes de Contratos).
 * Executa o pipeline 100% sobre UnsafeRow via Whole-Stage Codegen (Zero UDF / Zero mapPartitions).
 */
object QuimeraSparkBenchmarkApp {

  def main(args: Array[String]): Unit = {
    val numContracts = if (args.nonEmpty) args(0).toLong else 40000000L

    val spark = SparkSession.builder()
      .appName("Quimera-B3-Categorical-Kernel-Benchmark")
      .master(sys.env.getOrElse("SPARK_MASTER", "local[*]"))
      .config("spark.sql.codegen.wholeStage", "true")
      .config("spark.sql.codegen.factoryMode", "CODEGEN_ONLY")
      .config("spark.serializer", "org.apache.spark.serializer.KryoSerializer")
      .getOrCreate()

    import spark.implicits._

    println("=====================================================================================")
    println(s" INICIANDO MOTOR QUIMERA B3/BACEN - VOLUME ALVO: $numContracts CONTRATOS")
    println("=====================================================================================")

    // 1. Gera serie historica sintetica realista (8192 dias = 22.4 anos)
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawDailyCDI = new Array[Double](maxDays)
    val isBusDay    = new Array[Boolean](maxDays)
    val rawIPCA     = new Array[Double](FinancialCategoricalKernelV2.MAX_MONTHS)

    // Taxa CDI base 10.65% a.a. -> Fator diario arredondado na 8a casa = 1.00040168
    val rDailyBase = 0.00040168
    for (t <- 0 until maxDays) {
      val bus = (t % 7 != 5) && (t % 7 != 6)
      isBusDay(t) = bus
      rawDailyCDI(t) = if (bus) rDailyBase else 0.0
    }

    var ipcaAcc = 1614.62 // Base Jun/2000
    for (m <- 0 until FinancialCategoricalKernelV2.MAX_MONTHS) {
      rawIPCA(m) = ipcaAcc
      ipcaAcc = ipcaAcc * 1.0045 // ~0.45% ao mes
    }

    // 2. Constroi as tabelas O(1) (DST + Momentos Kahan-Babuska Taylor + Superficies Grothendieck)
    val t0Build = System.nanoTime()
    val engine = FinancialCategoricalKernelV2.buildEngine(rawDailyCDI, isBusDay, rawIPCA)
    val bcastEngine = spark.sparkContext.broadcast(engine)
    val buildMs = (System.nanoTime() - t0Build) / 1e6
    println(f"[1/3] Tabelas O(1) construidas e enviadas via Broadcast em $buildMs%.2f ms.")

    // 3. Gera o DataFrame de Contratos diretamente em memoria (Tungsten UnsafeRow)
    val dfContracts = spark.range(0L, numContracts, 1L, spark.sparkContext.defaultParallelism * 4)
      .select(
        col("id").alias("contractId"),
        ((col("id") * 17) % 3000 + 100).cast("short").alias("startEpochDay"),
        ((col("id") * 17) % 3000 + 804).cast("short").alias("endEpochDay"),
        (col("id") % 3).cast("byte").alias("indexerCode"),
        ((col("id") % 28) + 1).cast("byte").alias("annivDay"),
        when(col("id") % 3 === 0, lit(1.0))
          .otherwise(lit(1.0) + ((col("id") % 30).cast("double") * 0.01))
          .alias("pctIndexer"),
        when(col("id") % 5 === 0, lit(0.025)).otherwise(lit(0.0)).alias("spreadAa"),
        lit(100000.00).alias("principal")
      )

    // 4. Injeta a Expressao Nativa Catalyst (Sem UDF!)
    val dfEvaluated = dfContracts
      .withB3Factor(bcastEngine, outputColName = "truncatedFactorB3")
      .withColumn("updatedBalance", round(col("principal") * col("truncatedFactorB3"), 2))

    println("\n[2/3] Plano Fisico e Codigo Java Gerado pelo Whole-Stage Codegen:")
    dfEvaluated.explain("codegen")

    // 5. Executa acao agregada sem materializar 40M de objetos na heap do Driver
    val t0Exec = System.nanoTime()
    val summaryRow = dfEvaluated
      .agg(
        count("contractId").alias("totalContracts"),
        sum("updatedBalance").alias("syntheticLedgerBalance"),
        avg("truncatedFactorB3").alias("avgFactor")
      )
      .collect()(0)
    val execMs = (System.nanoTime() - t0Exec) / 1e6

    val totalProcessed = summaryRow.getAs[Long]("totalContracts")
    val ledgerSum      = summaryRow.getAs[Double]("syntheticLedgerBalance")
    val avgFactor      = summaryRow.getAs[Double]("avgFactor")
    val throughput     = (totalProcessed.toDouble / (execMs / 1000.0)).toLong

    println("=====================================================================================")
    println(f" [3/3] RESULTADO DO BENCHMARK ($totalProcessed%,d CONTRATOS)")
    println("=====================================================================================")
    println(f" * Tempo Total de Execucao      : $execMs%.2f ms")
    println(f" * Throughput Efetivo           : $throughput%,d contratos/seg")
    println(f" * Fator Medio Truncado (B3)    : $avgFactor%.8f")
    println(f" * Saldo Sintetico Reconciliado : R$$ $ledgerSum%,.2f")
    println("=====================================================================================")

    spark.stop()
  }
}
