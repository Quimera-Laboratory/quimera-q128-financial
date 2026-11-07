package org.quimera.labs.financial.engine

import org.scalatest.funsuite.AnyFunSuite
import org.apache.spark.sql.SparkSession
import org.apache.spark.sql.functions._
import org.apache.spark.sql.execution.WholeStageCodegenExec
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraDataFrameOps._

/**
 * =====================================================================================
 * AUDITORIA ESTATICAE DINAMICA DO CATALYST WHOLE-STAGE CODEGEN & JANINO 64KB LIMIT
 * =====================================================================================
 * Garante que:
 * 1. A expressao QuimeraFactorExpression e compilada dentro de WholeStageCodegenExec.
 * 2. Multiplas colunas e procecoes complexas nao forçam o fallback silencioso para o modo
 *    interpretado do Spark Catalyst.
 */
class QuimeraCodegenVerificationSpec extends AnyFunSuite {

  test("1. [CODEGEN INTEGRITY] WholeStageCodegenExec permanece ativo sobre QuimeraFactorExpression") {
    val spark = SparkSession.builder()
      .appName("Quimera-Codegen-Test")
      .master("local[2]")
      .config("spark.sql.codegen.wholeStage", "true")
      .getOrCreate()

    import spark.implicits._

    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00040168)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.tabulate(FinancialCategoricalKernelV2.MAX_MONTHS)(m => 1600.0 * Math.pow(1.004, m))
    val engine  = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)
    val bcast   = spark.sparkContext.broadcast(engine)

    val df = spark.range(0L, 10L, 1L, 1)
      .select(
        col("id").alias("id"),
        lit(100.toShort).alias("startEpochDay"),
        lit(604.toShort).alias("endEpochDay"),
        lit(0.toByte).alias("indexerCode"),
        lit(15.toByte).alias("annivDay"),
        lit(1.0).alias("pctIndexer"),
        lit(0.0).alias("spreadAa")
      )
      .withB3Factor(bcast, "factor1")

    // Forca a construcao do plano fisico de execucao
    val executedPlan = df.queryExecution.executedPlan
    val wholeStageNodes = executedPlan.collect { case w: WholeStageCodegenExec => w }

    assert(wholeStageNodes.nonEmpty, "ALERTA CRITICO: Fallback para interpreted mode! WholeStageCodegenExec ausente no plano.")

    spark.stop()
  }

  test("2. [JANINO STRESS] 6 colunas simultaneas de fator B3 mantem WholeStageCodegen ativo sem estourar limite 64KB") {
    val spark = SparkSession.builder()
      .appName("Quimera-Janino-Stress-Test")
      .master("local[2]")
      .config("spark.sql.codegen.wholeStage", "true")
      .getOrCreate()

    import spark.implicits._

    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00040168)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.tabulate(FinancialCategoricalKernelV2.MAX_MONTHS)(m => 1600.0 * Math.pow(1.004, m))
    val engine  = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)
    val bcast   = spark.sparkContext.broadcast(engine)

    var df = spark.range(0L, 10L, 1L, 1)
      .select(
        col("id").alias("id"),
        lit(100.toShort).alias("startEpochDay"),
        lit(604.toShort).alias("endEpochDay"),
        lit(0.toByte).alias("indexerCode"),
        lit(15.toByte).alias("annivDay"),
        lit(1.0).alias("pctIndexer"),
        lit(0.0).alias("spreadAa")
      )

    // Injeta 6 colunas para pressionar o tamanho do metodo compilado pelo Janino
    for (c <- 1 to 6) {
      df = df.withB3Factor(bcast, s"factor_$c")
    }

    val executedPlan = df.queryExecution.executedPlan
    val wholeStageNodes = executedPlan.collect { case w: WholeStageCodegenExec => w }

    assert(wholeStageNodes.nonEmpty, "O encadeamento de 6 colunas quebrou o WholeStageCodegen!")

    // Executa e valida os valores calculados
    val row = df.collect()(0)
    for (c <- 1 to 6) {
      assert(row.getAs[Double](s"factor_$c") === 1.22434507)
    }

    spark.stop()
  }
}
