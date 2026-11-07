package org.quimera.labs.financial.benchmark

import org.openjdk.jmh.annotations._
import java.util.concurrent.TimeUnit
import org.quimera.labs.financial.engine.FinancialCategoricalKernelV2
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraNativeMath

@State(Scope.Thread)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@Warmup(iterations = 2, time = 1, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 3, time = 1, timeUnit = TimeUnit.SECONDS)
@Fork(1)
class QuimeraJmhBenchmark {

  private var engine: FinancialCategoricalKernelV2.FlatBroadcastEngine = _
  private var step: Int = 0

  @Setup(Level.Trial)
  def setup(): Unit = {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00040168)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.tabulate(FinancialCategoricalKernelV2.MAX_MONTHS)(m => 1600.0 * Math.pow(1.004, m))
    engine = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)
  }

  @Benchmark
  def benchMonoidMul16Safe(): Long = {
    step += 1
    FinancialCategoricalKernelV2.b3MonoidMul16Safe(10004016800000000L + (step & 1023), 10004016800000000L)
  }

  @Benchmark
  def benchDstCdiPure(): Double = {
    step += 1
    val u = (step & 2047) + 10
    val v = u + ((step & 511) + 1)
    QuimeraNativeMath.evalRow(engine, u, v, FinancialCategoricalKernelV2.IDX_CDI_PURE, 15.toByte, 1.0, 0.0)
  }

  @Benchmark
  def benchTaylorCdiPct(): Double = {
    step += 1
    val u = (step & 2047) + 10
    val v = u + ((step & 511) + 1)
    QuimeraNativeMath.evalRow(engine, u, v, FinancialCategoricalKernelV2.IDX_CDI_PCT, 15.toByte, 1.15, 0.0)
  }

  @Benchmark
  def benchGrothendieckIpca(): Double = {
    step += 1
    val u = (step & 2047) + 10
    val v = u + ((step & 511) + 1)
    QuimeraNativeMath.evalRow(engine, u, v, FinancialCategoricalKernelV2.IDX_IPCA, 15.toByte, 1.0, 0.05)
  }
}
