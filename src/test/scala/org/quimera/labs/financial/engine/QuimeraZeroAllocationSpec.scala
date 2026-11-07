package org.quimera.labs.financial.engine

import org.scalatest.funsuite.AnyFunSuite
import java.lang.management.ManagementFactory
import com.sun.management.ThreadMXBean
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraNativeMath

/**
 * =====================================================================================
 * AUDITORIA DE ZERO HEAP ALLOCATION & MECHANICAL SYMPATHY (L1/L2 CACHE PROFILE)
 * =====================================================================================
 * Garante formalmente via JVM ThreadMXBean que os loops criticos de calculo de fatores
 * acumulam EXATAMENTE 0 BYTES de alocacao de objetos na Heap (Zero Garbage Collection).
 */
class QuimeraZeroAllocationSpec extends AnyFunSuite {

  private val threadMxBean = ManagementFactory.getThreadMXBean.asInstanceOf[ThreadMXBean]

  private val (testEngine, rawCDI, isBus, rawIPCA) = {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val cdi = Array.fill(maxDays)(0.00040168)
    val bus = Array.fill(maxDays)(true)
    val ipca = Array.tabulate(FinancialCategoricalKernelV2.MAX_MONTHS)(m => 1600.0 * Math.pow(1.004, m))
    (FinancialCategoricalKernelV2.buildEngine(cdi, bus, ipca), cdi, bus, ipca)
  }

  test("1. [ZERO HEAP ALLOCATION] Multiplicacao Monoide B3 (b3MonoidMul16Safe) com 0 bytes em 1M iteracoes") {
    // Warmup JIT C2 completo
    var i = 0
    var warmAcc = 0L
    while (i < 200000) {
      warmAcc += FinancialCategoricalKernelV2.b3MonoidMul16Safe(10004016800000000L + (i & 1023), 10004016800000000L)
      i += 1
    }

    val threadId = Thread.currentThread().getId
    val bytesBefore = threadMxBean.getThreadAllocatedBytes(threadId)

    val iterations = 1000000
    var j = 0
    var checksum = 0L
    while (j < iterations) {
      checksum += FinancialCategoricalKernelV2.b3MonoidMul16Safe(10004016800000000L + (j & 1023), 10004016800000000L)
      j += 1
    }

    val bytesAfter = threadMxBean.getThreadAllocatedBytes(threadId)
    val totalAllocated = bytesAfter - bytesBefore

    assert(checksum != 0L)
    assert(totalAllocated == 0L, s"Violacao de Zero Heap: foram alocados $totalAllocated bytes no hot path!")
  }

  test("2. [ZERO HEAP ALLOCATION] Consulta Disjoint Sparse Table O(1) (IDX_CDI_PURE) com 0 bytes em 1M iteracoes") {
    val threadId = Thread.currentThread().getId

    // Warmup JIT C2 completo
    var i = 0
    var warmSum = 0.0
    while (i < 200000) {
      val u = (i & 2047) + 10
      val v = u + ((i & 511) + 1)
      warmSum += QuimeraNativeMath.evalRow(testEngine, u, v, FinancialCategoricalKernelV2.IDX_CDI_PURE, 15.toByte, 1.0, 0.0)
      i += 1
    }

    val bytesBefore = threadMxBean.getThreadAllocatedBytes(threadId)

    val iterations = 1000000
    var j = 0
    var sum = 0.0
    while (j < iterations) {
      val u = (j & 2047) + 10
      val v = u + ((j & 511) + 1)
      sum += QuimeraNativeMath.evalRow(testEngine, u, v, FinancialCategoricalKernelV2.IDX_CDI_PURE, 15.toByte, 1.0, 0.0)
      j += 1
    }

    val bytesAfter = threadMxBean.getThreadAllocatedBytes(threadId)
    val totalAllocated = bytesAfter - bytesBefore

    assert(sum > 0.0) // Impede Dead Code Elimination
    assert(totalAllocated == 0L, s"Violacao de Zero Heap no DST O(1): foram alocados $totalAllocated bytes!")
  }

  test("3. [ZERO HEAP ALLOCATION] Homomorfismo Taylor O(1) (IDX_CDI_PCT) com 0 bytes em 1M iteracoes") {
    val threadId = Thread.currentThread().getId

    // Warmup
    var i = 0
    while (i < 50000) {
      QuimeraNativeMath.evalRow(testEngine, 100, 604, FinancialCategoricalKernelV2.IDX_CDI_PCT, 15.toByte, 1.15, 0.0)
      i += 1
    }

    val bytesBefore = threadMxBean.getThreadAllocatedBytes(threadId)

    val iterations = 1000000
    var j = 0
    var sum = 0.0
    while (j < iterations) {
      val u = (j & 2047) + 10
      val v = u + ((j & 511) + 1)
      sum += QuimeraNativeMath.evalRow(testEngine, u, v, FinancialCategoricalKernelV2.IDX_CDI_PCT, 15.toByte, 1.15, 0.0)
      j += 1
    }

    val bytesAfter = threadMxBean.getThreadAllocatedBytes(threadId)
    val totalAllocated = bytesAfter - bytesBefore

    assert(sum > 0.0)
    assert(totalAllocated == 0L, s"Violacao de Zero Heap no Taylor O(1): foram alocados $totalAllocated bytes!")
  }

  test("4. [ZERO HEAP ALLOCATION] Fibracao de Grothendieck O(1) (IDX_IPCA) com 0 bytes em 1M iteracoes") {
    val threadId = Thread.currentThread().getId

    // Warmup
    var i = 0
    while (i < 50000) {
      QuimeraNativeMath.evalRow(testEngine, 100, 604, FinancialCategoricalKernelV2.IDX_IPCA, 15.toByte, 1.0, 0.05)
      i += 1
    }

    val bytesBefore = threadMxBean.getThreadAllocatedBytes(threadId)

    val iterations = 1000000
    var j = 0
    var sum = 0.0
    while (j < iterations) {
      val u = (j & 2047) + 10
      val v = u + ((j & 511) + 1)
      sum += QuimeraNativeMath.evalRow(testEngine, u, v, FinancialCategoricalKernelV2.IDX_IPCA, 15.toByte, 1.0, 0.05)
      j += 1
    }

    val bytesAfter = threadMxBean.getThreadAllocatedBytes(threadId)
    val totalAllocated = bytesAfter - bytesBefore

    assert(sum > 0.0)
    assert(totalAllocated == 0L, s"Violacao de Zero Heap no Grothendieck O(1): foram alocados $totalAllocated bytes!")
  }
}
