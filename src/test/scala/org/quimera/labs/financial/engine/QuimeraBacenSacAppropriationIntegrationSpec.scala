package org.quimera.labs.financial.engine

import org.scalatest.funsuite.AnyFunSuite
import org.apache.spark.sql.SparkSession
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraDataFrameOps._
import org.apache.spark.sql.catalyst.expressions.quimera.QuimeraNativeMath
import QuimeraCategoricalDecimal._
import java.lang.management.ManagementFactory

/**
 * =====================================================================================
 * TESTE DE INTEGRAÇÃO: APROPRIAÇÃO POR SALDO DE PARCELA EM CONTRATOS SAC (REGRAS BACEN)
 * =====================================================================================
 * Valida de ponta a ponta o motor Q128 (QuimeraCategoricalDecimal, QDec128, QFactor64,
 * QDec128ColumnarVector) integrado ao FinancialCategoricalKernelV2 e Spark WSCG para a
 * contabilização e apropriação de contratos SAC segundo as normas do Banco Central do Brasil
 * (COSIF / Resolução CMN nº 4.966 / Circular BACEN 3.644 / ABNT NBR 5891):
 *
 * 1. Amortização SAC por Saldo Remanescente: A_k = SD_{k-1} / (N - k + 1) com absorção
 *    exata de resíduos de arredondamento e zeramento estrito do saldo na última parcela (SD_N = 0,00).
 * 2. Apropriação Diária Pro-Rata Die (Curva Exponencial 252 DU): reconhecimento diário de
 *    rendas a apropriar em fibra E_16 via expFactor64 / signedMonoidMul16Safe com fechamento
 *    contábil exato no vencimento de cada parcela.
 * 3. Apropriação por Saldo de Parcela Individual (Decomposição de Carteira de Parcelas):
 *    acompanhamento do Valor Presente (VP_k) e do saldo de juros a apropriar de cada
 *    parcela k = 1..N isoladamente, provando a invariante de feixe (soma dos saldos e juros das
 *    parcelas em aberto == saldo devedor e juro contábil acruado do contrato).
 * 4. SAC Pós-Fixado (Indexador B3/IPCA/CDI + Juros Reais): atualização monetária do saldo
 *    via Disjoint Sparse Table O(1) combinada com recálculo da quota SAC pelo saldo atualizado.
 * 5. Liquidação Antecipada (Redução Proporcional de Juros BACEN): desconto a valor presente
 *    de parcelas vincendas usando exponencial negativa em Q128 (expFactor64(-r)).
 * 6. Processamento Colunar Zero-Heap e Integração Spark DataFrame para carteira SAC.
 */
class QuimeraBacenSacAppropriationIntegrationSpec extends AnyFunSuite {

  /**
   * Representa o estado contábil de uma parcela individual do contrato SAC
   * para fins de Apropriação por Saldo de Parcela (COSIF / Res. CMN 4.966).
   */
  case class SacInstallmentSchedule(
    installmentNumber: Int,
    dueEpochDay: Int,
    duInPeriod: Int,
    openingBalanceCents: Long,
    principalQuotaCents: Long,
    interestQuotaCents: Long,
    totalInstallmentCents: Long,
    closingBalanceCents: Long
  )

  // ===================================================================================
  // 1. CRONOGRAMA SAC PRÉ-FIXADO E APROPRIAÇÃO DIÁRIA PRO-RATA DIE (CURVA DO PAPEL)
  // ===================================================================================

  test("1. [BACEN SAC PRÉ] Cronograma SAC com valor principal quebrado, ajuste de resíduo e apropriação diária exata") {
    // Principal propositalmente quebrado em centavos para forçar dízimas na divisão por 12 parcelas:
    // R$ 1.234.567,89 -> 123.456.789 centavos
    val principalCents = 123456789L
    val principalQ128  = QDec128.fromCents(principalCents)
    val nInstallments  = 12
    val duPerMonth     = 21 // 21 dias úteis por mês (252 DU no ano)

    // Taxa contínua diária equivalente a ~12,68% a.a. (0.00047380 por dia útil em escala 16)
    val dailyLogRate16  = 4738000000000L // 0.0004738000000000
    val dailyFactor16   = QuimeraCategoricalDecimal.expFactor64(dailyLogRate16)
    val monthlyFactor16 = QuimeraCategoricalDecimal.powFactor64(dailyFactor16, duPerMonth)

    var currentBalanceQ128  = principalQ128
    var totalAmortizedCents = 0L
    var totalInterestCents  = 0L

    val schedule = scala.collection.mutable.ArrayBuffer.empty[SacInstallmentSchedule]

    for (k <- 1 to nInstallments) {
      val remainingInstallments = nInstallments - k + 1
      val openingCents = currentBalanceQ128.projectCentsRound2HalfEven

      // Regra BACEN SAC por Saldo Remanescente:
      // Quota de amortização A_k = Saldo_Devedor_{k-1} / Parcelas_Restantes
      // Na última parcela (remainingInstallments == 1), absorve exatamente 100% do saldo residual
      val amortCents: Long = if (remainingInstallments == 1) {
        openingCents
      } else {
        val quotaQ128 = currentBalanceQ128 / remainingInstallments.toLong
        quotaQ128.projectCentsRound2HalfEven
      }

      // Apropriação diária de juros (Pro-Rata Die Exponencial sobre o saldo devedor inicial do mês)
      // Dia a dia d = 1..21, o saldo acruado é SD_{k-1} * (dailyFactor)^d
      var accFactor16 = BASE_16
      var prevAccruedInterestCents = 0L
      var sumDailyAccruedCents = 0L

      for (_ <- 1 to duPerMonth) {
        accFactor16 = QuimeraCategoricalDecimal.signedMonoidMul16Safe(accFactor16, dailyFactor16)
        val netRate16 = accFactor16 - BASE_16
        val accruedInterestToDateQ128  = currentBalanceQ128 * new QFactor64(netRate16)
        val accruedInterestToDateCents = accruedInterestToDateQ128.projectCentsRound2HalfEven

        // Delta diário apropriado na contabilidade (COSIF Rendas a Apropriar -> Receita de Operações de Crédito)
        val dailyDeltaCents = accruedInterestToDateCents - prevAccruedInterestCents
        assert(dailyDeltaCents >= 0L, s"Apropriação diária na parcela $k não pode ser negativa")

        sumDailyAccruedCents += dailyDeltaCents
        prevAccruedInterestCents = accruedInterestToDateCents
      }

      // Juros totais do período calculados diretamente pelo fator mensal composto
      val periodNetRate16    = monthlyFactor16 - BASE_16
      val interestQuotaCents = (currentBalanceQ128 * new QFactor64(periodNetRate16)).projectCentsRound2HalfEven

      // INVARIANTE BACEN 1: A soma das apropriações diárias dentro do mês fecha exatamente com os juros da parcela
      assert(
        sumDailyAccruedCents === interestQuotaCents,
        s"Parcela $k: soma da apropriação diária ($sumDailyAccruedCents) divergiu dos juros mensais ($interestQuotaCents)"
      )

      val installmentCents = amortCents + interestQuotaCents
      val closingCents     = openingCents - amortCents

      schedule += SacInstallmentSchedule(
        installmentNumber     = k,
        dueEpochDay           = k * duPerMonth,
        duInPeriod            = duPerMonth,
        openingBalanceCents   = openingCents,
        principalQuotaCents   = amortCents,
        interestQuotaCents    = interestQuotaCents,
        totalInstallmentCents = installmentCents,
        closingBalanceCents   = closingCents
      )

      totalAmortizedCents += amortCents
      totalInterestCents  += interestQuotaCents
      currentBalanceQ128   = QDec128.fromCents(closingCents)
    }

    // INVARIANTE BACEN 2: Fechamento Contábil Estrito (Soma das amortizações == Principal liberado)
    assert(totalAmortizedCents === principalCents, "A soma das quotas de amortização SAC deve igualar 100% do principal")
    // INVARIANTE BACEN 3: Saldo devedor final rigorosamente zero
    assert(schedule.last.closingBalanceCents === 0L, "O saldo devedor após a última parcela deve ser 0 centavos")
    assert(currentBalanceQ128.isZero, "O saldo Q128 remanescente deve ser zero")
    // INVARIANTE BACEN 4: No SAC pré-fixado com taxa constante, as prestações são estritamente decrescentes
    for (i <- 1 until schedule.length) {
      assert(
        schedule(i).totalInstallmentCents < schedule(i - 1).totalInstallmentCents,
        s"Prestação SAC deve ser decrescente: P_${i + 1} (${schedule(i).totalInstallmentCents}) >= P_$i (${schedule(i - 1).totalInstallmentCents})"
      )
    }
  }

  // ===================================================================================
  // 2. APROPRIAÇÃO POR SALDO DE PARCELA INDIVIDUAL (DECOMPOSIÇÃO DE FLUXO EM N PARCELAS)
  // ===================================================================================

  test("2. [BACEN SALDO DE PARCELA] Decomposição do contrato SAC em N saldos de parcelas com aditividade de feixe") {
    // Na metodologia de Apropriação por Saldo de Parcela (BACEN / IFRS 9), cada parcela futura k
    // detém sua própria fatia de principal A_k viva durante os períodos 1..k e acumula juros
    // diariamente/mensalmente sobre seu próprio saldo.
    // Verificamos a Invariante de Aditividade de Feixe:
    //   SD_{m-1} = \sum_{k=m}^N A_k  ==>  J_m = r_m * SD_{m-1} = \sum_{k=m}^N (r_m * A_k)

    val principalCents  = 600000000L // R$ 6.000.000,00
    val nInstallments   = 24
    val duPerMonth      = 21
    val dailyLogRate16  = 3968253968254L // ~10.52% a.a. contínua

    val dailyFactor16    = QuimeraCategoricalDecimal.expFactor64(dailyLogRate16)
    val monthlyFactor16  = QuimeraCategoricalDecimal.powFactor64(dailyFactor16, duPerMonth)
    val monthlyNetRate16 = new QFactor64(monthlyFactor16 - BASE_16)

    // Quotas de principal por parcela em escala 16 para máxima precisão interna: A_k = R$ 250.000,00
    val quotaPrincipalQ128 = QDec128.fromCents(principalCents / nInstallments).toInternal16

    // Vetor colunar SoA com os saldos de principal de cada parcela k (0 a 23)
    val installmentPrincipalVec = new QDec128ColumnarVector(nInstallments)
    for (idx <- 0 until nInstallments) {
      installmentPrincipalVec.setQDec128(idx, quotaPrincipalQ128)
    }

    // Para cada mês m = 1..24, apropria os juros individualmente por saldo de parcela em aberto (k >= m)
    // e compara com o juro calculado sobre o Saldo Devedor global do contrato
    for (m <- 1 to nInstallments) {
      val openInstallmentsCount = nInstallments - m + 1
      val contractOpeningBalanceQ128 = quotaPrincipalQ128 * QDec128.fromLong(openInstallmentsCount.toLong)
      val contractInterestQ128       = contractOpeningBalanceQ128 * monthlyNetRate16

      // Soma da apropriação individual de cada parcela k ainda viva (k de m até N)
      var sumParcelInterestQ128 = QDec128.Zero
      for (kIdx <- (m - 1) until nInstallments) {
        val parcelPrincipal        = installmentPrincipalVec.getQDec128(kIdx)
        val parcelInterestForMonth = parcelPrincipal * monthlyNetRate16
        sumParcelInterestQ128      = sumParcelInterestQ128 + parcelInterestForMonth
      }

      // Paridade exata em centavos (ABNT NBR 5891 Half-Even) entre o cálculo global e a soma por saldo de parcela
      assert(
        sumParcelInterestQ128.projectCentsRound2HalfEven === contractInterestQ128.projectCentsRound2HalfEven,
        s"Mês $m: soma dos juros por saldo de parcela (${sumParcelInterestQ128.projectCentsRound2HalfEven}) != juro do saldo global (${contractInterestQ128.projectCentsRound2HalfEven})"
      )

      // Ao final do mês m, a parcela (m-1) é liquidada (seu saldo de principal vai a zero)
      installmentPrincipalVec.set(m - 1, 0L, 0L)
    }

    // Verifica que todas as 24 parcelas foram integralmente baixadas no vetor colunar
    assert(installmentPrincipalVec.sumQDec128.isZero, "Todas as parcelas devem ter saldo zero após o encerramento do cronograma")
  }

  // ===================================================================================
  // 3. LIQUIDAÇÃO ANTECIPADA E VALOR PRESENTE POR PARCELA (RESOLUÇÃO CMN / BACEN)
  // ===================================================================================

  test("3. [BACEN LIQUIDAÇÃO ANTECIPADA] Deságio a Valor Presente de parcelas SAC vincendas via expFactor64(-r)") {
    // Segundo normas do BACEN (Direito à Liquidação Antecipada com Redução Proporcional de Juros),
    // o valor presente na data t_liq das parcelas vincendas descontadas à taxa contratada deve
    // reproduzir exatamente o saldo devedor atualizado na data t_liq.
    val principalCents = 240000000L // R$ 2.400.000,00
    val nInstallments  = 12
    val duPerMonth     = 21
    val dailyLogRate16 = 4500000000000L // 0.045% ao dia útil

    val quotaQ128        = QDec128.fromCents(principalCents / nInstallments).toInternal16 // R$ 200.000,00 de amortização por mês
    val monthlyFactor16  = QuimeraCategoricalDecimal.expFactor64(dailyLogRate16 * duPerMonth)
    val monthlyNetRate16 = new QFactor64(monthlyFactor16 - BASE_16)

    // Constrói os fluxos de caixa contratuais P_k = A_k + J_k para k = 1..12
    val cashFlowsQ128 = new Array[QDec128](nInstallments)
    for (k <- 1 to nInstallments) {
      val openBalanceQ128 = quotaQ128 * QDec128.fromLong((nInstallments - k + 1).toLong)
      val interestQ128    = openBalanceQ128 * monthlyNetRate16
      cashFlowsQ128(k - 1) = quotaQ128 + interestQ128
    }

    // Simula liquidação antecipada imediatamente após o pagamento da 4ª parcela (t_liq = mês 4, restam 8 parcelas: k = 5..12)
    // Saldo devedor contábil após a 4ª parcela = 8 * R$ 200.000,00 = R$ 1.600.000,00 (160.000.000 centavos)
    val expectedPayoffCents = (principalCents / nInstallments) * 8L

    // Desconta cada fluxo futuro P_k (k = 5..12) de t_k de volta para t_4 usando a exponencial negativa de Q128
    var presentValueQ128   = QDec128.Zero
    val discountOneMonth16 = new QFactor64(QuimeraCategoricalDecimal.expFactor64(-dailyLogRate16 * duPerMonth))

    for (k <- nInstallments to 5 by -1) {
      // Adiciona o fluxo P_k no vencimento t_k e traz 1 mês a valor presente usando o fator de desconto Q128
      presentValueQ128 = (presentValueQ128 + cashFlowsQ128(k - 1)) * discountOneMonth16
    }

    val actualPayoffCents = presentValueQ128.projectCentsRound2HalfEven
    assert(
      Math.abs(actualPayoffCents - expectedPayoffCents) <= 1L,
      s"Valor presente das parcelas vincendas ($actualPayoffCents) deve igualar o saldo devedor ($expectedPayoffCents)"
    )
  }

  // ===================================================================================
  // 4. CONTRATO SAC PÓS-FIXADO (IPCA + JUROS REAIS) COM MOTOR FINANCIALCATEGORICALKERNELV2
  // ===================================================================================

  test("4. [BACEN SAC PÓS-FIXADO] Correção Monetária IPCA + Juros Reais com recálculo de quota por saldo remanescente") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00040000)
    val isBus   = Array.fill(maxDays)(true)

    // Curva de IPCA com inflação mensal variável entre 0,35% e 0,65% ao mês
    val rawIPCA = new Array[Double](FinancialCategoricalKernelV2.MAX_MONTHS)
    var ipcaIdx = 4500.0
    for (m <- 0 until FinancialCategoricalKernelV2.MAX_MONTHS) {
      rawIPCA(m) = ipcaIdx
      val monthlyInflation = 0.0035 + ((m % 5) * 0.00075)
      ipcaIdx *= (1.0 + monthlyInflation)
    }

    val engine = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Contrato SAC Imobiliário / Corporativo: R$ 5.000.000,00 em 36 meses, IPCA + 8,00% a.a.
    val initialPrincipalCents = 500000000L
    val nMonths = 36
    val daysPerMonth = 30 // calendário de 30 dias para aniversário mensal IPCA

    var currentBalanceQ128           = QDec128.fromCents(initialPrincipalCents).toInternal16
    var totalMonetaryCorrectionCents = 0L
    var totalRealInterestCents       = 0L
    var totalPrincipalPaidCents      = 0L

    // Taxa real mensal equivalente a 8% a.a. via log1p / exp em Q128: ln(1.08)/12
    val monthlyRealLogRate16 = QuimeraCategoricalDecimal.log1pFactor64(800000000000000L) / 12L
    val monthlyRealFactor16  = QuimeraCategoricalDecimal.expFactor64(monthlyRealLogRate16)
    val monthlyRealNetRate16 = new QFactor64(monthlyRealFactor16 - BASE_16)

    for (k <- 1 to nMonths) {
      val remainingInstallments = nMonths - k + 1
      val startDay = (k - 1) * daysPerMonth
      val endDay   = k * daysPerMonth

      // 1. Consulta fator de correção monetária pura (IPCA, spread 0%) no motor Quimera O(1)
      val ipcaFactorDouble = QuimeraNativeMath.evalRow(
        engine, startDay, endDay, FinancialCategoricalKernelV2.IDX_IPCA, 15.toByte, 1.0, 0.0
      )
      val ipcaFactor16  = Math.round(ipcaFactorDouble * 1e16)
      val ipcaNetRate16 = new QFactor64(ipcaFactor16 - BASE_16)

      // 2. Apropria Correção Monetária sobre o Saldo Devedor de Abertura (COSIF Atualização Monetária)
      val openingCents            = currentBalanceQ128.projectCentsRound2HalfEven
      val monetaryCorrectionCents = (currentBalanceQ128 * ipcaNetRate16).projectCentsRound2HalfEven
      val updatedBalanceCents     = openingCents + monetaryCorrectionCents
      val updatedBalanceQ128      = QDec128.fromCents(updatedBalanceCents).toInternal16

      // 3. Quota de Amortização SAC calculada sobre o Saldo Devedor Atualizado (SD* / (N - k + 1))
      val amortQuotaCents: Long = if (remainingInstallments == 1) {
        updatedBalanceCents
      } else {
        (updatedBalanceQ128 / remainingInstallments.toLong).projectCentsRound2HalfEven
      }

      // 4. Juros Reais calculados sobre o Saldo Devedor Atualizado (SD* * (F_juros - 1))
      val realInterestCents = (updatedBalanceQ128 * monthlyRealNetRate16).projectCentsRound2HalfEven

      // 5. Atualiza o Saldo Devedor para o próximo período
      val closingCents = updatedBalanceCents - amortQuotaCents
      currentBalanceQ128 = QDec128.fromCents(closingCents).toInternal16

      totalMonetaryCorrectionCents += monetaryCorrectionCents
      totalRealInterestCents       += realInterestCents
      totalPrincipalPaidCents      += amortQuotaCents
    }

    // INVARIANTE CONTÁBIL PÓS-FIXADA:
    // Total Amortizado == Principal Original + Total de Correção Monetária Apropriada
    assert(
      totalPrincipalPaidCents === initialPrincipalCents + totalMonetaryCorrectionCents,
      s"Total amortizado ($totalPrincipalPaidCents) deve igualar Principal ($initialPrincipalCents) + Correção Monetária ($totalMonetaryCorrectionCents)"
    )
    assert(currentBalanceQ128.isZero, "O saldo devedor pós-fixado após a 36ª parcela deve ser exatamente R$ 0,00")
    assert(totalRealInterestCents > 0L && totalMonetaryCorrectionCents > 0L)
  }

  // ===================================================================================
  // 5. INTEGRAÇÃO SPARK WSCG + VETOR COLUNAR ZERO-HEAP PARA CARTEIRA SAC
  // ===================================================================================

  private def runSacBatchAppropriation(
    qArr: Array[Long],
    rArr: Array[Long],
    factors16: Array[Long],
    nInstallments: Int,
    iterations: Int
  ): Long = {
    var acc = 0L
    var iter = 0
    while (iter < iterations) {
      var idx = 0
      while (idx < nInstallments) {
        val q = qArr(idx)
        val r = rArr(idx)
        val f = factors16(idx)
        // Apropriação do saldo da parcela idx via Q128 bare-metal
        val p1 = Math.multiplyHigh(r, f)
        val p0 = r * f
        val rScaled = QuimeraCategoricalDecimal.div128By64Unsigned(p1, p0, BASE_16)
        val qIntPart  = q * (f / BASE_16)
        val qFracPart = QuimeraCategoricalDecimal.signedMonoidMul16Safe(q * BASE_16, f % BASE_16) / BASE_16
        acc += (qIntPart + qFracPart + rScaled)
        idx += 1
      }
      iter += 1
    }
    acc
  }

  test("5. [SPARK WSCG + ZERO-HEAP] Processamento em lote de parcelas SAC e auditoria de 0 bytes no Heap") {
    val spark = SparkSession.builder()
      .appName("Quimera-BACEN-SAC-Integration")
      .master("local[2]")
      .config("spark.sql.codegen.wholeStage", "true")
      .getOrCreate()

    import spark.implicits._

    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00040168) // ~10.65% a.a.
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(2000.0)

    val engine = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)
    val bcast  = spark.sparkContext.broadcast(engine)

    // Cria uma carteira de 60 parcelas SAC de um contrato corporativo no Spark DataFrame
    // Cada linha representa uma parcela k = 1..60 com sua janela [0, 21*k) dias úteis
    val nInstallments = 60
    val quotaCents    = 10000000L // R$ 100.000,00 de principal por parcela (Contrato de R$ 6.000.000,00)

    val installmentsDf = (1 to nInstallments).map { k =>
      (k.toLong, 0.toShort, (k * 21).toShort, 0.toByte, 15.toByte, 1.0, 0.0)
    }.toDF("installmentId", "startEpochDay", "endEpochDay", "indexerCode", "annivDay", "pctIndexer", "spreadAa")

    // Calcula o fator B3 O(1) via Catalyst Whole-Stage Codegen para todas as 60 parcelas
    val rows = installmentsDf.withB3Factor(bcast, "factorB3").collect().sortBy(_.getAs[Long]("installmentId"))
    assert(rows.length === nInstallments)
    spark.stop()

    // Transfere as quotas de principal para o QDec128ColumnarVector e prepara os fatores de apropriação
    val vecQuotas = new QDec128ColumnarVector(nInstallments)
    val factors16 = new Array[Long](nInstallments)
    for (i <- 0 until nInstallments) {
      val qDec = QDec128.fromCents(quotaCents).toInternal16
      vecQuotas.setQDec128(i, qDec)
      factors16(i) = Math.round(rows(i).getAs[Double]("factorB3") * 1e16)
    }

    // Auditoria Zero-Heap durante 10.000 ciclos de apropriação por saldo de parcela sobre as 60 parcelas (600.000 ops)
    val threadBean = ManagementFactory.getThreadMXBean.asInstanceOf[com.sun.management.ThreadMXBean]
    val threadId   = Thread.currentThread().getId

    // Warmup JIT C2 completo do método de apropriação em lote
    val warmupAcc = runSacBatchAppropriation(vecQuotas.qArr, vecQuotas.rArr, factors16, nInstallments, 5000)

    val bytesBefore   = threadBean.getThreadAllocatedBytes(threadId)
    val checkAcc      = warmupAcc + runSacBatchAppropriation(vecQuotas.qArr, vecQuotas.rArr, factors16, nInstallments, 10000)
    val bytesAfter    = threadBean.getThreadAllocatedBytes(threadId)
    val allocatedBytes = bytesAfter - bytesBefore

    assert(checkAcc != 0L)
    assert(allocatedBytes === 0L, s"Apropriação colunar SAC alocou $allocatedBytes bytes no Heap (esperado 0 bytes)")

    // Verifica os saldos atualizados das parcelas no vetor colunar via mulFactor64InPlace
    for (i <- 0 until nInstallments) {
      vecQuotas.mulFactor64InPlace(i, new QFactor64(factors16(i)))
      assert(
        vecQuotas.getQDec128(i).projectCentsRound2HalfEven > quotaCents,
        s"Parcela ${i + 1} deve ter saldo apropriado maior que o principal base"
      )
    }
  }

  // ===================================================================================
  // 6. TESTES DE BORDA (BOUNDARY & EDGE CASES) PARA FINALIZAÇÃO E HOMOLOGAÇÃO
  // ===================================================================================

  test("6. [BORDA SAC: MICRO-PRINCIPAL] Contratos de R$ 0,01 (1 centavo) e R$ 0,07 em 12 parcelas sem perda ou saldo negativo") {
    for (microPrincipalCents <- Seq(1L, 5L, 7L, 11L, 13L)) {
      val nInstallments = 12
      var balanceQ128   = QDec128.fromCents(microPrincipalCents).toInternal16
      var sumAmortCents = 0L

      for (k <- 1 to nInstallments) {
        val rem = nInstallments - k + 1
        val openCents = balanceQ128.projectCentsRound2HalfEven
        val amortCents = if (rem == 1) {
          openCents
        } else {
          // Garante que a quota arredondada jamais exceda o saldo aberto em micro-contratos
          Math.min(openCents, (balanceQ128 / rem.toLong).projectCentsRound2HalfEven)
        }
        assert(amortCents >= 0L && amortCents <= openCents, s"Quota inválida $amortCents para saldo $openCents")
        val closeCents = openCents - amortCents
        sumAmortCents += amortCents
        balanceQ128 = QDec128.fromCents(closeCents).toInternal16
      }

      assert(sumAmortCents === microPrincipalCents, s"Falha no fechamento de micro-principal ($microPrincipalCents centavos)")
      assert(balanceQ128.isZero, s"Saldo final deve ser zero para micro-principal ($microPrincipalCents centavos)")
    }
  }

  test("7. [BORDA SAC: PRAZOS E VOLUMES EXTREMOS] Parcela Única (N=1) e 35 Anos (N=420) com Bilhão de Reais (R$ 999.999.999,99)") {
    // 7.1 Caso Degenerado N = 1 (Bullet / Parcela Única)
    val bulletPrincipalCents = 987654321L // R$ 9.876.543,21
    val bulletFactor16       = QuimeraCategoricalDecimal.expFactor64(5000000000000L * 21) // 21 DU
    val bulletNetRate        = new QFactor64(bulletFactor16 - BASE_16)
    val bulletBalanceQ128    = QDec128.fromCents(bulletPrincipalCents).toInternal16
    val bulletAmortCents     = (bulletBalanceQ128 / 1L).projectCentsRound2HalfEven
    val bulletInterestCents  = (bulletBalanceQ128 * bulletNetRate).projectCentsRound2HalfEven
    assert(bulletAmortCents === bulletPrincipalCents)
    assert(bulletInterestCents > 0L)

    // 7.2 Caso Extremo N = 420 meses (35 anos) com R$ 999.999.999,99 (99.999.999.999 centavos)
    val jumboPrincipalCents = 99999999999L
    val nMonths35Years      = 420
    val monthlyNetRate      = new QFactor64(QuimeraCategoricalDecimal.expFactor64(3500000000000L * 21) - BASE_16)

    var balanceQ128   = QDec128.fromCents(jumboPrincipalCents).toInternal16
    var totalAmort    = 0L
    var totalInterest = 0L

    for (k <- 1 to nMonths35Years) {
      val rem = nMonths35Years - k + 1
      val openCents = balanceQ128.projectCentsRound2HalfEven
      val amortCents = if (rem == 1) openCents else (balanceQ128 / rem.toLong).projectCentsRound2HalfEven
      val interestCents = (balanceQ128 * monthlyNetRate).projectCentsRound2HalfEven
      val closeCents = openCents - amortCents

      totalAmort    += amortCents
      totalInterest += interestCents
      balanceQ128    = QDec128.fromCents(closeCents).toInternal16
    }

    assert(totalAmort === jumboPrincipalCents, "Contrato Jumbo de 420 meses deve fechar 100% do principal ao centavo")
    assert(balanceQ128.isZero, "Saldo final após 420 meses deve ser R$ 0,00")
    assert(totalInterest > jumboPrincipalCents, "Em 35 anos os juros acumulados devem superar o principal")
  }

  test("8. [BORDA SAC: TAXA ZERO E CARÊNCIA] Juros 0% (r=0) e Contrato com Carência de Principal (Grace Period)") {
    // 8.1 Taxa Zero (r = 0): expFactor64(0) == BASE_16 -> juro líquido == 0 em todos os períodos
    val zeroFactor16  = QuimeraCategoricalDecimal.expFactor64(0L)
    assert(zeroFactor16 === BASE_16)
    val zeroNetRate   = new QFactor64(zeroFactor16 - BASE_16)
    val principalQ128 = QDec128.fromCents(10000000L).toInternal16
    assert((principalQ128 * zeroNetRate).projectCentsRound2HalfEven === 0L)

    // 8.2 Contrato de 24 meses com 6 meses de Carência de Principal (só paga juros de k=1..6, amortiza SAC de k=7..24)
    val graceMonths = 6
    val totalMonths = 24
    val monthlyNet  = new QFactor64(QuimeraCategoricalDecimal.expFactor64(4000000000000L * 21) - BASE_16)

    var balQ128  = principalQ128
    var sumAmort = 0L

    for (k <- 1 to totalMonths) {
      val openCents = balQ128.projectCentsRound2HalfEven
      val interestCents = (balQ128 * monthlyNet).projectCentsRound2HalfEven
      assert(interestCents > 0L)

      val amortCents = if (k <= graceMonths) {
        0L // Durante a carência não há amortização de principal
      } else {
        val remAmortMonths = totalMonths - k + 1
        if (remAmortMonths == 1) openCents else (balQ128 / remAmortMonths.toLong).projectCentsRound2HalfEven
      }

      sumAmort += amortCents
      balQ128 = QDec128.fromCents(openCents - amortCents).toInternal16
    }

    assert(sumAmort === 10000000L, "Após a carência, as 18 parcelas de amortização devem somar 100% do principal")
    assert(balQ128.isZero)
  }

  test("9. [BORDA SAC: DEFLAÇÃO / CORREÇÃO NEGATIVA] SAC Pós-Fixado sob deflação mensal contínua (IPCA negativo)") {
    // Sob deflação, o fator mensal é < 1.0 (ex: -0,45% ao mês -> ipcaNetRate16 < 0)
    // Verifica que a multiplicação de QDec128 por QFactor64 negativo preserva o invariante canônico e fecha o saldo
    val initialPrincipalCents = 100000000L // R$ 1.000.000,00
    val nMonths = 12

    // Taxa de deflação contínua mensal de -0,45% e taxa real de juros de +0,50% ao mês
    val deflationFactor16 = QuimeraCategoricalDecimal.expFactor64(-45000000000000L)
    assert(deflationFactor16 < BASE_16, "Fator de deflação deve ser estritamente menor que 1.0")
    val deflationNetRate  = new QFactor64(deflationFactor16 - BASE_16) // Negativo!

    val realInterestFactor16 = QuimeraCategoricalDecimal.expFactor64(50000000000000L)
    val realInterestNetRate  = new QFactor64(realInterestFactor16 - BASE_16)

    var currentBalanceQ128      = QDec128.fromCents(initialPrincipalCents).toInternal16
    var totalDeflationAdjCents  = 0L
    var totalPrincipalPaidCents = 0L

    for (k <- 1 to nMonths) {
      val rem = nMonths - k + 1
      val openCents = currentBalanceQ128.projectCentsRound2HalfEven

      // Ajuste deflacionário (negativo)
      val deflationDeltaQ128  = currentBalanceQ128 * deflationNetRate
      assert(deflationDeltaQ128.isNegative, "Ajuste de deflação deve ser negativo")
      val deflationDeltaCents = deflationDeltaQ128.projectCentsRound2HalfEven
      assert(deflationDeltaCents < 0L)

      val updatedBalanceCents = openCents + deflationDeltaCents
      val updatedBalanceQ128  = QDec128.fromCents(updatedBalanceCents).toInternal16

      val amortCents = if (rem == 1) updatedBalanceCents else (updatedBalanceQ128 / rem.toLong).projectCentsRound2HalfEven
      val realInterestCents = (updatedBalanceQ128 * realInterestNetRate).projectCentsRound2HalfEven
      assert(realInterestCents > 0L)

      totalDeflationAdjCents  += deflationDeltaCents
      totalPrincipalPaidCents += amortCents
      currentBalanceQ128       = QDec128.fromCents(updatedBalanceCents - amortCents).toInternal16
    }

    assert(totalDeflationAdjCents < 0L, "Soma da correção monetária em deflação deve ser negativa")
    assert(
      totalPrincipalPaidCents === initialPrincipalCents + totalDeflationAdjCents,
      "Total amortizado sob deflação deve igualar Principal Inicial + Ajuste Deflacionário acumulado"
    )
    assert(currentBalanceQ128.isZero, "Saldo final após a 12ª parcela sob deflação deve ser zero")
  }

  test("10. [BORDA ABNT NBR 5891] Empates exatos de 0,5 centavo (Par vs Ímpar, Positivo vs Negativo)") {
    // 10,005 reais = 1000,5 centavos (centavo 0 é PAR -> arredonda para 1000 centavos no Half-Even, 1001 no Half-Up)
    val tieEvenPos = QDec128.fromString("10.005")
    assert(tieEvenPos.projectCentsTrunc2 === 1000L)
    assert(tieEvenPos.projectCentsRound2HalfUp === 1001L)
    assert(tieEvenPos.projectCentsRound2HalfEven === 1000L)

    // 10,015 reais = 1001,5 centavos (centavo 1 é ÍMPAR -> arredonda para 1002 centavos tanto no Half-Even quanto no Half-Up)
    val tieOddPos = QDec128.fromString("10.015")
    assert(tieOddPos.projectCentsTrunc2 === 1001L)
    assert(tieOddPos.projectCentsRound2HalfUp === 1002L)
    assert(tieOddPos.projectCentsRound2HalfEven === 1002L)

    // Simetria negativa exata: -10,005 reais e -10,015 reais
    val tieEvenNeg = QDec128.fromString("-10.005")
    assert(tieEvenNeg.projectCentsTrunc2 === -1000L)
    assert(tieEvenNeg.projectCentsRound2HalfUp === -1001L)
    assert(tieEvenNeg.projectCentsRound2HalfEven === -1000L)

    val tieOddNeg = QDec128.fromString("-10.015")
    assert(tieOddNeg.projectCentsTrunc2 === -1001L)
    assert(tieOddNeg.projectCentsRound2HalfUp === -1002L)
    assert(tieOddNeg.projectCentsRound2HalfEven === -1002L)
  }

  test("11. [BORDA ALGEBRA Q128] Transição de 1 ULP (10^-16), limites de Underflow/Overflow de exp e singularidades") {
    // 11.1 Carry/Borrow de 1 ULP na fronteira entre q e r
    val almostOne = QDec128(0L, BASE_16 - 1L)
    val oneUlp    = QDec128(0L, 1L)
    val exactOne  = almostOne + oneUlp
    assert(exactOne.q === 1L && exactOne.r === 0L, "0.9999999999999999 + 1 ULP deve fazer carry exato para 1.0")
    assert((exactOne - oneUlp) === almostOne, "1.0 - 1 ULP deve fazer borrow exato para (0, BASE_16 - 1)")

    val negAlmostZero = QDec128(-1L, BASE_16 - 1L) // -0.0000000000000001 (-1 ULP)
    assert((negAlmostZero + oneUlp).isZero, "-1 ULP + 1 ULP deve resultar em zero canônico (0, 0)")

    // 11.2 Fronteira de Underflow de exp128: q = -37 vs q = -38
    // e^(-37) ~ 8.533e-17 -> truncado na escala 16 é 0, enquanto e^(-36) ~ 2.319e-16 -> r = 2 ULPs
    val (qM36, rM36) = QuimeraCategoricalDecimal.exp128(-36L, 0L)
    assert(qM36 === 0L && rM36 >= 2L, s"exp(-36) deve preservar ULPs positivos na escala 16 (obtido r=$rM36)")
    val (qM38, rM38) = QuimeraCategoricalDecimal.exp128(-38L, 0L)
    assert(qM38 === 0L && rM38 === 0L, "exp(-38) deve convergir limpiamente para zero (sub-quântico)")

    // 11.3 Fronteira de Overflow de exp128: q = 43 (válido) vs q = 44 (ArithmeticException)
    val (q43, r43) = QuimeraCategoricalDecimal.exp128(43L, 0L)
    assert(q43 > 0L && r43 >= 0L)
    intercept[ArithmeticException] {
      QuimeraCategoricalDecimal.exp128(44L, 0L)
    }

    // 11.4 Fronteira singular de log1pFactor64 (x <= -1 é indefinido) e divisões por zero
    assert(QuimeraCategoricalDecimal.log1pFactor64(0L) === 0L)
    intercept[IllegalArgumentException] {
      QuimeraCategoricalDecimal.log1pFactor64(-BASE_16)
    }
    intercept[ArithmeticException] {
      QuimeraCategoricalDecimal.div128By64Unsigned(0L, 100L, 0L)
    }
    intercept[ArithmeticException] {
      QuimeraCategoricalDecimal.divFactor64Safe(BASE_16, 0L)
    }
    intercept[ArithmeticException] {
      val _ = QDec128.One / QDec128.Zero
    }
  }

  test("12. [BORDA D+0 E MULTI-ESCALA] Janela degenerada (0 dias úteis) e isomorfismo entre escalas 0 a 18") {
    val maxDays = FinancialCategoricalKernelV2.MAX_DAYS
    val rawCDI  = Array.fill(maxDays)(0.00040168)
    val isBus   = Array.fill(maxDays)(true)
    val rawIPCA = Array.fill(FinancialCategoricalKernelV2.MAX_MONTHS)(2000.0)
    val engine  = FinancialCategoricalKernelV2.buildEngine(rawCDI, isBus, rawIPCA)

    // Janela D+0 [u, u) com 0 dias úteis deve retornar fator neutro 1.00000000 em todos os indexadores
    for (idxCode <- Seq(
      FinancialCategoricalKernelV2.IDX_CDI_PURE,
      FinancialCategoricalKernelV2.IDX_CDI_PCT,
      FinancialCategoricalKernelV2.IDX_IPCA
    )) {
      val factorD0 = QuimeraNativeMath.evalRow(engine, 150, 150, idxCode, 15.toByte, 1.0, 0.06)
      assert(factorD0 === 1.0, s"Fator em janela D+0 [150, 150) para indexador $idxCode deve ser exatamente 1.0")
    }

    // Isomorfismo de valor inteiro através de todas as 19 fibras (escala 0 até escala 18)
    val baseVal = QDec128.fromLong(42L, QScale.INTEGER)
    for (s <- 0 to 18) {
      val rescaled = baseVal.rescale(s.toByte)
      assert(rescaled.q === 42L && rescaled.r === 0L && rescaled.scale === s.toByte)
      assert(rescaled.isEquivalent(baseVal), s"Falha de equivalência categórica na escala $s")
    }
  }
}
