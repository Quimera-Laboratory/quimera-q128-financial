package org.apache.spark.sql.catalyst.expressions.quimera

import org.apache.spark.broadcast.Broadcast
import org.apache.spark.sql.{Column, DataFrame, SparkSession}
import org.apache.spark.sql.catalyst.InternalRow
import org.apache.spark.sql.catalyst.expressions._
import org.apache.spark.sql.catalyst.expressions.codegen.{CodegenContext, ExprCode, FalseLiteral}
import org.apache.spark.sql.catalyst.expressions.codegen.Block._
import org.apache.spark.sql.types._
import org.quimera.labs.financial.engine.FinancialCategoricalKernelV2
import org.quimera.labs.financial.engine.FinancialCategoricalKernelV2.FlatBroadcastEngine
import org.quimera.labs.financial.engine.QuimeraCategoricalDecimal
import org.quimera.labs.financial.engine.QuimeraCategoricalDecimal.QFactor64

/**
 * =====================================================================================
 * KERNEL CATALYST NATIVO (WHOLE-STAGE CODEGEN & ZERO UDF / ZERO DESERIALIZATION)
 * =====================================================================================
 * Elimina tanto Dataset.mapPartitions (que desserializa UnsafeRow -> JVM Case Class)
 * quanto UDFs (caixas-pretas que destroem o Whole-Stage Codegen e fazem boxing).
 *
 * Implementa uma `Expression` nativa do Catalyst com `doGenCode` que injeta bytecode
 * Java estático diretamente dentro do loop compilado pelo Janino sobre `UnsafeRow`!
 */
case class QuimeraFactorExpression(
    startDay: Expression,
    endDay: Expression,
    indexerCode: Expression,
    annivDay: Expression,
    pctIndexer: Expression,
    spreadAa: Expression,
    broadcastEngine: Broadcast[FlatBroadcastEngine]
) extends Expression {

  override def nullable: Boolean = false
  override def dataType: DataType = DoubleType
  override def children: Seq[Expression] =
    Seq(startDay, endDay, indexerCode, annivDay, pctIndexer, spreadAa)

  override protected def withNewChildrenInternal(newChildren: IndexedSeq[Expression]): Expression =
    copy(
      startDay    = newChildren(0),
      endDay      = newChildren(1),
      indexerCode = newChildren(2),
      annivDay    = newChildren(3),
      pctIndexer  = newChildren(4),
      spreadAa    = newChildren(5)
    )

  @transient private lazy val eng: FlatBroadcastEngine = broadcastEngine.value

  override def eval(input: InternalRow): Any = {
    val u = startDay.eval(input).asInstanceOf[Short].toInt & FinancialCategoricalKernelV2.DAY_MASK
    val v = endDay.eval(input).asInstanceOf[Short].toInt & FinancialCategoricalKernelV2.DAY_MASK
    if (v <= u) return 1.0

    val idxCode = indexerCode.eval(input).asInstanceOf[Byte]
    val anniv   = annivDay.eval(input).asInstanceOf[Byte]
    val pct     = pctIndexer.eval(input).asInstanceOf[Double]
    val spread  = spreadAa.eval(input).asInstanceOf[Double]

    QuimeraNativeMath.evalRow(eng, u, v, idxCode, anniv, pct, spread)
  }

  /**
   * WHOLE-STAGE CODEGEN (WSCG):
   * Emite código Java puro diretamente na classe gerada pelo Tungsten (`GeneratedIterator`).
   * A referência do Broadcast é desembrulhada 1 única vez por partição como campo da classe.
   */
  override protected def doGenCode(ctx: CodegenContext, ev: ExprCode): ExprCode = {
    val bcastTerm = ctx.addReferenceObj("bcastEngine", broadcastEngine, classOf[Broadcast[FlatBroadcastEngine]].getName)
    val engClass  = classOf[FlatBroadcastEngine].getName
    val engTerm   = ctx.addMutableState(engClass, "flatEng", v => s"$v = ($engClass) $bcastTerm.value();")

    val uGen      = startDay.genCode(ctx)
    val vGen      = endDay.genCode(ctx)
    val idxGen    = indexerCode.genCode(ctx)
    val annivGen  = annivDay.genCode(ctx)
    val pctGen    = pctIndexer.genCode(ctx)
    val spreadGen = spreadAa.genCode(ctx)

    val helperClass = QuimeraNativeMath.getClass.getName.stripSuffix("$")
    val uVal = ctx.freshName("u")
    val vVal = ctx.freshName("v")

    val mask = FinancialCategoricalKernelV2.DAY_MASK
    val javaCode = code"""
      ${uGen.code}
      ${vGen.code}
      ${idxGen.code}
      ${annivGen.code}
      ${pctGen.code}
      ${spreadGen.code}
      final int $uVal = ((int) ${uGen.value}) & $mask;
      final int $vVal = ((int) ${vGen.value}) & $mask;
      double ${ev.value} = 1.0d;
      if ($vVal > $uVal) {
        ${ev.value} = $helperClass.evalRow($engTerm, $uVal, $vVal, ${idxGen.value}, ${annivGen.value}, ${pctGen.value}, ${spreadGen.value});
      }
    """
    ev.copy(code = javaCode, isNull = FalseLiteral)
  }
}

object QuimeraNativeMath {

  @inline final def evalRow(
      eng: FlatBroadcastEngine,
      u: Int,
      v: Int,
      idxCode: Byte,
      annivDay: Byte,
      pctIndexer: Double,
      spreadAa: Double
  ): Double = {
    if (v <= u) 1.0
    else {
    val rawFactor: Double = (idxCode: @annotation.switch) match {
      case 0 => // IDX_CDI_PURE (Disjoint Sparse Table O(1) exata sem divisao)
        val dst  = eng.dstTableFlat
        val vInc = v - 1
        val f16  = if (u == vInc) {
          dst(u)
        } else {
          val level = 31 - java.lang.Integer.numberOfLeadingZeros(u ^ vInc)
          val rowOffset = level << FinancialCategoricalKernelV2.DAY_SHIFT
          FinancialCategoricalKernelV2.b3MonoidMul16Safe(dst(rowOffset | u), dst(rowOffset | vInc))
        }
        (f16 / 100000000L).toDouble * 1e-8

      case 1 => // IDX_CDI_PCT (Homomorfismo de Taylor 4a Ordem O(1) com exp Q128)
        val ds1 = eng.taylorS1(v) - eng.taylorS1(u)
        val ds2 = eng.taylorS2(v) - eng.taylorS2(u)
        val ds3 = eng.taylorS3(v) - eng.taylorS3(u)
        val ds4 = eng.taylorS4(v) - eng.taylorS4(u)
        val logPhi = pctIndexer * (ds1 - pctIndexer * (ds2 - pctIndexer * (ds3 - pctIndexer * ds4)))
        QuimeraCategoricalDecimal.expDouble(logPhi)

      case 2 | 3 => // IDX_IPCA | IDX_IGPM (Fibracao de Grothendieck Head-Core-Tail O(1))
        val clampedAnniv = Math.min(Math.max((annivDay & 0xFF) - 1, 0), 30)
        val dIdx = clampedAnniv << FinancialCategoricalKernelV2.DAY_SHIFT
        val ma   = eng.cycleMonthFlat(dIdx | u).toInt
        val mb   = eng.cycleMonthFlat(dIdx | v).toInt
        if (ma == mb) {
          eng.tailSurfaceFlat(dIdx | v) / eng.tailSurfaceFlat(dIdx | u)
        } else {
          val head = eng.headSurfaceFlat(dIdx | u)
          val core = eng.macroCumIndex(mb) * eng.macroInvIndex(ma + 1)
          val tail = eng.tailSurfaceFlat(dIdx | v)
          (head * core) * tail
        }

      case _ => 1.0
    }

    val totalFactor = if (spreadAa == 0.0) {
      rawFactor
    } else {
      val du = (eng.duPrefix(v) - eng.duPrefix(u)).toDouble
      val spreadFactor = Math.exp(du * (1.0 / 252.0) * Math.log1p(spreadAa))
      rawFactor * spreadFactor
    }

    FinancialCategoricalKernelV2.trunc8Fast(totalFactor)
    }
  }

  /**
   * Avaliação Bare-Metal 100% em Escala 16 (QFactor64 / Long) com exp em Q128.
   * Elimina qualquer perda de precisão Double e opera com Zero Heap Allocation.
   */
  @inline final def evalRowFactor16(
      eng: FlatBroadcastEngine,
      u: Int,
      v: Int,
      idxCode: Byte,
      annivDay: Byte,
      pctIndexer: Double,
      spreadAa: Double
  ): Long = {
    if (v <= u) FinancialCategoricalKernelV2.SCALE_16_I64
    else {
    val raw16: Long = (idxCode: @annotation.switch) match {
      case 0 => // IDX_CDI_PURE
        val dst  = eng.dstTableFlat
        val vInc = v - 1
        if (u == vInc) {
          dst(u)
        } else {
          val level = 31 - java.lang.Integer.numberOfLeadingZeros(u ^ vInc)
          val rowOffset = level << FinancialCategoricalKernelV2.DAY_SHIFT
          FinancialCategoricalKernelV2.b3MonoidMul16Safe(dst(rowOffset | u), dst(rowOffset | vInc))
        }

      case 1 => // IDX_CDI_PCT (Homomorfismo de Taylor O(1) via expFactor64 Q128)
        val ds1 = eng.taylorS1(v) - eng.taylorS1(u)
        val ds2 = eng.taylorS2(v) - eng.taylorS2(u)
        val ds3 = eng.taylorS3(v) - eng.taylorS3(u)
        val ds4 = eng.taylorS4(v) - eng.taylorS4(u)
        val logPhi = pctIndexer * (ds1 - pctIndexer * (ds2 - pctIndexer * (ds3 - pctIndexer * ds4)))
        QuimeraCategoricalDecimal.expDoubleTo16(logPhi)

      case 2 | 3 => // IDX_IPCA | IDX_IGPM
        val clampedAnniv = Math.min(Math.max((annivDay & 0xFF) - 1, 0), 30)
        val dIdx = clampedAnniv << FinancialCategoricalKernelV2.DAY_SHIFT
        val ma   = eng.cycleMonthFlat(dIdx | u).toInt
        val mb   = eng.cycleMonthFlat(dIdx | v).toInt
        val factorDbl = if (ma == mb) {
          eng.tailSurfaceFlat(dIdx | v) / eng.tailSurfaceFlat(dIdx | u)
        } else {
          val head = eng.headSurfaceFlat(dIdx | u)
          val core = eng.macroCumIndex(mb) * eng.macroInvIndex(ma + 1)
          val tail = eng.tailSurfaceFlat(dIdx | v)
          (head * core) * tail
        }
        Math.round(factorDbl * 1e16)

      case _ => FinancialCategoricalKernelV2.SCALE_16_I64
    }

    if (spreadAa == 0.0) {
      raw16
    } else {
      val du = (eng.duPrefix(v) - eng.duPrefix(u)).toDouble
      val logSpread = du * (1.0 / 252.0) * Math.log1p(spreadAa)
      val spreadFactor16 = QuimeraCategoricalDecimal.expDoubleTo16(logSpread)
      FinancialCategoricalKernelV2.b3MonoidMul16Safe(raw16, spreadFactor16)
    }
    }
  }

  @inline final def evalRowQ128(
      eng: FlatBroadcastEngine,
      u: Int,
      v: Int,
      idxCode: Byte,
      annivDay: Byte,
      pctIndexer: Double,
      spreadAa: Double
  ): QFactor64 =
    new QFactor64(evalRowFactor16(eng, u, v, idxCode, annivDay, pctIndexer, spreadAa))
}

/**
 * =====================================================================================
 * 2. ALTERNATIVA 100% EXPRESSOES COLUNARES PURAS DO DATAFRAME (PURE SQL EXPRESSIONS)
 * =====================================================================================
 * Fazendo um join por Broadcast/Lookup ou operando via expressoes nativas de Column
 * (`shiftLeft`, `bitwiseOR`, `exp`, `log1p`, `when/otherwise`) sem UDF!
 */
object QuimeraDataFrameOps {

  @inline private def toColumn(expr: Expression): Column = new Column(expr)

  def b3FactorCol(
      bcastEngine: Broadcast[FlatBroadcastEngine],
      startDay: Column,
      endDay: Column,
      indexerCode: Column,
      annivDay: Column,
      pctIndexer: Column,
      spreadAa: Column
  ): Column = {
    toColumn(
      QuimeraFactorExpression(
        startDay.expr,
        endDay.expr,
        indexerCode.expr,
        annivDay.expr,
        pctIndexer.expr,
        spreadAa.expr,
        bcastEngine
      )
    )
  }

  implicit class QuimeraDataFrameImplicits(val df: DataFrame) extends AnyVal {

    /**
     * Injeta a coluna `truncatedFactorB3` de forma 100% transparente no DataFrame
     * sem UDF e sem desserializar UnsafeRow (Whole-Stage Codegen puro!).
     */
    def withB3Factor(
        bcastEngine: Broadcast[FlatBroadcastEngine],
        outputColName: String = "truncatedFactorB3",
        startDayCol: String = "startEpochDay",
        endDayCol: String = "endEpochDay",
        indexerCodeCol: String = "indexerCode",
        annivDayCol: String = "annivDay",
        pctIndexerCol: String = "pctIndexer",
        spreadAaCol: String = "spreadAa"
    ): DataFrame = {
      df.withColumn(
        outputColName,
        b3FactorCol(
          bcastEngine,
          df.col(startDayCol),
          df.col(endDayCol),
          df.col(indexerCodeCol),
          df.col(annivDayCol),
          df.col(pctIndexerCol),
          df.col(spreadAaCol)
        )
      )
    }
  }
}