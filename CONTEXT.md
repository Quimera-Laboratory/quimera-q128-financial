# CONTEXT SNAPSHOT: Quimera B3/BACEN Spark Engine

**Data do Snapshot:** 2026-11-07  
**Projeto:** `quimera-q128-financial`  
**Organização / Grupo Maven:** `org.quimera.labs.financial`  
**Versão:** `2.0.0-RELEASE`  
**Repositório Git / Maven Packages:** `https://github.com/Quimera-Laboratory/quimera-q128-financial`  
**Scala / Spark:** Scala 2.12.18 | Apache Spark 3.5.1 | sbt 1.9.9 | sbt-jmh 0.4.7  
**Status do Projeto:** Estável, 100% testado (76/76 testes aprovados em 9 suítes), benchmarks JMH implementados e esteira CI/CD configurada para deploy automático no Maven Repository online.

---

## 1. Visão Geral e Propósito do Sistema

O **Quimera B3/BACEN Spark Engine** é um motor algébrico-categórico de alta performance para apropriação e cálculo de fatores acumulados de indexadores financeiros (**CDI, SELIC, IPCA/NTN-B, IGP-M**) sobre carteiras massivas (**40+ milhões de contratos**).

O sistema atende a três requisitos fundamentais:
1. **Complexidade estritamente constante $O(1)$** por operação no caminho crítico via Disjoint Sparse Table (DST), Homomorfismo de Taylor e Fibrações de Grothendieck.
2. **Zero Heap Allocation** no processamento de carteiras, eliminando pausas de *Garbage Collection* e otimizando a cache L1d/L2 (*Mechanical Sympathy*).
3. **Paridade bit-a-bit** com os manuais de cálculo da B3, normas do BACEN e convenções ANBIMA.

---

## 2. Árvore de Diretórios e Componentes

```text
quimera-q128-financial/
├── .github/workflows/
│   ├── ci-maven-deploy.yml                         # Esteira CI/CD: Testes + Deploy automático no Maven Repo Online
│   └── release.yml                                 # Versionamento semântico, Git Tag, Release e publicação Maven
├── .mvn/
│   └── settings.xml                                # Credenciais de deploy Maven (GitHub Packages & Sonatype)
├── build.sbt                                       # Configurações SBT, flags de inlining C2, JmhPlugin e publishTo
├── pom.xml                                         # Descritor Maven equivalente com distributionManagement
├── project/
│   ├── build.properties                            # SBT 1.9.9
│   └── plugins.sbt                                 # sbt-jmh 0.4.7
├── Q128_JMH_BENCHMARK_REPORT.md                   # Relatório completo dos benchmarks JMH vs BigDecimal
├── CONTEXT.md                                      # Snapshot integral de contexto (este arquivo)
├── README.md                                       # Guia do projeto e instruções de execução
└── src/
    ├── main/scala/
    │   ├── org/quimera/labs/financial/
    │   │   ├── engine/
    │   │   │   ├── FinancialCategoricalKernelV2.scala   # Kernel 1D flat, DST Overflow-Safe, Taylor e Grothendieck
    │   │   │   ├── QuimeraCategoricalDecimal.scala      # Módulo Q128: QDec128, QInt128, QFactor64, exp128, SoA
    │   │   │   └── QuimeraSparkBenchmarkApp.scala       # Aplicação Spark executável para 40M contratos
    │   │   └── benchmark/
    │   │       ├── QuimeraJmhBenchmark.scala            # Benchmarks do kernel financeiro (DST, Taylor, Grothendieck)
    │   │       ├── QDec128JmhBenchmark.scala            # Benchmarks do Q128 vs java.math.BigDecimal e BigInt
    │   │       └── Q128ExpJmhBenchmark.scala            # Benchmarks de exponenciação Q128 (expFactor64 / exp128)
    │   └── org/apache/spark/sql/catalyst/expressions/quimera/
    │       └── QuimeraFactorExpression.scala            # Catalyst Codegen nativo (doGenCode) sem UDF
    └── test/scala/org/quimera/labs/financial/engine/
        ├── QuimeraRegulatoryParitySpec.scala       # Paridade regulatória B3 bit-a-bit
        ├── QuimeraThirtyFiveYearsSpec.scala         # Simulação de contratos de 35 anos (8.820 dias úteis)
        ├── QuimeraPerformanceSlaSpec.scala          # Monitoramento de SLA (> 12M ops/s bare-metal, Spark < 2.5s)
        ├── QuimeraZeroAllocationSpec.scala          # Auditoria de ThreadMXBean para 0 bytes alocados na heap
        ├── QuimeraExtremeTortureSpec.scala          # Tortura numérica extrema de bordas
        ├── QuimeraCodegenVerificationSpec.scala     # Whole-Stage Codegen Tungsten verification
        ├── QuimeraCategoricalDecimalSpec.scala      # Testes de validação matemática e exponencial do Q128
        ├── QuimeraTwentyExtremeScenariosSpec.scala  # 20 cenários de estresse de mercado
        └── QuimeraBacenSacAppropriationIntegrationSpec.scala # Integração SAC BACEN por Saldo de Parcela + Bordas
```

---

## 3. Fundamentação Algébrica e Categórica (Q128)

### 3.1 Teoria das Categorias e Fibração de Grothendieck
O modelo substitui `java.math.BigDecimal` por uma **Fibração de Grothendieck** $p: \mathcal{E} \to \mathcal{S}$ sobre o poset finito de escalas $\mathcal{S} = (\{0, 1, \dots, 18\}, \le)$:
- **Base $\mathcal{S}$:** Escalas decimais regulatórias (`QScale`):
  - `INTEGER` (0)
  - `CENTS` (2 - BACEN)
  - `FOREX` (4 - PTAX)
  - `VNA` (6 - ANBIMA NTN-B)
  - `B3_FACTOR` (8 - DI/Selic)
  - `INTERNAL` (16 - Precisão Estendida)
  - `MAX` (18 - Limite 64-bit)
- **Fibras $\mathcal{E}_s$ (Extensão Central de Schreier):** Cada elemento $X \in \mathcal{E}_s$ é um par canônico $(q, r) \in \mathbb{Z} \times [0, 10^s - 1]$ armazenado em dois registradores da CPU (`RDX:RAX`):
  $$X = q + r \cdot 10^{-s}$$
- **Adjunção de Mudança de Base ($F_{s_1 \to s_2} \dashv G_{s_2 \to s_1}$):**
  - **Pullback $F$ (Extensão Livre):** $F_{s_1 \to s_2}(q, r) = (q, r \cdot 10^{s_2 - s_1})$ sem perda de precisão.
  - **Pushforward $G$ (Esquecimento/Projeção):** $G_{s_2 \to s_1}(q, r) = (q, \lfloor r / 10^{s_2 - s_1} \rfloor)$ com suporte a truncamento (`DOWN`) e `HALF_UP`.
- **Coproduto Fibrado:** Operações heterogêneas $X_1 \in \mathcal{E}_{s_1}$ e $X_2 \in \mathcal{E}_{s_2}$ são resolvidas no colimite $s_{\max} = \max(s_1, s_2)$.

---

## 4. Síntese dos Resultados JMH Oficiais

Resultados obtidos com OpenJDK 17 + JMH 1.37:

| Operação | Q128 / Bare-Metal | BigDecimal / BigInt | Speedup |
| :--- | :---: | :---: | :---: |
| **Redução Vetorial (10.000 contratos)** | **13.403 ns/op** | 251.088 ns/op | **18.73x** |
| **Mudança de Escala $\to$ Centavos BACEN** | **18,32 ns/op** | 113,08 ns/op | **6.17x** |
| **Mudança de Escala $\to$ VNA ANBIMA** | **18,53 ns/op** | 115,65 ns/op | **6.24x** |
| **Mudança de Escala $\to$ Fator B3** | **19,10 ns/op** | 71,12 ns/op | **3.72x** |
| **Adição Inteira 128-bits** | **4,07 ns/op** | 21,78 ns/op | **5.35x** |
| **Adição Decimal Bare-Metal** | **4,43 ns/op** | 20,22 ns/op | **4.57x** |
| **Adição Decimal `QDec128`** | **6,61 ns/op** | 20,22 ns/op | **3.06x** |
| **Multiplicação Bare-Metal Safe** | **83,40 ns/op** | 195,41 ns/op | **2.34x** |
| **Multiplicação Decimal `QDec128`** | **90,71 ns/op** | 195,41 ns/op | **2.15x** |
| **Divisão por Long (1000)** | **46,81 ns/op** | 90,99 ns/op | **1.94x** |
| **Comparação Lexicográfica** | **2,02 ns/op** | 4,12 ns/op | **2.04x** |

---

## 5. Status da Suíte de Testes

- **Comando:** `sbt test`
- **Total de Suítes:** 9
- **Total de Testes:** 76
- **Falhas:** 0
- **Sucesso:** 100%

---

## 6. Comandos Chave para Continuidade

```bash
# 1. Compilação padrão
sbt compile

# 2. Executar toda a suíte de testes
sbt test

# 3. Compilar classes e geradores JMH
sbt "Jmh/compile"

# 4. Executar toda a suíte de benchmarks JMH do Q128
sbt "Jmh/compile" "Jmh/run -i 3 -wi 2 -f 1 -t 1 .*QDec128JmhBenchmark.*"

# 5. Executar benchmarks do Kernel Spark (DST, Taylor, Grothendieck)
sbt "Jmh/compile" "Jmh/run -i 2 -wi 1 -f 1 -t 1 .*QuimeraJmhBenchmark.*"

# 6. Executar benchmark Spark Tungsten local com 40M contratos
sbt "runMain org.quimera.labs.financial.engine.QuimeraSparkBenchmarkApp 40000000"

# 7. Empacotar JAR e publicar no Maven Repository online
sbt package publish
```
