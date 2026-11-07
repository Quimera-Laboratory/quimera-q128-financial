# Quimera Q128 Financial & B3/BACEN Spark Engine

[![CI & Online Maven Repository Deploy](https://github.com/Quimera-Laboratory/quimera-q128-financial/actions/workflows/ci-maven-deploy.yml/badge.svg)](https://github.com/Quimera-Laboratory/quimera-q128-financial/actions/workflows/ci-maven-deploy.yml)
[![Automatic Main Release & Maven Deploy](https://github.com/Quimera-Laboratory/quimera-q128-financial/actions/workflows/release.yml/badge.svg)](https://github.com/Quimera-Laboratory/quimera-q128-financial/actions/workflows/release.yml)
[![Branch Flow Governance Guard](https://github.com/Quimera-Laboratory/quimera-q128-financial/actions/workflows/branch-flow-guard.yml/badge.svg)](https://github.com/Quimera-Laboratory/quimera-q128-financial/actions/workflows/branch-flow-guard.yml)

Motor algébrico-categórico em **Scala 2.12 + Apache Spark 3.5 (Catalyst Whole-Stage Codegen)** para aritmética decimal exata de 128 bits (**Fibração de Grothendieck Q128**), exponenciação/logaritmo em ponto fixo e apropriação de fatores acumulados de indexadores (**CDI, SELIC, IPCA/NTN-B, IGP-M, Contratos SAC BACEN**) em carteiras massivas (**40+ milhões de contratos**) com complexidade estritamente constante **O(1)** por operação, **Zero Heap Allocation** e paridade bit-a-bit com o Caderno de Fórmulas da B3, normas do BACEN (COSIF / Resolução CMN 4.966) e ABNT NBR 5891.

---

## Instalação via Maven Repository Online (GitHub Packages)

### SBT (`build.sbt`)

```scala
resolvers += "Quimera GitHub Packages" at "https://maven.pkg.github.com/Quimera-Laboratory/quimera-q128-financial"

libraryDependencies += "org.quimera.labs.financial" %% "quimera-q128-financial" % "2.0.0-RELEASE"
```

### Apache Maven (`pom.xml`)

```xml
<repositories>
    <repository>
        <id>github</id>
        <name>Quimera-Laboratory GitHub Packages</name>
        <url>https://maven.pkg.github.com/Quimera-Laboratory/quimera-q128-financial</url>
    </repository>
</repositories>

<dependencies>
    <dependency>
        <groupId>org.quimera.labs.financial</groupId>
        <artifactId>quimera-q128-financial_2.12</artifactId>
        <version>2.0.0-RELEASE</version>
    </dependency>
</dependencies>
```

---

## Arquitetura do Projeto

```text
quimera-q128-financial/
├── .github/workflows/
│   ├── ci-maven-deploy.yml                    # Esteira CI/CD: Testes + Deploy automático no Maven Repo Online
│   └── release.yml                            # Versionamento semântico, Git Tag, Release e publicação Maven
├── .mvn/
│   └── settings.xml                           # Configuração de credenciais para deploy via Maven
├── build.sbt                                  # Configuração SBT (Scala 2.12.18 / Spark 3.5.1 / Publish Maven)
├── pom.xml                                    # Configuração Maven equivalente com distributionManagement
├── project/
│   ├── build.properties                       # Versão do SBT (1.9.9)
│   └── plugins.sbt                            # Plugin sbt-jmh (0.4.7)
├── CONTEXT.md                                 # Documentação técnica e snapshot arquitetural completo
├── Q128_JMH_BENCHMARK_REPORT.md               # Relatório de benchmarks JMH (Q128 vs BigDecimal)
└── src/
    ├── main/scala/
    │   ├── org/quimera/labs/financial/
    │   │   ├── engine/
    │   │   │   ├── FinancialCategoricalKernelV2.scala  # Kernel Flat 1D, DST Overflow-Safe, Taylor e Grothendieck
    │   │   │   ├── QuimeraCategoricalDecimal.scala     # Fibração Q128: QDec128, QInt128, QFactor64, exp128/log1p, SoA
    │   │   │   └── QuimeraSparkBenchmarkApp.scala      # Benchmark executável Spark para 40 milhões de contratos
    │   │   └── benchmark/
    │   │       ├── QuimeraJmhBenchmark.scala           # Benchmarks JMH do Kernel (DST, Taylor, Grothendieck)
    │   │       ├── QDec128JmhBenchmark.scala           # Benchmarks JMH do Q128 vs java.math.BigDecimal
    │   │       └── Q128ExpJmhBenchmark.scala           # Benchmarks JMH de expFactor64, exp128 e powFactor64
    │   └── org/apache/spark/sql/catalyst/expressions/quimera/
    │       └── QuimeraFactorExpression.scala           # Expressão Catalyst Nativa (doGenCode) + DSL DataFrame sem UDF
    └── test/scala/org/quimera/labs/financial/engine/
        ├── QuimeraRegulatoryParitySpec.scala           # Paridade regulatória B3 bit-a-bit
        ├── QuimeraThirtyFiveYearsSpec.scala            # Simulação de contratos de 35 anos (8.820 dias úteis)
        ├── QuimeraPerformanceSlaSpec.scala             # Monitoramento de SLA bare-metal e Spark Tungsten
        ├── QuimeraZeroAllocationSpec.scala             # Auditoria ThreadMXBean para 0 bytes alocados na Heap
        ├── QuimeraExtremeTortureSpec.scala             # Tortura numérica extrema de bordas
        ├── QuimeraCodegenVerificationSpec.scala        # Verificação do Whole-Stage Codegen Tungsten
        ├── QuimeraCategoricalDecimalSpec.scala         # Validação algébrica e categórica do módulo Q128
        ├── QuimeraTwentyExtremeScenariosSpec.scala     # 20 cenários extremos de estresse de mercado
        └── QuimeraBacenSacAppropriationIntegrationSpec.scala # Integração SAC BACEN por Saldo de Parcela + Bordas
```

---

## Pilares Técnicos e Matemáticos

1. **Fibração de Grothendieck Q128 (`QuimeraCategoricalDecimal`):**
   - Representa valores monetários e fatores na extensão central de Schreier $(q, r) \in \mathbb{Z} \times [0, 10^s - 1]$ em registradores nativos de 64 bits (`RDX:RAX`), com exponencial e logaritmo em ponto fixo (`expFactor64`, `exp128`, `log1pFactor64`) por redução de argumento de Tang ($2^6 = 64$) e polinômio minimax de Taylor-Horner.
2. **Zero Heap Allocation & Arrays 1D Planos (`FlatBroadcastEngine` & `QDec128ColumnarVector`):**
   - Tabelas de consulta (`dstTableFlat`, `cycleMonthFlat`, `headSurfaceFlat`, `tailSurfaceFlat`) e vetores colunares SoA operam sem alocação de objetos na Heap, eliminando pausas de *Garbage Collection*.
3. **Multiplicação do Monoide B3 Imune a Overflow Silencioso (`b3MonoidMul16Safe` / `signedMonoidMul16Safe`):**
   - Decompõe $x = q_x \cdot 10^{16} + r_x$ e $y = q_y \cdot 10^{16} + r_y$, operando produtos cruzados exatos com detecção de overflow em hardware (`Math.multiplyHigh` / `Math.multiplyExact`).
4. **Integração Transparente com `DataFrame` sem UDF (`QuimeraFactorExpression`):**
   - Emite código Java estático diretamente no laço do **Tungsten Whole-Stage Codegen** sobre `UnsafeRow`.

---

## Como Compilar, Testar, Executar e Publicar

### 1. Executar a Suíte Completa de Testes (9 Suítes / 76 Testes)
```bash
sbt test
```

### 2. Executar o Benchmark Spark de 40 Milhões de Contratos
```bash
sbt "runMain org.quimera.labs.financial.engine.QuimeraSparkBenchmarkApp 40000000"
```

### 3. Executar os Benchmarks Micro-Arquiteturais JMH
```bash
# Benchmarks Q128 vs BigDecimal
sbt "Jmh/compile" "Jmh/run -i 3 -wi 2 -f 1 -t 1 .*QDec128JmhBenchmark.*"

# Benchmarks de Exponencial em Ponto Fixo (expFactor64 / exp128)
sbt "Jmh/compile" "Jmh/run -i 3 -wi 2 -f 1 -t 1 .*Q128ExpJmhBenchmark.*"

# Benchmarks do Kernel Financeiro (DST, Taylor, Grothendieck)
sbt "Jmh/compile" "Jmh/run -i 2 -wi 1 -f 1 -t 1 .*QuimeraJmhBenchmark.*"
```

### 4. Publicar no Repositório Maven Online
```bash
# Via SBT (usa GITHUB_TOKEN ou SONATYPE_USERNAME/SONATYPE_PASSWORD)
export GITHUB_ACTOR="Quimera-Laboratory"
export GITHUB_TOKEN="<seu-token>"
sbt publish

# Ou via Apache Maven
mvn deploy -s .mvn/settings.xml -DskipTests
```

---

## Governança de Branches & Versionamento Automático

O repositório opera com duas branches principais (`develop` e `main`) e aplica governança estrita via `.github/workflows/branch-flow-guard.yml` e `.github/CODEOWNERS`:

1. **Fluxo Obrigatório (`feature/xxx -> develop -> main`):**
   - Qualquer desenvolvimento deve ocorrer em uma branch no padrão `feature/xxx`.
   - Pull Requests para `develop` só são aceitos se tiverem origem em `feature/xxx` (e publicam automaticamente um artefato `-SNAPSHOT` no repositório Maven ao serem integrados em `develop`).
   - Pull Requests para `main` só são aceitos se tiverem origem exclusiva na branch `develop`.
   - **Permissão Exclusiva do Dono (`@gemirson`):** Ninguém além do proprietário do repositório pode alterar essa sequência, fazer push direto em `develop`/`main` ou modificar os arquivos de governança em `.github/` (qualquer PR fora do padrão aberto por terceiros é fechado e bloqueado automaticamente pela esteira).
2. **Geração Automática de Versão a Cada Atualização na `main`:**
   - A cada novo dado/merge na branch `main`, o workflow `release.yml` calcula automaticamente a próxima versão semântica (`MAJOR.MINOR.PATCH`), executa toda a suíte de 77 testes, cria a tag Git `vX.Y.Z`, gera a GitHub Release oficial com os binários e publica a nova versão no repositório Maven online.

