# Estudo de Caso no R — Estatística 2 (UPE)

Análise estatística desenvolvida em **R** e **R Markdown** para a disciplina de **Estatística 2 (SOF0027G)** do curso de Engenharia de Software da Universidade de Pernambuco (UPE) — Campus Garanhuns, ministrada pelo Prof. Dr. Lucas Silva do Amaral.

O projeto aplica testes de hipóteses para duas populações (independentes, pareadas e proporções), correlação linear e regressão linear simples sobre dados operacionais e comerciais da **Rede de Supermercados Serra Verde** (unidades Centro e Heliópolis).

## Etapas Analisadas

1. **Valor gasto por compra:** Estatísticas descritivas, Teste Z para duas médias (variâncias conhecidas), Teste F para igualdade de variâncias e Teste t com variância combinada.
2. **Tempo de espera na fila do caixa:** Diagrama de caixa (*boxplot*), Teste F, Teste t de Welch para variâncias heterogêneas e análise da aproximação de Welch-Satterthwaite.
3. **Preços da cesta básica:** Análise de amostras dependentes e Teste t pareado.
4. **Programa de fidelidade (Teste A/B):** Teste Z para comparação de duas proporções amostrais sem correção de continuidade.
5. **Preço promocional vs. Quantidade vendida:** Diagrama de dispersão, correlação linear de Pearson, ajuste de regressão linear simples ($\hat{y} = \hat{a}x + \hat{b}$), tabela ANOVA, análise de resíduos (homocedasticidade) e discussão sobre extrapolação.

## Estrutura do Repositório

```text
.
├── estudo_caso.R          # Script R comentado com todos os cálculos e geração de gráficos
├── relatorio.Rmd          # Documento fonte em R Markdown com código, saídas e análises
├── relatorio.pdf          # Relatório final compilado em PDF
└── graficos/              # Visualizações exportadas pelo script
    ├── etapa2_boxplot.png
    ├── etapa5_dispersao.png
    └── etapa5_residuos.png
