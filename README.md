# Relatório Mensal do IPCA

Relatório automatizado em [Quarto](https://quarto.org) que analisa o IPCA
(Índice de Preços ao Consumidor Amplo) a partir de dados públicos do
Banco Central do Brasil e do IBGE.

## Fontes de dados

| Série | Fonte | Conteúdo |
|-------|-------|----------|
| 433 | SGS/BCB via `rbcb` | IPCA variação mensal |
| 13521 | SGS/BCB via `rbcb` | Meta de inflação (CMN) |
| Tabela 7060 | SIDRA/IBGE via `sidrar` | IPCA por grupos de despesa |

## Estrutura

```
relatorio_ipca.qmd   # documento principal
R/
  coleta.R           # funções de coleta (BCB + IBGE)
  tratamento.R       # cálculos e preparação dos dados
  graficos.R         # funções ggplot2
```

## Como rodar

### Pré-requisitos

- R ≥ 4.1  
- Quarto ≥ 1.4  
- Pacotes R (instale uma vez):

```r
install.packages(c(
  "rbcb", "sidrar",
  "dplyr", "tidyr", "lubridate", "slider",
  "ggplot2", "scales", "stringr", "forcats",
  "sessioninfo"
))
```

### Renderizar

```bash
quarto render relatorio_ipca.qmd
```

O HTML gerado (`relatorio_ipca.html`) é ignorado pelo Git.
Para visualizar durante edições:

```bash
quarto preview relatorio_ipca.qmd
```

### Atualização mensal

O cabeçalho YAML contém `freeze: auto`: os chunks só são re-executados quando
o código muda, portanto basta rodar `quarto render` após a divulgação do IPCA
pelo IBGE para obter o relatório atualizado.
