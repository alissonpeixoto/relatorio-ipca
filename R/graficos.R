library(ggplot2)
library(dplyr)
library(lubridate)
library(scales)
library(stringr)
library(forcats)

COR_PRIMARIA <- "#282f6b"
COR_LARANJA  <- "#d97706"
COR_VERDE    <- "#059669"
COR_CINZA    <- "#6b7280"

# Formata número com vírgula decimal (pt-BR), sem símbolo de unidade
.fmt_br <- function(x, digits = 2) {
  formatC(x, format = "f", digits = digits, decimal.mark = ",")
}


#' Gráfico de barras do IPCA mensal (últimos 24 meses).
#'
#' Barras positivas em azul (#282f6b), negativas em âmbar (#d97706).
#' O eixo y é truncado ao intervalo dos dados (coord_cartesian) e exibe
#' rótulos numéricos com vírgula decimal. Cada barra recebe anotação do valor.
#'
#' @param df Tibble com colunas `data` (Date) e `ipca_mm` (numeric).
#'
#' @return Objeto ggplot.
grafico_ipca_mensal <- function(df) {
  df_plot <- df |>
    arrange(data) |>
    slice_tail(n = 24) |>
    mutate(
      cor_barra = if_else(ipca_mm >= 0, COR_PRIMARIA, COR_LARANJA),
      rotulo    = .fmt_br(ipca_mm),
      vjust_txt = if_else(ipca_mm >= 0, -0.35, 1.35)
    )

  y_lim <- c(
    min(df_plot$ipca_mm) - 0.15,
    max(df_plot$ipca_mm) + 0.45
  )

  ggplot(df_plot, aes(x = data, y = ipca_mm)) +
    geom_col(aes(fill = cor_barra), width = 25) +
    geom_text(
      aes(label = rotulo, vjust = vjust_txt),
      size     = 2.8,
      color    = COR_CINZA,
      fontface = "bold"
    ) +
    scale_fill_identity() +
    scale_x_date(
      date_breaks = "2 months",
      date_labels = "%b\n%Y"
    ) +
    scale_y_continuous(
      labels = label_number(decimal.mark = ",", accuracy = 0.01)
    ) +
    coord_cartesian(ylim = y_lim) +
    labs(
      title = "IPCA — Variação Mensal",
      x     = NULL,
      y     = "Variação (%)"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank()
    )
}


#' Gráfico do IPCA acumulado em 12 meses com meta variável e banda de tolerância.
#'
#' Exibe: (1) linha do acumulado 12m; (2) linha tracejada verde da meta central;
#' (3) banda semitransparente meta ± 1,5 p.p.; (4) caixa com o último valor
#' no canto superior direito do gráfico.
#'
#' @param df      Tibble com colunas `data` (Date) e `acumulado_12m` (numeric),
#'   conforme retornado por `calcular_acumulado_12m()`.
#' @param df_meta Tibble com colunas `data` (Date) e `meta` (numeric),
#'   conforme retornado por `preparar_meta_mensal()`.
#'
#' @return Objeto ggplot.
grafico_ipca_12m <- function(df, df_meta) {
  df_plot <- df |>
    filter(!is.na(acumulado_12m)) |>
    left_join(select(df_meta, data, meta), by = "data")

  ultimo       <- slice_max(df_plot, data, n = 1)
  rotulo_ult   <- paste0(.fmt_br(ultimo$acumulado_12m), "%")

  ggplot(df_plot, aes(x = data)) +
    geom_ribbon(
      aes(ymin = meta - 1.5, ymax = meta + 1.5),
      fill  = COR_VERDE,
      alpha = 0.12,
      na.rm = TRUE
    ) +
    geom_line(
      aes(y = meta),
      color     = COR_VERDE,
      linetype  = "dashed",
      linewidth = 0.7,
      na.rm     = TRUE
    ) +
    geom_line(
      aes(y = acumulado_12m),
      color     = COR_PRIMARIA,
      linewidth = 0.9
    ) +
    annotate(
      "label",
      x          = max(df_plot$data),
      y          = Inf,
      label      = rotulo_ult,
      hjust      = 1,
      vjust      = 1.4,
      size       = 4,
      fontface   = "bold",
      color      = COR_PRIMARIA,
      fill       = "white",
      label.size = 0.35
    ) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    scale_y_continuous(
      labels = label_number(decimal.mark = ",", suffix = "%", accuracy = 0.1)
    ) +
    labs(
      title = "IPCA Acumulado em 12 Meses e Meta de Inflação",
      x     = NULL,
      y     = "Acumulado 12m (%)"
    ) +
    theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank())
}


#' Gráfico de sazonalidade: uma linha por ano com paleta derivada dos dados.
#'
#' Utiliza as colunas `cor` e `destaque` produzidas por `preparar_sazonal()`:
#' anos anteriores recebem tons de cinza; o ano atual recebe #282f6b com linha
#' mais espessa. A legenda exibe todos os anos.
#'
#' @param df_saz Tibble com colunas `mes`, `ano`, `ipca_mm`, `cor`, `destaque`,
#'   conforme retornado por `preparar_sazonal()`.
#'
#' @return Objeto ggplot.
grafico_sazonal <- function(df_saz) {
  paleta_anos    <- df_saz |> distinct(ano, cor)    |> { \(x) setNames(x$cor, x$ano) }()
  espessura_anos <- df_saz |> distinct(ano, destaque) |>
    mutate(lw = if_else(destaque, 1.3, 0.45)) |>
    { \(x) setNames(x$lw, x$ano) }()

  ggplot(df_saz, aes(x = mes, y = ipca_mm, color = ano, linewidth = ano)) +
    geom_line() +
    scale_color_manual(values = paleta_anos,    name = NULL) +
    scale_linewidth_manual(values = espessura_anos, guide = "none") +
    scale_x_continuous(
      breaks = 1:12,
      labels = c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun",
                 "Jul", "Ago", "Set", "Out", "Nov", "Dez")
    ) +
    scale_y_continuous(
      labels = label_number(decimal.mark = ",", accuracy = 0.01)
    ) +
    labs(
      title = "Sazonalidade do IPCA",
      x     = NULL,
      y     = "Variação Mensal (%)"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor = element_blank(),
      legend.position  = "right"
    )
}


#' Gráfico de barras horizontais das contribuições dos grupos ao IPCA do mês.
#'
#' As barras são ordenadas da menor para a maior contribuição.
#' Contribuição positiva em azul (#282f6b), negativa em âmbar (#d97706).
#' Cada barra recebe rótulo em p.p. fora da barra.
#'
#' @param df Tibble com colunas `grupo`, `variacao`, `peso` e, opcionalmente,
#'   `contribuicao`. Tipicamente o elemento `$mes_atual` de
#'   `preparar_contribuicoes()`. Se `contribuicao` estiver ausente, é calculada
#'   como `variacao * peso / 100`.
#'
#' @return Objeto ggplot.
grafico_contribuicoes <- function(df) {
  df_plot <- df |>
    mutate(
      contribuicao = if ("contribuicao" %in% names(df)) contribuicao
                     else variacao * peso / 100,
      grupo_label  = str_wrap(grupo, width = 32),
      cor_barra    = if_else(contribuicao >= 0, COR_PRIMARIA, COR_LARANJA),
      hjust_txt    = if_else(contribuicao >= 0, -0.15, 1.15),
      rotulo       = paste0(.fmt_br(contribuicao), " p.p.")
    ) |>
    arrange(contribuicao) |>
    mutate(grupo_label = fct_inorder(grupo_label))

  x_lim <- c(
    min(df_plot$contribuicao) - 0.08,
    max(df_plot$contribuicao) + 0.18
  )

  ggplot(df_plot, aes(x = contribuicao, y = grupo_label, fill = cor_barra)) +
    geom_col(width = 0.7) +
    geom_text(
      aes(label = rotulo, hjust = hjust_txt),
      size  = 3,
      color = COR_CINZA
    ) +
    scale_fill_identity() +
    coord_cartesian(xlim = x_lim) +
    labs(
      title = "Contribuição dos Grupos ao IPCA do Mês",
      x     = "Contribuição (p.p.)",
      y     = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank()
    )
}
