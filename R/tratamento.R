library(dplyr)
library(lubridate)
library(slider)


#' Calcula o IPCA acumulado em 12 meses via janela móvel.
#'
#' Usa o produto encadeado dos índices mensais: prod(1 + x/100) - 1.
#' Os primeiros 11 meses resultam em NA (janela incompleta).
#'
#' @param df Tibble com colunas `data` (Date) e `ipca_mm` (numeric),
#'   conforme retornado por `coletar_ipca_mensal()`.
#'
#' @return O mesmo tibble de entrada com a coluna adicional:
#'   \item{acumulado_12m}{Variação percentual acumulada em 12 meses (numeric).}
calcular_acumulado_12m <- function(df) {
  df |>
    arrange(data) |>
    mutate(
      acumulado_12m = slider::slide_dbl(
        ipca_mm,
        ~ (prod(1 + .x / 100) - 1) * 100,
        .before    = 11,
        .complete  = TRUE
      )
    )
}


#' Calcula o IPCA acumulado no ano (janeiro a dezembro, reiniciando a cada ano).
#'
#' O acumulado de janeiro é igual à própria variação mensal de janeiro.
#'
#' @param df Tibble com colunas `data` (Date) e `ipca_mm` (numeric),
#'   conforme retornado por `coletar_ipca_mensal()`.
#'
#' @return O mesmo tibble de entrada com a coluna adicional:
#'   \item{acumulado_ano}{Variação percentual acumulada no ano corrente (numeric).}
calcular_acumulado_ano <- function(df) {
  df |>
    arrange(data) |>
    mutate(ano = year(data)) |>
    group_by(ano) |>
    mutate(
      acumulado_ano = (cumprod(1 + ipca_mm / 100) - 1) * 100
    ) |>
    ungroup() |>
    select(-ano)
}


#' Prepara os dados para o gráfico de sazonalidade do IPCA.
#'
#' Cada ano vira uma série separada. O ano mais recente recebe a cor principal
#' (#282f6b); os demais recebem um gradiente de cinza claro a cinza médio,
#' do mais antigo ao mais recente.
#'
#' @param df        Tibble com colunas `data` (Date) e `ipca_mm` (numeric).
#' @param ano_inicio Primeiro ano a incluir na visualização. Padrão: 2015.
#'
#' @return Tibble com colunas:
#'   \item{mes}{Número do mês (1–12, integer).}
#'   \item{ano}{Ano como character (para uso em escalas discretas de cor).}
#'   \item{ipca_mm}{Variação percentual mensal (numeric).}
#'   \item{cor}{Cor hexadecimal atribuída ao ano (character).}
#'   \item{destaque}{TRUE somente para o ano mais recente (logical).}
preparar_sazonal <- function(df, ano_inicio = 2015) {
  ano_atual <- year(max(df$data))

  anos_presentes  <- sort(unique(year(df$data[year(df$data) >= ano_inicio])))
  anos_anteriores <- anos_presentes[anos_presentes != ano_atual]

  n <- length(anos_anteriores)
  cores_anteriores <- if (n > 0) {
    grDevices::colorRampPalette(c("#d4d4d4", "#8a8a8a"))(n)
  } else {
    character(0)
  }

  paleta <- stats::setNames(
    c(cores_anteriores, "#282f6b"),
    c(as.character(anos_anteriores), as.character(ano_atual))
  )

  df |>
    filter(year(data) >= ano_inicio) |>
    mutate(
      mes      = month(data),
      ano      = as.character(year(data)),
      cor      = paleta[ano],
      destaque = ano == as.character(ano_atual)
    ) |>
    select(mes, ano, ipca_mm, cor, destaque)
}


#' Calcula a contribuição de cada grupo do IPCA à variação mensal total.
#'
#' Contribuição = (variação do grupo × peso do grupo) / 100.
#' A soma das contribuições dos 9 grupos deve reproduzir o IPCA cheio do mês;
#' caso `df_ipca` seja fornecido, a função emite aviso para meses com
#' divergência superior a 0,1 pp.
#'
#' @param df_grupos Tibble com colunas `data`, `grupo`, `variacao` e `peso`,
#'   conforme retornado por `coletar_ipca_grupos()`.
#' @param df_ipca   (Opcional) Tibble com colunas `data` e `ipca_mm` para o
#'   sanity check. Padrão: NULL (verificação não executada).
#'
#' @return Lista nomeada com dois elementos:
#'   \item{historico}{Tibble completo com coluna adicional `contribuicao`.}
#'   \item{mes_atual}{Recorte do mês mais recente disponível.}
preparar_contribuicoes <- function(df_grupos, df_ipca = NULL) {
  historico <- df_grupos |>
    mutate(contribuicao = variacao * peso / 100)

  if (!is.null(df_ipca)) {
    divergencias <- historico |>
      group_by(data) |>
      summarise(soma_contrib = sum(contribuicao, na.rm = TRUE), .groups = "drop") |>
      left_join(select(df_ipca, data, ipca_mm), by = "data") |>
      filter(abs(soma_contrib - ipca_mm) > 0.1)

    if (nrow(divergencias) > 0) {
      message(sprintf(
        paste0(
          "Sanity check: %d mes(es) com diferenca > 0,1pp entre",
          " soma das contribuicoes e IPCA cheio."
        ),
        nrow(divergencias)
      ))
    }
  }

  mes_atual <- max(historico$data)

  list(
    historico = historico,
    mes_atual = filter(historico, data == mes_atual)
  )
}


#' Expande a meta anual de inflação para frequência mensal.
#'
#' A série 13521 (BCB) divulga um único valor por ano. Esta função replica
#' esse valor para todos os meses do respectivo ano via join por ano.
#'
#' @param df_ipca Tibble com coluna `data` (Date), conforme
#'   retornado por `coletar_ipca_mensal()`.
#' @param df_meta Tibble com colunas `data` (Date) e `meta` (numeric),
#'   conforme retornado por `coletar_meta_inflacao()`.
#'
#' @return Tibble com as colunas de `df_ipca` mais:
#'   \item{meta}{Meta central de inflação para o ano do mês (numeric).
#'     NA para anos sem meta definida na série.}
preparar_meta_mensal <- function(df_ipca, df_meta) {
  meta_por_ano <- df_meta |>
    mutate(ano = year(data)) |>
    # Mantém apenas a última observação de cada ano (BCB pode revisar)
    slice_max(data, by = ano, with_ties = FALSE) |>
    select(ano, meta)

  df_ipca |>
    mutate(ano = year(data)) |>
    left_join(meta_por_ano, by = "ano") |>
    select(-ano)
}
