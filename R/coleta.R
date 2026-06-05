library(rbcb)
library(sidrar)
library(dplyr)
library(tidyr)
library(lubridate)


#' Coleta o IPCA mensal (variação percentual mensal) do Banco Central.
#'
#' Fonte: SGS/BCB, série 433.
#'
#' @param data_inicio Data de início no formato "YYYY-MM-DD". Padrão: "1980-01-01".
#' @param data_fim    Data de fim no formato "YYYY-MM-DD". Padrão: data de hoje.
#'
#' @return Tibble com colunas:
#'   \item{data}{Primeiro dia do mês de referência (Date).}
#'   \item{ipca_mm}{Variação percentual mensal (numeric).}
coletar_ipca_mensal <- function(data_inicio = "1980-01-01",
                                data_fim    = Sys.Date()) {
  rbcb::get_series(
    code       = 433,
    start_date = data_inicio,
    end_date   = data_fim,
    as         = "tibble"
  ) |>
    rename(ipca_mm = `433`) |>
    mutate(data = as.Date(date)) |>
    select(data, ipca_mm)
}


#' Coleta a meta de inflação definida pelo CMN.
#'
#' Fonte: SGS/BCB, série 13521.
#'
#' @param data_inicio Data de início no formato "YYYY-MM-DD". Padrão: "1999-01-01".
#' @param data_fim    Data de fim no formato "YYYY-MM-DD". Padrão: data de hoje.
#'
#' @return Tibble com colunas:
#'   \item{data}{Primeiro dia do ano de referência (Date).}
#'   \item{meta}{Meta central de inflação em pontos percentuais (numeric).}
coletar_meta_inflacao <- function(data_inicio = "1999-01-01",
                                  data_fim    = Sys.Date()) {
  rbcb::get_series(
    code       = 13521,
    start_date = data_inicio,
    end_date   = data_fim,
    as         = "tibble"
  ) |>
    rename(meta = `13521`) |>
    mutate(data = as.Date(date)) |>
    select(data, meta)
}


#' Coleta o IPCA por grupos de despesa (variação mensal e peso na cesta).
#'
#' Fonte: IBGE/SIDRA, tabela 7060, variáveis 63 (variação mensal) e 66 (peso).
#' Grupos cobertos pelo classificador C315:
#'   7170 Alimentação e bebidas, 7445 Habitação, 7486 Artigos de residência,
#'   7558 Vestuário, 7625 Transportes, 7660 Saúde e cuidados pessoais,
#'   7712 Despesas pessoais, 7766 Educação, 7786 Comunicação.
#'
#' @param data_inicio Período inicial no formato "YYYYMM". Padrão: "199401".
#' @param data_fim    Período final no formato "YYYYMM". Padrão: mês corrente.
#'
#' @return Tibble tidy com colunas:
#'   \item{data}{Primeiro dia do mês de referência (Date).}
#'   \item{grupo}{Nome do grupo de despesa (character).}
#'   \item{variacao}{Variação percentual mensal do grupo (numeric).}
#'   \item{peso}{Peso do grupo na cesta de consumo em pontos percentuais (numeric).}
coletar_ipca_grupos <- function(data_inicio = "199401",
                                data_fim    = format(Sys.Date(), "%Y%m")) {
  grupos_str <- paste(c(7170, 7445, 7486, 7558, 7625, 7660, 7712, 7766, 7786),
                      collapse = ",")
  periodo    <- paste0(data_inicio, "-", data_fim)

  # sidrar::get_sidra aceita o caminho da API do SIDRA diretamente
  buscar <- function(variavel) {
    sidrar::get_sidra(
      api = paste0("/t/7060/n1/all/v/", variavel, "/p/", periodo, "/c315/", grupos_str)
    ) |>
      as_tibble() |>
      transmute(
        data  = as.Date(paste0(`Mês (Código)`, "01"), format = "%Y%m%d"),
        grupo = `Geral, grupo, subgrupo, item e subitem`,
        valor = as.numeric(Valor)
      )
  }

  variacao <- buscar(63) |> rename(variacao = valor)
  peso     <- buscar(66) |> rename(peso     = valor)

  left_join(variacao, peso, by = c("data", "grupo")) |>
    arrange(data, grupo)
}
