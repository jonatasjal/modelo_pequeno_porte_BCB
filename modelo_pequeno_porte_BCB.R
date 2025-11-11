# =============================================================================
# ANÁLISE DE DADOS MACROECONÔMICOS PARA MODELAGEM PREDITIVA - VERSÃO AVANÇADA
# =============================================================================

# CARREGAMENTO DE PACOTES
carregar_pacotes <- function(pacotes) {
  for(pacote in pacotes) {
    if (!require(pacote, character.only = TRUE)) {
      install.packages(pacote, dependencies = TRUE)
      library(pacote, character.only = TRUE)
    }
  }
}

pacotes_necessarios <- c(
  "fredr", "rbcb", "sidrar", "dplyr", "tidyr", "purrr", "tsibble", "lubridate",
  "RcppRoll", "forecast", "seasonal", "mFilter", "imputeTS", "glue", "jsonlite",
  "readr", "stringr", "ggplot2", "scales", "vars", "tseries", "urca", "strucchange"
)

carregar_pacotes(pacotes_necessarios)


# CONFIGURAÇÃO INICIAL
options(rbcb_cache = FALSE)
set.seed(1984)

# =============================================================================
# COLETA DE DADOS MACROECONÔMICOS
# =============================================================================

# Definição das séries do Banco Central do Brasil
codigos_series_bc <- list(
  taxa_selic = 432,
  taxa_cambio = 3698,
  meta_inflacao = 13521,
  ipca_livres = 11428,
  indice_commodities_br = 27574,
  commod_agropecuaria = 27575,
  commod_metais = 27576,
  commod_energia = 27577,
  resultado_primario = 5783
)

# Coleta individual das séries
dados_bacen <- list()

for (nome_serie in names(codigos_series_bc)) {
  tryCatch({
    cat("Coletando:", nome_serie, "\n")
    serie_temp <- rbcb::get_series(
      code = codigos_series_bc[[nome_serie]],
      start_date = "2000-01-01",
      end_date = Sys.Date()
    )
    names(serie_temp) <- c("data", nome_serie)
    dados_bacen[[nome_serie]] <- serie_temp
    Sys.sleep(1)
  }, error = function(e) {
    cat("Erro na série", nome_serie, ":", e$message, "\n")
  })
}

# Expectativas de mercado para inflação
expectativas_inflacao <- rbcb::get_market_expectations(
  type = "inflation-12-months",
  indic = "IPCA"
)

# Expectativas para taxa Selic
expectativas_selic <- readr::read_csv(
  file = paste0(
    "https://olinda.bcb.gov.br/olinda/servico/Expectativas/versao/v1/odata/",
    "ExpectativasMercadoSelic?$filter=baseCalculo%20eq%200&$format=text/csv"
  ),
  locale = readr::locale(decimal_mark = ","),
  show_col_types = FALSE,
  progress = FALSE
)

# Dados do IBGE
dados_ipca <- sidrar::get_sidra(api = "/t/1737/n1/all/v/2263/p/all/d/v2263%202")
dados_pib <- sidrar::get_sidra(
  api = "/t/6613/n1/all/v/all/p/all/c11255/90707/d/v9319%202"
)

# Dados climáticos - Índice Niño Oceânico
dados_oni <- readr::read_table(
  "https://www.cpc.ncep.noaa.gov/data/indices/oni.ascii.txt",
  show_col_types = FALSE,
  progress = FALSE
)

# =============================================================================
# PROCESSAMENTO E TRANSFORMAÇÃO DOS DADOS
# =============================================================================

# 1. Processamento do IPCA de Preços Livres

if ("ipca_livres" %in% names(dados_bacen) && nrow(dados_bacen$ipca_livres) > 0) {

  # Visualização da série original
  p1 <- ggplot(dados_bacen$ipca_livres, aes(x = data, y = ipca_livres)) +
    geom_line(color = "#2E86AB", linewidth = 0.8) +
    labs(title = "Evolução do IPCA - Preços Livres",
         subtitle = "Série mensal original",
         x = "Data", y = "Variação Percentual (%)") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold")) +
    annotate("text",
             x = max(dados_bacen$ipca_livres$data, na.rm = TRUE),
             y = min(dados_bacen$ipca_livres$ipca_livres, na.rm = TRUE),
             label = "Fonte: Banco Central do Brasil\nAutor: Jonatas A. Liberato",
             hjust = 1, vjust = 0, size = 3, color = "gray50")

  print(p1)

  ipca_livres_ajustado <- dados_bacen |>
    purrr::chuck("ipca_livres") |>
    dplyr::filter(data >= lubridate::ymd("1999-01-01")) |>
    dplyr::mutate(
      data_trimestral = tsibble::yearmonth(data),
      ipca_acum_trim = (
        RcppRoll::roll_prodr(x = 1 + (ipca_livres / 100), n = 3) - 1
      ) * 100
    ) |>
    dplyr::filter(lubridate::month(data_trimestral) %in% c(3, 6, 9, 12)) |>
    tsibble::as_tsibble(index = data_trimestral) |>
    fabletools::model(
      ipca_livres_sazonal = feasts::X_13ARIMA_SEATS(ipca_acum_trim)
    ) |>
    fabletools::components() |>
    tsibble::as_tibble() |>
    dplyr::mutate(
      data = lubridate::as_date(data_trimestral),
      ipca_livres_ajust = season_adjust
    ) |>
    dplyr::select("data", "ipca_acum_trim", "ipca_livres_ajust")

} else {
  cat("Série IPCA livres não disponível\n")
  ipca_livres_ajustado <- tibble::tibble(data = as.Date(character()))
}

# 2. Processamento do IPCA Geral

ipca_geral <- dados_ipca |>
  dplyr::mutate(
    data = `Mês (Código)` |> lubridate::ym() |> tsibble::yearmonth(),
    ipca_mensal = Valor,
    .keep = "none"
  ) |>
  dplyr::filter(
    data >= tsibble::yearmonth("1999-01-01"),
    lubridate::month(data) %in% c(3, 6, 9, 12)
  ) |>
  tsibble::as_tsibble(index = data) |>
  fabletools::model(ipca_ajustado = feasts::X_13ARIMA_SEATS(ipca_mensal)) |>
  fabletools::components() |>
  tsibble::as_tibble() |>
  dplyr::mutate(data = lubridate::as_date(data), ipca_sazonal = season_adjust) |>
  dplyr::select("data", "ipca_mensal", "ipca_sazonal")

# Visualização do IPCA
p2 <- ggplot(ipca_geral, aes(x = data)) +
  geom_line(aes(y = ipca_mensal, color = "Original"), linewidth = 0.7) +
  geom_line(aes(y = ipca_sazonal, color = "Ajustado"), linewidth = 0.7) +
  scale_color_manual(values = c("Original" = "#A23B72", "Ajustado" = "#F18F01")) +
  labs(title = "IPCA - Série Original vs Ajustada Sazonalmente",
       subtitle = "Comparação trimestral",
       x = "Data", y = "Variação Percentual (%)", color = "Série") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "bottom") +
  annotate("text",
           x = max(ipca_geral$data, na.rm = TRUE),
           y = min(ipca_geral$ipca_mensal, na.rm = TRUE),
           label = "Fonte: IBGE\nAutor: Jonatas A. Liberato",
           hjust = 1, vjust = 0, size = 3, color = "gray50")

print(p2)

# 3. Índices de Commodities

series_necessarias <- c("indice_commodities_br", "commod_agropecuaria",
                        "commod_energia", "commod_metais", "meta_inflacao")
series_faltantes <- setdiff(series_necessarias, names(dados_bacen))

if (length(series_faltantes) == 0) {
  indice_commod <- dados_bacen[series_necessarias] |>
    purrr::reduce(dplyr::full_join, by = "data") |>
    tidyr::fill(meta_inflacao, .direction = "down") |>
    dplyr::filter(data >= lubridate::ymd("1998-12-01")) |>
    dplyr::mutate(
      dplyr::across(
        .cols = c("indice_commodities_br", "commod_agropecuaria",
                  "commod_energia", "commod_metais"),
        .fns = ~((.x / dplyr::lag(x = .x, n = 1)) - 1) * 100
      )
    ) |>
    tidyr::drop_na(c("indice_commodities_br", "commod_agropecuaria",
                     "commod_energia", "commod_metais")) |>
    dplyr::mutate(
      dplyr::across(
        .cols = c("indice_commodities_br", "commod_agropecuaria",
                  "commod_energia", "commod_metais"),
        .fns = ~((
          RcppRoll::roll_prodr(x = 1 + (.x / 100), n = 3) - 1
        ) * 100) - meta_inflacao
      )
    ) |>
    dplyr::filter(lubridate::month(data) %in% c(3, 6, 9, 12)) |>
    dplyr::select(-"meta_inflacao") |>
    dplyr::mutate(data = data - months(2))
} else {
  cat("Séries faltantes para commodities:", paste(series_faltantes, collapse = ", "), "\n")
  indice_commod <- tibble::tibble(data = as.Date(character()))
}

# Plot
if (nrow(indice_commod) > 0) {
  p_com <- indice_commod |>
    tidyr::pivot_longer(-data, names_to = 'indice', values_to = 'retorno') |>
    ggplot(aes(x = data, y = retorno, color = indice)) +
    geom_line(linewidth = 0.8) +
    labs(title = 'Retornos Trimestrais dos Índices de Commodities',
         subtitle = 'Valores ajustados pela meta de inflação',
         x = 'Data', y = 'Retorno Trimestral (%)', color = 'Índice') +
    theme_minimal() +
    theme(plot.title = element_text(face = 'bold')) +
    annotate('text',
             x = max(indice_commod$data, na.rm = TRUE),
             y = min(indice_commod[,-1], na.rm = TRUE),
             label = 'Fonte: Banco Central do Brasil\nAutor: Jonatas A. Liberato',
             hjust = 1, vjust = 0, size = 3, color = 'gray50')
  print(p_com)
}

# 4. Taxa de Câmbio

if (all(c("taxa_cambio", "meta_inflacao") %in% names(dados_bacen))) {
  variacao_cambio <- dados_bacen[c("taxa_cambio", "meta_inflacao")] |>
    purrr::reduce(dplyr::full_join, by = "data") |>
    tidyr::fill(meta_inflacao, .direction = "down") |>
    dplyr::filter(data >= lubridate::ymd("1998-12-01")) |>
    dplyr::mutate(variacao_cambio = ((taxa_cambio / dplyr::lag(x = taxa_cambio, n = 1)) - 1) * 100) |>
    tidyr::drop_na("variacao_cambio") |>
    dplyr::mutate(desvio_cambio = ((
      RcppRoll::roll_prodr(x = 1 + (variacao_cambio / 100), n = 3) - 1
    ) * 100) - (meta_inflacao - 2)
    ) |>
    dplyr::filter(lubridate::month(data) %in% c(3, 6, 9, 12)) |>
    dplyr::select(-"meta_inflacao") |>
    dplyr::mutate(data = data - months(2))

  # Visualização da variação cambial
  p3 <- ggplot(variacao_cambio, aes(x = data, y = desvio_cambio)) +
    geom_line(color = "#C73E1D", linewidth = 0.8) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    labs(title = "Desvio da Variação Cambial em Relação à Meta de Inflação",
         subtitle = "Variação trimestral ajustada",
         x = "Data", y = "Desvio Cambial (%)") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold")) +
    annotate("text",
             x = max(variacao_cambio$data, na.rm = TRUE),
             y = min(variacao_cambio$desvio_cambio, na.rm = TRUE),
             label = "Fonte: Banco Central do Brasil\nAutor: Jonatas A. Liberato",
             hjust = 1, vjust = 0, size = 3, color = "gray50")

  print(p3)

} else {
  cat("Séries necessárias para câmbio não disponíveis\n")
  variacao_cambio <- tibble::tibble(data = as.Date(character()))
}

# 5. Variáveis Climáticas

indices_climaticos <- dados_oni |>
  dplyr::mutate(
    data = seq(
      from = lubridate::make_date(year = min(YR)),
      by = "1 month",
      length.out = nrow(dados_oni)
    ),
  ) |>
  dplyr::group_by(data = tsibble::yearquarter(data)) |>
  dplyr::summarise(oni_medio = mean(ANOM), .groups = "drop") |>
  dplyr::mutate(
    data = lubridate::as_date(data),
    el_nino = dplyr::if_else(oni_medio >= 0.5, 1, 0),
    la_nina = dplyr::if_else(oni_medio <= -0.5, 1, 0)
  ) |>
  dplyr::filter(data >= lubridate::ymd("1999-01-01"))

# Visualização dos eventos El Niño/La Niña
p4 <- ggplot(indices_climaticos, aes(x = data, y = oni_medio)) +
  geom_line(color = "#3F88C5", linewidth = 0.7) +
  geom_ribbon(aes(ymin = pmin(oni_medio, 0.5), ymax = 0.5),
              fill = "#F18F01", alpha = 0.3) +
  geom_ribbon(aes(ymin = -0.5, ymax = pmax(oni_medio, -0.5)),
              fill = "#2E86AB", alpha = 0.3) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "#F18F01") +
  geom_hline(yintercept = -0.5, linetype = "dashed", color = "#2E86AB") +
  annotate("text", x = mean(indices_climaticos$data), y = 1,
           label = "El Niño", color = "#F18F01") +
  annotate("text", x = mean(indices_climaticos$data), y = -1,
           label = "La Niña", color = "#2E86AB") +
  labs(title = "Índice Niño Oceânico (ONI) - Eventos Climáticos Extremos",
       subtitle = "Anomalias de temperatura trimestrais",
       x = "Data", y = "Anomalia de Temperatura (°C)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold")) +
  annotate("text",
           x = max(indices_climaticos$data, na.rm = TRUE),
           y = min(indices_climaticos$oni_medio, na.rm = TRUE),
           label = "Fonte: NOAA/CPC\nAutor: Jonatas A. Liberato",
           hjust = 1, vjust = 0, size = 3, color = "gray50")

print(p4)

if (nrow(indices_climaticos) > 0) {
  print(p4)
  # Ou
  ggsave('eventos_climaticos.png', plot = p4, width = 8, height = 5)
}


# 6. Hiato do Produto (GDP Gap)

serie_pib <- dados_pib |>
  dplyr::mutate(
    data = lubridate::yq(`Trimestre (Código)`),
    pib_real = `Valor`,
    .keep = "none"
  ) |>
  dplyr::as_tibble()

# Projeção para completar a série
serie_pib_completa <- serie_pib |>
  dplyr::add_row(
    data = seq.Date(
      from = max(serie_pib$data) + months(3),
      by = "quarter",
      length.out = 20
    ),
    pib_real = forecast::auto.arima(serie_pib$pib_real) |>
      forecast::forecast(h = 20) |>
      purrr::chuck("mean") |>
      as.vector()
  ) |>
  dplyr::mutate(
    tendencia_pib = mFilter::hpfilter(x = pib_real, freq = 1600, type = "lambda") |>
      purrr::chuck("trend") |>
      as.vector(),
    hiato_produto = (pib_real / tendencia_pib - 1) * 100
  ) |>
  dplyr::select("data", "pib_real", "tendencia_pib", "hiato_produto") |>
  dplyr::filter(
    data <= max(lubridate::yq(dados_pib$`Trimestre (Código)`))
  )

# Visualização do hiato do produto
p5 <- ggplot(serie_pib_completa, aes(x = data)) +
  geom_line(aes(y = pib_real, color = "PIB Real"), linewidth = 0.8) +
  geom_line(aes(y = tendencia_pib, color = "Tendência"), linewidth = 0.8, linetype = "dashed") +
  geom_ribbon(aes(ymin = pmin(pib_real, tendencia_pib),
                  ymax = pmax(pib_real, tendencia_pib)),
              fill = "gray", alpha = 0.3) +
  scale_color_manual(values = c("PIB Real" = "#A23B72", "Tendência" = "#3F88C5")) +
  labs(title = "Produto Interno Bruto e Tendência de Longo Prazo",
       subtitle = "Cálculo do hiato do produto",
       x = "Data", y = "PIB (Milhões de R$)", color = "Série") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "bottom") +
  annotate("text",
           x = max(serie_pib_completa$data, na.rm = TRUE),
           y = min(serie_pib_completa$pib_real, na.rm = TRUE),
           label = "Fonte: IBGE\nAutor: Jonatas A. Liberato",
           hjust = 1, vjust = 0, size = 3, color = "gray50")

print(p5)

# 7. Expectativas de Mercado

# Expectativas de inflação
expectativas_inflacao_trim <- expectativas_inflacao |>
  dplyr::filter(baseCalculo == 0, Suavizada == "S") |>
  dplyr::group_by(data = tsibble::yearquarter(Data)) |>
  dplyr::filter(Data == max(Data)) |>
  dplyr::ungroup() |>
  dplyr::select("data", "expectativa_ipca" = "Mediana") |>
  dplyr::mutate(data = lubridate::as_date(data))

# VERSÃO SIMPLIFICADA para expectativas de Selic
expectativas_selic_processadas <- expectativas_selic |>
  dplyr::select("data_expectativa" = "Data", "Mediana") |>
  dplyr::mutate(
    data_trimestre = tsibble::yearquarter(data_expectativa)
  ) |>
  dplyr::group_by(data_trimestre) |>
  dplyr::filter(data_expectativa == max(data_expectativa)) |>
  dplyr::ungroup() |>
  dplyr::select("data" = "data_trimestre", "expectativa_selic" = "Mediana") |>
  dplyr::mutate(data = lubridate::as_date(data))

cat("Expectativas processadas:\n")
print(head(expectativas_selic_processadas))

if (nrow(expectativas_inflacao_trim) > 0 && nrow(expectativas_selic_processadas) > 0) {
  library(tidyr)
  # Junta as bases para visualizar lado a lado
  expectativas_plot <-
    dplyr::full_join(expectativas_inflacao_trim, expectativas_selic_processadas, by = "data") |>
    tidyr::pivot_longer(cols = c("expectativa_ipca","expectativa_selic"),
                        names_to = "tipo", values_to = "valor")

  ggplot(expectativas_plot, aes(x = data, y = valor, color = tipo)) +
    geom_line(linewidth = 0.7) +
    labs(title = "Expectativas de Mercado: Inflação e Selic",
         subtitle = "Valor trimestral consolidado",
         x = "Data", y = "Percentual (%)", color = "Indicador") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold"))
}


# 8. Hiato de Juros
hiato_juros_real <- expectativas_selic_processadas |>
  dplyr::full_join(y = expectativas_inflacao_trim, by = "data") |>
  dplyr::arrange(data) |>
  dplyr::mutate(hiato_juros = expectativa_selic - expectativa_ipca) |>
  dplyr::select("data", "hiato_juros")

# Visualização do hiato de juros
p6 <- ggplot(hiato_juros_real, aes(x = data, y = hiato_juros)) +
  geom_line(color = "#2E86AB", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  labs(title = "Hiato de Juros Real",
       subtitle = "Diferença entre expectativas de Selic e inflação",
       x = "Data", y = "Hiato de Juros (%)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold")) +
  annotate("text",
           x = max(hiato_juros_real$data, na.rm = TRUE),
           y = min(hiato_juros_real$hiato_juros, na.rm = TRUE),
           label = "Fonte: Banco Central do Brasil\nAutor: Jonatas A. Liberato",
           hjust = 1, vjust = 0, size = 3, color = "gray50")

print(p6)

# =============================================================================
# INTEGRAÇÃO FINAL DOS DADOS
# =============================================================================

# Lista de todos os dataframes para integração
dataframes_integracao <- list(
  expectativas_inflacao_trim,
  ipca_livres_ajustado,
  ipca_geral,
  indice_commod,
  variacao_cambio,
  indices_climaticos,
  serie_pib_completa,
  expectativas_selic_processadas,
  hiato_juros_real
)

# Remover dataframes vazios
dataframes_validos <- dataframes_integracao |>
  purrr::keep(~nrow(.) > 0)

# Integração final
base_final <- purrr::reduce(
  .x = dataframes_validos,
  .f = dplyr::full_join,
  by = "data"
) |>
  dplyr::arrange(data)

cat("Base final criada com", nrow(base_final), "observações e",
    ncol(base_final), "variáveis.\n")

# =============================================================================
# ANÁLISE EXPLORATÓRIA
# =============================================================================

# Resumo estatístico
cat("\n=== RESUMO ESTATÍSTICO DA BASE FINAL ===\n")
print(summary(base_final))

# Verificação de dados missing
dados_faltantes <- sapply(base_final, function(x) sum(is.na(x)))
cat("\n=== DADOS FALTANTES POR VARIÁVEL ===\n")
print(dados_faltantes[dados_faltantes > 0])

# CORREÇÃO: Visualização da correlação entre variáveis principais
variaveis_numericas <- base_final |>
  dplyr::select(where(is.numeric))

# Selecionar apenas as primeiras 8 variáveis numéricas (se houver mais que 8)
if(ncol(variaveis_numericas) > 0) {
  n_var <- min(8, ncol(variaveis_numericas))
  variaveis_selecionadas <- variaveis_numericas[, 1:n_var, drop = FALSE]

  if(ncol(variaveis_selecionadas) > 1) {
    correlacoes <- cor(variaveis_selecionadas, use = "complete.obs")

    # Transformar matriz de correlação para formato longo
    cor_long <- as.data.frame(as.table(correlacoes))
    names(cor_long) <- c("Variavel1", "Variavel2", "Correlacao")

    p7 <- ggplot(cor_long, aes(Variavel1, Variavel2, fill = Correlacao)) +
      geom_tile() +
      scale_fill_gradient2(low = "#A23B72", high = "#2E86AB", mid = "white",
                           midpoint = 0, limits = c(-1, 1)) +
      geom_text(aes(label = round(Correlacao, 2)), color = "black", size = 3) +
      labs(title = "Matriz de Correlação entre Variáveis Macroeconômicas",
           x = "", y = "") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            plot.title = element_text(face = "bold")) +
      annotate("text",
               x = Inf, y = -Inf,
               label = "Fonte: Dados públicos brasileiros\nAutor: Jonatas A. Liberato",
               hjust = 1, vjust = 0, size = 2.5, color = "gray50")

    print(p7)
  } else {
    cat("Número insuficiente de variáveis para matriz de correlação\n")
  }
} else {
  cat("Nenhuma variável numérica disponível para análise de correlação\n")
}

# =============================================================================
# MODELAGEM ECONOMÉTRICA
# =============================================================================


# 1. ANÁLISE DE COINTEGRAÇÃO - TESTE DE JOHANSEN

# Preparar dados para análise de cointegração
dados_cointegracao <- base_final |>
  dplyr::select(data, ipca_sazonal, hiato_produto, hiato_juros) |>
  tidyr::drop_na() |>
  dplyr::filter(data >= as.Date("2005-01-01"))

if(nrow(dados_cointegracao) > 10) {
  # Criar série temporal
  ts_coint <- ts(dados_cointegracao[, c("ipca_sazonal", "hiato_produto", "hiato_juros")],
                 start = c(2005, 1), frequency = 4)

  # Teste de Johansen para cointegração
  tryCatch({
    johansen_test <- urca::ca.jo(ts_coint, type = "trace", ecdet = "const", K = 2)
    cat("Resultados do Teste de Johansen (Cointegração):\n")
    print(summary(johansen_test))

    # Verificar se há cointegração
    if(any(johansen_test@teststat > johansen_test@cval[,2])) {
      cat("✓ Evidência de relação de equilíbrio de longo prazo entre as variáveis\n")
    } else {
      cat("✗ Não há evidência forte de cointegração\n")
    }
  }, error = function(e) {
    cat("Erro no teste de cointegração:", e$message, "\n")
  })
}

if (nrow(dados_cointegracao) > 10) {
  library(tidyr)
  dados_long <- tidyr::pivot_longer(
    dados_cointegracao,
    cols = c("ipca_sazonal", "hiato_produto", "hiato_juros"),
    names_to = "variavel", values_to = "valor")

  p_coint <- ggplot(dados_long, aes(x = data, y = valor, color = variavel)) +
    geom_line(linewidth=0.8) +
    labs(title = "Séries para Cointegração: IPCA, Hiato e Juros",
         x = "Data", y = "Valor (%)", color = "Variável") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold"))
  print(p_coint)
}


# 2. MODELO VECTOR AUTOREGRESSIVE (VAR)

dados_var <- base_final |>
  dplyr::select(data, ipca_sazonal, hiato_produto, desvio_cambio) |>
  tidyr::drop_na() |>
  dplyr::filter(data >= as.Date("2010-01-01"))

if(nrow(dados_var) > 20) {
  ts_var <- ts(dados_var[, c("ipca_sazonal", "hiato_produto", "desvio_cambio")],
               start = c(2010, 1), frequency = 4)

  # Determinar lag ótimo
  lag_selecionado <- vars::VARselect(ts_var, lag.max = 8)$selection["AIC(n)"]
  cat("Número de lags selecionado pelo AIC:", lag_selecionado, "\n")

  # Estimar VAR
  var_model <- vars::VAR(ts_var, p = lag_selecionado)

  cat("Resumo do Modelo VAR:\n")
  print(summary(var_model))

  # Função de Impulso-Resposta
  cat("Gerando análise de impulso-resposta...\n")
  irf_analysis <- vars::irf(var_model, n.ahead = 8, ortho = TRUE)

  # Plotar funções de impulso-resposta
  plot(irf_analysis, main = "Funções de Impulso-Resposta - Modelo VAR")
}

# 3. ANÁLISE DE COMPONENTES PRINCIPAIS (PCA)

dados_pca <- base_final |>
  dplyr::select(where(is.numeric)) |>
  tidyr::drop_na()

if(nrow(dados_pca) > 5) {
  pca_result <- prcomp(dados_pca, scale. = TRUE, center = TRUE)

  cat("Variância explicada pelos componentes:\n")
  var_explicada <- summary(pca_result)$importance[2, ]
  print(round(var_explicada[1:5], 4))

  # Plotar variância explicada
  pca_plot_data <- data.frame(
    Componente = 1:length(pca_result$sdev),
    Variancia = pca_result$sdev^2 / sum(pca_result$sdev^2)
  ) |>
    dplyr::filter(Componente <= 10)

  p8 <- ggplot(pca_plot_data, aes(x = factor(Componente), y = Variancia)) +
    geom_col(fill = "#2E86AB", alpha = 0.8) +
    geom_line(aes(group = 1), color = "#A23B72", linewidth = 1) +
    geom_point(color = "#A23B72", size = 2) +
    labs(title = "Análise de Componentes Principais (PCA)",
         subtitle = "Variância explicada por componente",
         x = "Componente Principal", y = "Proporção da Variância Explicada") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold")) +
    scale_y_continuous(labels = scales::percent) +
    annotate("text",
             x = Inf, y = Inf,
             label = "Fonte: Análise própria\nAutor: Jonatas A. Liberato",
             hjust = 1, vjust = 1, size = 3, color = "gray50")

  print(p8)

  cat("✓ PCA completo -", round(sum(var_explicada[1:3]) * 100, 1),
      "% da variância explicada pelos 3 primeiros componentes\n")
}

# 4. ANÁLISE DE QUEBRAS ESTRUTURAIS

if(exists("ts_var")) {
  # Teste de Chow para quebra estrutural (exemplo: crise de 2015-2016)
  breakpoint_date <- as.Date("2015-01-01")

  dados_antes <- dados_var |> dplyr::filter(data < breakpoint_date)
  dados_depois <- dados_var |> dplyr::filter(data >= breakpoint_date)

  if(nrow(dados_antes) > 10 & nrow(dados_depois) > 10) {
    cat("Teste de diferença de médias (antes/depois de 2015):\n")

    for(var in c("ipca_sazonal", "hiato_produto")) {
      teste_t <- t.test(dados_antes[[var]], dados_depois[[var]])
      cat("Variável", var, "- p-valor:", round(teste_t$p.value, 4), "\n")
      if(teste_t$p.value < 0.05) {
        cat("  ✓ Diferença estatisticamente significativa (quebra estrutural)\n")
      }
    }
  }
}

# 5. MODELOS DE PREVISÃO ALTERNATIVOS

if(exists("ts_var")) {
  tryCatch({
    # Modelo ARIMA multivariado
    cat("Ajustando modelo ARIMA multivariado...\n")

    # Previsão com VAR
    var_forecast <- predict(var_model, n.ahead = 8)

    cat("Previsões VAR para os próximos 8 períodos:\n")
    print(var_forecast$fcst$ipca_sazonal)

    # Modelo de espaço de estado básico
    cat("\nAjustando modelo de espaço de estado...\n")
    ss_model <- StructTS(ts_var[, "ipca_sazonal"], type = "BSM")
    ss_forecast <- predict(ss_model, n.ahead = 8)

    cat("Previsões do modelo de espaço de estado para IPCA:\n")
    print(ss_forecast$pred)

    # Comparação de modelos
    cat("\nComparação de modelos de previsão:\n")
    cat("• VAR: Captura interdependências entre variáveis\n")
    cat("• Espaço de Estado: Modela componentes de tendência e sazonalidade\n")
    cat("• ARIMA: Bom para padrões temporais univariados\n")

  }, error = function(e) {
    cat("Erro na modelagem alternativa:", e$message, "\n")
  })
}

# 6. ANÁLISE DE VOLATILIDADE (GARCH)

if(exists("ts_var")) {
  tryCatch({
    # Testar estacionariedade com suppressWarnings para evitar avisos
    adf_test <- suppressWarnings(tseries::adf.test(na.omit(ts_var[, "ipca_sazonal"])))
    cat("Teste ADF para IPCA - p-valor:", round(adf_test$p.value, 4), "\n")

    if(adf_test$p.value > 0.05) {
      cat("  Série não estacionária - aplicando diferenciação\n")
      ipca_diff <- diff(ts_var[, "ipca_sazonal"])
    } else {
      ipca_diff <- ts_var[, "ipca_sazonal"]
    }

    # Testar efeitos ARCH (volatilidade clusters) - versão alternativa
    tryCatch({
      if(require(FinTS, quietly = TRUE)) {
        arch_test <- FinTS::ArchTest(na.omit(ipca_diff), lags = 4)
        cat("Teste ARCH para heterocedasticidade - p-valor:", round(arch_test$p.value, 4), "\n")

        if(arch_test$p.value < 0.05) {
          cat("  ✓ Evidência de clusters de volatilidade (efeito ARCH)\n")
        }
      } else {
        # Implementação manual simples do teste ARCH
        cat("Pacote FinTS não disponível - usando teste ARCH manual simplificado\n")
        x <- na.omit(ipca_diff)
        n <- length(x)
        x_sq <- x^2

        # Correlação dos quadrados com defasagens
        acf_sq <- acf(x_sq, plot = FALSE, lag.max = 4)
        significant_lags <- sum(acf_sq$acf[-1] > 2/sqrt(n))

        if(significant_lags > 0) {
          cat("  ✓ Evidência de clusters de volatilidade (", significant_lags, " lags significativos)\n", sep = "")
        } else {
          cat("  ✗ Sem evidência forte de clusters de volatilidade\n")
        }
      }
    }, error = function(e) {
      cat("Erro no teste ARCH:", e$message, "\n")
    })

  }, error = function(e) {
    cat("Erro na análise de volatilidade:", e$message, "\n")
  })
}

# =============================================================================
# RELATÓRIO FINAL DE ANÁLISES
# =============================================================================

# Estatísticas descritivas
cat("\nESTATÍSTICAS DESCRITIVAS PRINCIPAIS:\n")
cat("Período analisado:", as.character(min(base_final$data, na.rm = TRUE)),
    "a", as.character(max(base_final$data, na.rm = TRUE)), "\n")
cat("Total de observações:", nrow(base_final), "\n")
cat("Total de variáveis:", ncol(base_final), "\n")

# Principais variáveis e suas estatísticas
variaveis_principais <- c("ipca_sazonal", "hiato_produto", "hiato_juros", "desvio_cambio")
for(var in variaveis_principais) {
  if(var %in% names(base_final)) {
    valores <- base_final[[var]]
    if(length(valores[!is.na(valores)]) > 0) {
      cat(sprintf("\n%s: Média = %.2f, Desvio = %.2f, Min = %.2f, Max = %.2f",
                  var, mean(valores, na.rm = TRUE), sd(valores, na.rm = TRUE),
                  min(valores, na.rm = TRUE), max(valores, na.rm = TRUE)))
    }
  }
}


# =============================================================================
# FIM
# =============================================================================
