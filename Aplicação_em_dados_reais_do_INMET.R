  # Primeiramente, vamos realizar a extração do banco de dados utilizando a técnica de Web Scraping
# Web Scraping
  # Baixando de maneira automatizada os arquivos zip
library(httr)
anos <- 2001:2025
for (ano in anos) {
  url <- paste0("https://portal.inmet.gov.br/uploads/dadoshistoricos/", ano, ".zip")
  destino <- paste0("INMET_", ano, ".zip")   # salva direto no getwd()
  
  cat("Baixando:", ano, "... ")
  
  resultado <- tryCatch({
    GET(
      url,
      add_headers(`User-Agent` = "Mozilla/5.0"),
      write_disk(destino, overwrite = TRUE),
      timeout(120)
    )
  }, error = function(e) {
    cat("ERRO:", conditionMessage(e), "\n")
    return(NULL)
  })
  
  if (!is.null(resultado) && status_code(resultado) == 200) {
    cat("OK! (", file.size(destino) / 1024^2, "MB )\n")
  } else if (!is.null(resultado)) {
    cat("FALHOU! Código HTTP:", status_code(resultado), "\n")
  }
}

  # Extraindo os arquivos zip
zips <- list.files(".", pattern = "\\.zip$", full.names = TRUE)

for (zip in zips) {
  ano <- sub(".*_(\\d{4})\\.zip$", "\\1", zip)
  
  if (!dir.exists(ano)) dir.create(ano)
  
  cat("Extraindo:", ano, "... ")
  
  tryCatch({
    unzip(zip, exdir = ano)
    cat("OK!\n")
  }, error = function(e) {
    cat("ERRO:", conditionMessage(e), "\n")
  })
}

library(dplyr)
library(readxl)
# 1. Encontra e copia os CSVs da estação meteorológica "Brasília" para o getwd()
anos <- 2001:2025

for (ano in anos) {
  arquivos <- list.files(
    path       = as.character(ano),
    pattern    = "A001.*BRASILIA.*\\.CSV$",
    full.names = TRUE,
    ignore.case = TRUE,
    recursive  = TRUE          # << busca em todas as subpastas
  )
  
  if (length(arquivos) > 0) {
    file.copy(from = arquivos, to = ".", overwrite = TRUE)
    cat("Copiado:", basename(arquivos), "\n")
  } else {
    cat("Aviso: nenhum arquivo encontrado para", ano, "\n")
  }
}

# 2. Importação de dados do INMET — múltiplos anos (2001–2018) - Estação: BRASÍLIA (A001)
library(readr)
library(dplyr)
library(lubridate)

# Parâmetros
anos       <- 2001:2018
pasta      <- "."          # mesma pasta do script; ajuste se necessário

nomes_curtos <- c(
  "data", "hora_utc",
  "precip_mm",
  "pressao_hPa", "pressao_max_hPa", "pressao_min_hPa",
  "radiacao_kJm2",
  "temp_C", "orvalho_C",
  "temp_max_C", "temp_min_C",
  "orvalho_max_C", "orvalho_min_C",
  "umid_max_pct", "umid_min_pct", "umid_pct",
  "vento_dir_gr", "vento_rajada_ms", "vento_vel_ms"
)

# Função de leitura

ler_inmet <- function(ano, pasta) {
  
  arquivo <- file.path(
    pasta,
    sprintf("INMET_CO_DF_A001_BRASILIA_01-01-%d_A_31-12-%d.CSV", ano, ano)
  )
  
  if (!file.exists(arquivo)) {
    warning("Arquivo não encontrado, pulando: ", arquivo)
    return(NULL)
  }
  
  read_delim(
    arquivo,
    delim          = ";",
    skip           = 8,
    locale         = locale(decimal_mark = ",", encoding = "latin1"),
    na             = c("", " ", "-9999"),
    name_repair    = "unique",
    show_col_types = FALSE
  ) |>
    select(where(~ !all(is.na(.)))) |>
    setNames(nomes_curtos) |>
    mutate(
      hora_utc = as.character(hora_utc),   # <-- converte antes de usar
      ano      = ano,
      datetime = parse_date_time(
        paste(as.character(data), hora_utc), # as.character() já não é mais necessário aqui
        orders = c("Ymd HMS", "Ymd HM"),
        tz     = "America/Sao_Paulo",
        quiet  = TRUE
      )
    )
}

# Laço for: lê e acumula cada ano

lista_anos <- vector("list", length(anos))   # lista pré-alocada (mais eficiente)

for (i in seq_along(anos)) {
  cat("Lendo", anos[i], "...\n")
  lista_anos[[i]] <- ler_inmet(anos[i], pasta)
}

# Combina todos os anos em um único data frame
df_INMET_2001_2018 <- bind_rows(lista_anos)


# 3. Importação de dados do INMET — múltiplos anos (2019–2025) - Estação: BRASÍLIA (A001)


library(readr)
library(dplyr)
library(lubridate)

# Parâmetros

anos       <- 2019:2025
pasta      <- "."          # mesma pasta do script; ajuste se necessário

nomes_curtos <- c(
  "data", "hora_utc",
  "precip_mm",
  "pressao_hPa", "pressao_max_hPa", "pressao_min_hPa",
  "radiacao_kJm2",
  "temp_C", "orvalho_C",
  "temp_max_C", "temp_min_C",
  "orvalho_max_C", "orvalho_min_C",
  "umid_max_pct", "umid_min_pct", "umid_pct",
  "vento_dir_gr", "vento_rajada_ms", "vento_vel_ms"
)

# Função de leitura

ler_inmet <- function(ano, pasta) {
  
  arquivo <- file.path(
    pasta,
    sprintf("INMET_CO_DF_A001_BRASILIA_01-01-%d_A_31-12-%d.CSV", ano, ano)
  )
  
  # Avisa e pula se o arquivo não existir
  if (!file.exists(arquivo)) {
    warning("Arquivo não encontrado, pulando: ", arquivo)
    return(NULL)
  }
  
  read_delim(
    arquivo,
    delim          = ";",
    skip           = 8,
    locale         = locale(decimal_mark = ",", encoding = "latin1"),
    na             = c("", " "),
    name_repair    = "unique",
    show_col_types = FALSE
  ) |>
    select(where(~ !all(is.na(.)))) |>      # remove coluna vazia do ";" final
    setNames(nomes_curtos) |>               # aplica nomes curtos
    mutate(
      ano      = ano,                       # coluna auxiliar com o ano
      datetime = ymd_hm(
        paste(data, sub(" UTC", "", hora_utc)),
        tz = "America/Sao_Paulo"
      )
    )
}

# Laço for: lê e acumula cada ano

lista_anos <- vector("list", length(anos))   # lista pré-alocada (mais eficiente)

for (i in seq_along(anos)) {
  cat("Lendo", anos[i], "...\n")
  lista_anos[[i]] <- ler_inmet(anos[i], pasta)
}

# Combina todos os anos em um único data frame
df_INMET_2019_2025 <- bind_rows(lista_anos)


# 4. Juntando os 2 dataframes (df_INMET_2001_2018 e df_INMET_2019_2025) em apenas um dataframe
df_INMET_completo <- bind_rows(df_INMET_2001_2018, df_INMET_2019_2025)

############################################################################################################################

# Agora que temos o nosso conjunto de dados, vamos fazer o cálculo do tempo médio de recorrência
# Tempo Médio de Recorrência - Umidade Relativa (umid_pct)
# Vamos fazer uma modelagem via Cadeia de Markov Homogênea

# ============================================================
# 1. Preparação: Horário -> Diário
# ============================================================
# Os dados estão organizados de modo que cada linha corresponde a uma hora do dia,
# todavia para Cadeias de Markov precisamos de uma única observação por dia,
# logo vamos "encolher" os dados para que cada linha corresponda a um dia.
dados_diarios <- df_INMET_completo |>
  mutate(data = as.Date(datetime)) |>
  group_by(data) |>
  summarise(
    ur_media = mean(umid_pct, na.rm = TRUE),
    .groups  = "drop"
  ) |>
  filter(!is.na(ur_media)) |>
  arrange(data)

# ============================================================
# 2. EVT — Teoria de Valores Extremos
# Objetivo: justificar os limiares dos estados extremos
# (Muito Seca < 30% e Muito Úmida > 85%) via distribuição GEV
# ============================================================
if (!require(extRemes)) install.packages("extRemes")
library(extRemes)
library(knitr)

# ── 2.1 Extrai blocos anuais (mínimo e máximo de umidade) ────
blocos_anuais <- dados_diarios |>
  mutate(ano = lubridate::year(data)) |>
  group_by(ano) |>
  summarise(
    ur_min = min(ur_media, na.rm = TRUE),
    ur_max = max(ur_media, na.rm = TRUE),
    .groups = "drop"
  )

cat("=== Blocos Anuais (mínimo e máximo de umidade) ===\n")
print(blocos_anuais)

# ── 2.2 Ajuste GEV — Mínimos (justifica limiar inferior: 30%) ──
# Usamos L-momentos no lugar de MLE pois com apenas 25 blocos anuais
# o MLE pode ter dificuldade em calcular a matriz de covariância.
# L-momentos é o método preferido para amostras pequenas (n < 50).
fit_gev_min <- fevd(
  x      = -blocos_anuais$ur_min,
  type   = "GEV",
  method = "Lmoments"       # << alterado de "MLE" para "Lmoments"
)

cat("\n=== Parâmetros GEV — Mínimos de Umidade ===\n")
print(summary(fit_gev_min))

plot(fit_gev_min)           # agora funciona sem erro

# ── 2.3 Ajuste GEV — Máximos (justifica limiar superior: 85%) ──
fit_gev_max <- fevd(
  x      = blocos_anuais$ur_max,
  type   = "GEV",
  method = "Lmoments"       # << alterado aqui também
)

cat("\n=== Parâmetros GEV — Máximos de Umidade ===\n")
print(summary(fit_gev_max))

plot(fit_gev_max)

# ── 2.4 Gráfico dos períodos de retorno (mínimos) ────────────
# Extrai os parâmetros corretamente para Lmoments
loc_min   <- fit_gev_min$results["location"]
scale_min <- fit_gev_min$results["scale"]
shape_min <- fit_gev_min$results["shape"]

ur_seq_min <- seq(5, 45, length.out = 300)
prob_min   <- pevd(
  -ur_seq_min,
  loc        = loc_min,
  scale      = scale_min,
  shape      = shape_min,
  type       = "GEV",
  lower.tail = FALSE
)

tibble(umidade = ur_seq_min, periodo = 1 / prob_min) |>
  filter(periodo <= 100) |>
  ggplot(aes(x = periodo, y = umidade)) +
  geom_line(color = "#d73027", linewidth = 1.2) +
  geom_hline(yintercept = 30, linetype = "dashed",
             color = "gray40", linewidth = 0.8) +
  annotate("text", x = 8, y = 31.8,
           label = "Limiar crítico (30%)", size = 3.5, color = "gray30") +
  scale_x_log10(breaks = c(2, 5, 10, 25, 50, 100)) +
  labs(
    title    = "Período de Retorno — Mínimo de Umidade Relativa",
    subtitle = "Distribuição GEV | Brasília (A001) 2001–2025",
    x        = "Período de Retorno (anos, escala log)",
    y        = "Umidade Mínima Anual (%)"
  ) +
  theme_minimal(base_size = 12)

# ── 2.5 Gráfico dos períodos de retorno (máximos) ────────────
# Extrai os parâmetros corretamente para Lmoments
loc_max   <- fit_gev_max$results["location"]
scale_max <- fit_gev_max$results["scale"]
shape_max <- fit_gev_max$results["shape"]

ur_seq_max <- seq(75, 100, length.out = 300)
prob_max   <- pevd(
  ur_seq_max,
  loc        = loc_max,
  scale      = scale_max,
  shape      = shape_max,
  type       = "GEV",
  lower.tail = FALSE
)

tibble(umidade = ur_seq_max, periodo = 1 / prob_max) |>
  filter(periodo <= 100) |>
  ggplot(aes(x = periodo, y = umidade)) +
  geom_line(color = "#4575b4", linewidth = 1.2) +
  geom_hline(yintercept = 85, linetype = "dashed",
             color = "gray40", linewidth = 0.8) +
  annotate("text", x = 8, y = 83.5,
           label = "Limiar crítico (85%)", size = 3.5, color = "gray30") +
  scale_x_log10(breaks = c(2, 5, 10, 25, 50, 100)) +
  labs(
    title    = "Período de Retorno — Máximo de Umidade Relativa",
    subtitle = "Distribuição GEV | Brasília (A001) 2001–2025",
    x        = "Período de Retorno (anos, escala log)",
    y        = "Umidade Máxima Anual (%)"
  ) +
  theme_minimal(base_size = 12)



# ============================================================
# 3. Definição dos estados
# ============================================================
# Os limiares extremos (30% e 85%) são validados pelos níveis de
# retorno obtidos via GEV (seção 2). Os limiares intermediários
# seguem os critérios operacionais do INMET/MAPA para o DF.
#   < 30 %   → Muito Seca  (estado 0)  (estado de atenção à saúde)
#   30–50 %  → Seca        (estado 1)
#   50–70 %  → Moderada    (estado 2)
#   70–85 %  → Úmida       (estado 3)
#   > 85 %   → Muito Úmida (estado 4)
limites <- c(0, 30, 50, 70, 85, 100)
rotulos <- c(0, 1, 2, 3, 4)

dados_diarios <- dados_diarios |>
  mutate(
    estado = cut(ur_media,
                 breaks         = limites,
                 labels         = rotulos,
                 include.lowest = TRUE,
                 right          = FALSE)
  )

# ============================================================
# 4. Análise Exploratória
# ============================================================

# Frequência dos estados
dados_diarios |>
  count(estado) |>
  mutate(prop = scales::percent(n / sum(n), accuracy = 0.1))

# Umidade diária ao longo de 2001-2025
ggplot(dados_diarios, aes(x = data, y = ur_media, color = factor(estado))) +
  geom_line(linewidth = 0.3, alpha = 0.8) +
  scale_color_manual(
    values = c("0" = "#d73027",
               "1" = "#fc8d59",
               "2" = "#fee090",
               "3" = "#91bfdb",
               "4" = "#4575b4"),
    labels = c("0 – Muito Seca",
               "1 – Seca",
               "2 – Moderada",
               "3 – Úmida",
               "4 – Muito Úmida")
  ) +
  labs(
    title    = "Umidade Relativa Diária — Brasília (2001–2025)",
    subtitle = "Fonte: INMET | Estação A001",
    x        = NULL,
    y        = "Umidade Relativa Média (%)",
    color    = "Estado"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

# ============================================================
# 5. Construção da Cadeia de Markov
# ============================================================
if (!require(markovchain)) install.packages("markovchain")
library(markovchain)

seq_estados <- as.character(dados_diarios$estado)

fit_mc <- markovchainFit(
  data   = seq_estados,
  method = "mle",
  name   = "Umidade DF"
)

mc <- fit_mc$estimate

# --- 5.1 Matriz de transição ---
cat("\n=== Matriz de Transição P ===\n")
mc@transitionMatrix |>
  round(3) |>
  kable(caption = "Probabilidades de transição entre estados de umidade")

# --- 5.2 Heatmap da matriz de transição ---
library(tidyr)
library(tibble)

mc@transitionMatrix |>
  as.data.frame() |>
  rownames_to_column("De") |>
  pivot_longer(-De, names_to = "Para", values_to = "Prob") |>
  mutate(
    De   = factor(De,   levels = rotulos),
    Para = factor(Para, levels = rotulos)
  ) |>
  ggplot(aes(x = Para, y = De, fill = Prob)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = round(Prob, 2)), size = 3.5, fontface = "bold") +
  scale_fill_gradient(low = "white", high = "#2166AC", limits = c(0, 1)) +
  labs(
    title    = "Matriz de Transição — Cadeia de Markov",
    subtitle = "Umidade Relativa | Brasília 2001–2025",
    x        = "Para (estado seguinte)",
    y        = "De (estado atual)",
    fill     = "P(i→j)"
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

# ============================================================
# 6. Distribuição Estacionária e Tempo Médio de Recorrência (TMR)
# ============================================================

# π tal que πP = π  (resolvida internamente pelo pacote)
pi_estac <- steadyStates(mc)

# Tempo Médio de Recorrência:  TMR(i) = 1 / π(i)
tmr_dias <- 1 / pi_estac

resultado <- tibble(
  Estado   = colnames(pi_estac),
  pi_estac = as.vector(pi_estac),
  tmr_dias = as.vector(tmr_dias)
) |>
  mutate(Estado = factor(Estado, levels = rotulos)) |>
  arrange(Estado)

cat("\n=== Resultados: TMR por Estado ===\n")
resultado |>
  kable(
    digits    = 3,
    col.names = c("Estado", "π (dist. estacionária)", "TMR (dias)"),
    caption   = "Tempo Médio de Recorrência — Umidade | Brasília 2001–2025"
  )

# ============================================================
# 7. Comparação: EVT vs Cadeia de Markov
# ============================================================
# O objetivo desta seção é comparar os dois métodos para os
# estados extremos (Muito Seca e Muito Úmida):
#
#   - Cadeia de Markov → dá o TMR em DIAS
#     "A cada quantos dias, em média, voltamos ao estado X?"
#
#   - EVT (GEV) → dá o Período de Retorno em ANOS
#     "A cada quantos anos, em média, o mínimo/máximo anual
#      ultrapassa o limiar do estado extremo?"
#
# Se os dois métodos convergirem para valores compatíveis,
# isso valida a escolha dos limiares e a consistência da análise.
# ============================================================

# ── Passo 1: Extrair os parâmetros dos ajustes GEV ──────────
# Os parâmetros (location, scale, shape) foram estimados na
# seção 2 via L-momentos. Aqui apenas os recuperamos para uso.

loc_min   <- fit_gev_min$results["location"]  # parâmetro de locação (mínimos)
scale_min <- fit_gev_min$results["scale"]     # parâmetro de escala  (mínimos)
shape_min <- fit_gev_min$results["shape"]     # parâmetro de forma   (mínimos)

loc_max   <- fit_gev_max$results["location"]  # parâmetro de locação (máximos)
scale_max <- fit_gev_max$results["scale"]     # parâmetro de escala  (máximos)
shape_max <- fit_gev_max$results["shape"]     # parâmetro de forma   (máximos)

# ── Passo 2: Calcular as probabilidades via GEV ─────────────

# Probabilidade de, num dado ano, o MÍNIMO anual ficar abaixo de 30%
# Lembrando: negamos os mínimos na seção 2, então aqui negamos o limiar também
prob_abaixo_30 <- pevd(
  -30,                  # limiar negado (mesmo truque da seção 2)
  loc        = loc_min,
  scale      = scale_min,
  shape      = shape_min,
  type       = "GEV",
  lower.tail = FALSE    # P(X > -30) = P(mínimo original < 30)
)

cat("Probabilidade anual de mínimo abaixo de 30%:",
    round(prob_abaixo_30 * 100, 2), "%\n")

# Probabilidade de, num dado ano, o MÁXIMO anual ficar acima de 85%
prob_acima_85 <- pevd(
  85,                   # limiar na escala original (máximos não foram negados)
  loc        = loc_max,
  scale      = scale_max,
  shape      = shape_max,
  type       = "GEV",
  lower.tail = FALSE    # P(X > 85)
)

cat("Probabilidade anual de máximo acima de 85%:",
    round(prob_acima_85 * 100, 2), "%\n")

# ── Passo 3: Calcular o Período de Retorno via GEV ──────────
# Período de Retorno = 1 / probabilidade
# Ou seja: "a cada quantos anos esperamos que o evento ocorra?"

pr_gev_seca  <- 1 / prob_abaixo_30   # período de retorno para "Muito Seca"
pr_gev_umida <- 1 / prob_acima_85    # período de retorno para "Muito Úmida"

cat("Período de Retorno GEV — Muito Seca:  ", round(pr_gev_seca,  2), "anos\n")
cat("Período de Retorno GEV — Muito Úmida:", round(pr_gev_umida, 2), "anos\n")

# ── Passo 4: Recuperar o TMR da Cadeia de Markov ────────────
# O TMR foi calculado na seção 6 e está no dataframe "resultado".
# Aqui apenas o extraímos para os dois estados extremos.

tmr_seca  <- resultado$tmr_dias[resultado$Estado == "0"]  # estado Muito Seca
tmr_umida <- resultado$tmr_dias[resultado$Estado == "4"]  # estado Muito Úmida

cat("TMR Markov — Muito Seca: ", round(tmr_seca,  1), "dias /",
    round(tmr_seca / 365.25, 2), "anos\n")
cat("TMR Markov — Muito Úmida:", round(tmr_umida, 1), "dias /",
    round(tmr_umida / 365.25, 2), "anos\n")

# ── Passo 5: Montar a tabela comparativa ────────────────────

comparacao <- tibble(
  Estado                          = c("0 – Muito Seca", "4 – Muito Úmida"),
  `TMR Markov (dias)`             = round(c(tmr_seca,  tmr_umida), 1),
  `TMR Markov (anos)`             = round(c(tmr_seca,  tmr_umida) / 365.25, 2),
  `Período de Retorno GEV (anos)` = round(c(pr_gev_seca, pr_gev_umida), 2)
)

cat("\n=== Comparação: EVT vs Cadeia de Markov ===\n")
comparacao |>
  kable(
    digits  = 2,
    caption = "Convergência entre EVT e Cadeia de Markov para os estados extremos"
  )

# ============================================================
# 8. Visualização do Tempo Médio de Recorrência (TMR)
# ============================================================

ggplot(resultado, aes(x = Estado, y = tmr_dias, fill = Estado)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(tmr_dias, 1), " dias")),
            vjust = -0.5, fontface = "bold", size = 4) +
  scale_fill_manual(
    values = c("0" = "#d73027",
               "1" = "#fc8d59",
               "2" = "#fee090",
               "3" = "#91bfdb",
               "4" = "#4575b4")
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title    = "Tempo Médio de Recorrência por Estado de Umidade",
    subtitle = "Brasília, DF — INMET 2001–2025 | Cadeia de Markov",
    x        = NULL,
    y        = "TMR (dias)"
  ) +
  theme_minimal(base_size = 13)

