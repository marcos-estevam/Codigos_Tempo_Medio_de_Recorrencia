# ============================================================
# ESTUDO SIMULADO — Validação do Modelo via Dados Sintéticos
# ============================================================

library(dplyr)
library(ggplot2)
library(markovchain)
library(extRemes)
library(tibble)
library(tidyr)
library(knitr)

set.seed(42)  # garante reprodutibilidade

# ============================================================
# 1. Definição dos parâmetros teóricos verdadeiros
# ============================================================
# Usamos os parâmetros estimados nos dados reais do INMET
# como "verdade" para gerar os dados sintéticos

# Parâmetros GEV — Mínimos (estado Muito Seca)
loc_min_true   <- fit_gev_min$results["location"]
scale_min_true <- fit_gev_min$results["scale"]
shape_min_true <- fit_gev_min$results["shape"]

# Parâmetros GEV — Máximos (estado Muito Úmida)
loc_max_true   <- fit_gev_max$results["location"]
scale_max_true <- fit_gev_max$results["scale"]
shape_max_true <- fit_gev_max$results["shape"]

# Matriz de transição teórica (estimada nos dados reais)
P_true <- mc@transitionMatrix

# Distribuição estacionária teórica
pi_true <- steadyStates(mc)

# ── Adicione aqui para exibir a matriz e o vetor π ───────────
cat("\n=== Matriz de Transição P (estimada nos dados reais) ===\n")
print(round(P_true, 3))

cat("\n=== Vetor π (distribuição estacionária) ===\n")
print(round(pi_true, 4))

# ============================================================
# 2. Geração dos dados sintéticos via Cadeia de Markov
# ============================================================
# Simulamos N anos de dados diários a partir da matriz de
# transição verdadeira P_true

N_anos  <- 25         # mesmo horizonte dos dados reais
N_dias  <- N_anos * 365

# Estado inicial: sorteado da distribuição estacionária
estado_inicial <- sample(
  x       = colnames(P_true),
  size    = 1,
  prob    = pi_true
)

# Gera a sequência de estados via Cadeia de Markov
seq_sintetica <- rmarkovchain(
  n      = N_dias,
  object = mc,
  t0     = estado_inicial
)

# Converte para data frame com datas simuladas
dados_sinteticos <- tibble(
  dia    = 1:N_dias,
  data   = seq(as.Date("2001-01-01"), by = "day", length.out = N_dias),
  estado = seq_sintetica
)

cat("\n=== Distribuição dos Estados Sintéticos ===\n")
dados_sinteticos |>
  count(estado) |>
  mutate(prop = scales::percent(n / sum(n), accuracy = 0.1)) |>
  print()

# ============================================================
# 3. Geração de blocos anuais sintéticos via GEV
# ============================================================
# Para cada ano simulado, geramos um mínimo e um máximo
# amostrados das distribuições GEV estimadas nos dados reais

blocos_sinteticos <- tibble(
  ano    = 2001:(2001 + N_anos - 1),
  ur_min = -revd(N_anos,
                 loc   = loc_min_true,
                 scale = scale_min_true,
                 shape = shape_min_true,
                 type  = "GEV"),
  ur_max = revd(N_anos,
                loc   = loc_max_true,
                scale = scale_max_true,
                shape = shape_max_true,
                type  = "GEV")
)

cat("\n=== Blocos Anuais Sintéticos (primeiras linhas) ===\n")
print(head(blocos_sinteticos))

# ============================================================
# 4. Estimação via dados sintéticos
# ============================================================
# Ajustamos o modelo nos dados sintéticos e comparamos
# com os parâmetros verdadeiros

# 4.1 Ajuste GEV nos dados sintéticos
fit_gev_min_sim <- fevd(
  x      = -blocos_sinteticos$ur_min,
  type   = "GEV",
  method = "Lmoments"
)

fit_gev_max_sim <- fevd(
  x      = blocos_sinteticos$ur_max,
  type   = "GEV",
  method = "Lmoments"
)

# 4.2 Ajuste da Cadeia de Markov nos dados sintéticos
fit_mc_sim <- markovchainFit(
  data   = seq_sintetica,
  method = "mle",
  name   = "Simulado"
)

mc_sim     <- fit_mc_sim$estimate
pi_sim     <- steadyStates(mc_sim)
tmr_sim    <- 1 / pi_sim

# ============================================================
# 5. Tabela comparativa: Verdadeiro vs Estimado (sintético)
# ============================================================

# 5.1 Comparação dos parâmetros GEV
comparacao_gev <- tibble(
  Parametro   = c("loc (mínimos)", "scale (mínimos)", "shape (mínimos)",
                  "loc (máximos)", "scale (máximos)", "shape (máximos)"),
  Verdadeiro  = round(c(loc_min_true, scale_min_true, shape_min_true,
                        loc_max_true, scale_max_true, shape_max_true), 4),
  Estimado    = round(c(fit_gev_min_sim$results["location"],
                        fit_gev_min_sim$results["scale"],
                        fit_gev_min_sim$results["shape"],
                        fit_gev_max_sim$results["location"],
                        fit_gev_max_sim$results["scale"],
                        fit_gev_max_sim$results["shape"]), 4),
) |>
  mutate(Diferenca = round(abs(Verdadeiro - Estimado), 4))

cat("\n=== Comparação GEV: Verdadeiro vs Estimado ===\n")
comparacao_gev |> kable(caption = "Validação dos parâmetros GEV")

# 5.2 Comparação do TMR
estados_nomes <- c("0 – Muito Seca", "1 – Seca",
                   "2 – Moderada",   "3 – Úmida",
                   "4 – Muito Úmida")

comparacao_tmr <- tibble(
  Estado          = estados_nomes,
  pi_verdadeiro   = round(as.vector(pi_true), 4),
  pi_estimado     = round(as.vector(pi_sim),  4),
  TMR_verdadeiro  = round(1 / as.vector(pi_true), 2),
  TMR_estimado    = round(1 / as.vector(pi_sim),  2),
  Erro_relativo   = paste0(round(abs(TMR_verdadeiro - TMR_estimado) /
                                   TMR_verdadeiro * 100, 1), "%")
)

cat("\n=== Comparação TMR: Verdadeiro vs Estimado ===\n")
comparacao_tmr |>
  kable(
    col.names = c("Estado", "π verdadeiro", "π estimado",
                  "TMR verdadeiro (dias)", "TMR estimado (dias)",
                  "Erro relativo"),
    caption   = "Validação do Tempo Médio de Recorrência"
  )

# ============================================================
# 6. Estudo de Monte Carlo — N replicações
# ============================================================
# Repetimos a simulação B vezes para avaliar a variabilidade
# das estimativas do TMR em torno dos valores verdadeiros

B       <- 500    # número de replicações
tmr_mc  <- matrix(NA, nrow = B, ncol = 5)
colnames(tmr_mc) <- c("0", "1", "2", "3", "4")

for (b in 1:B) {
  seq_b <- rmarkovchain(n = N_dias, object = mc, t0 = estado_inicial)
  fit_b <- markovchainFit(data = seq_b, method = "mle")
  pi_b  <- steadyStates(fit_b$estimate)
  tmr_mc[b, ] <- 1 / as.vector(pi_b)
}

# ── Cria tabela de referência com os valores verdadeiros ─────
tmr_verdadeiro_ref <- tibble(
  Estado         = c("0", "1", "2", "3", "4"),
  TMR_verdadeiro = round(as.vector(1 / pi_true), 2)
)

# ── Resumo das distribuições do TMR via Monte Carlo ──────────
tmr_resumo <- as.data.frame(tmr_mc) |>
  pivot_longer(everything(), names_to = "Estado", values_to = "TMR") |>
  group_by(Estado) |>
  summarise(
    Media  = round(mean(TMR), 2),
    DP     = round(sd(TMR),   2),
    IC_inf = round(quantile(TMR, 0.025), 2),
    IC_sup = round(quantile(TMR, 0.975), 2),
    .groups = "drop"
  ) |>
  left_join(tmr_verdadeiro_ref, by = "Estado") |>
  mutate(Cobertura = TMR_verdadeiro >= IC_inf & TMR_verdadeiro <= IC_sup) |>
  select(Estado, TMR_verdadeiro, Media, DP, IC_inf, IC_sup, Cobertura)

cat("\n=== Monte Carlo — Distribuição do TMR (B =", B, "replicações) ===\n")
tmr_resumo |>
  kable(
    col.names = c("Estado", "TMR verdadeiro", "Média MC",
                  "DP", "IC 2.5%", "IC 97.5%", "IC cobre verdadeiro?"),
    caption   = "Estudo de Monte Carlo — Validação do TMR"
  )

# ============================================================
# 7. Visualizações
# ============================================================

# 7.1 Boxplot do TMR por estado (Monte Carlo)
as.data.frame(tmr_mc) |>
  pivot_longer(everything(), names_to = "Estado", values_to = "TMR") |>
  ggplot(aes(x = Estado, y = TMR, fill = Estado)) +
  geom_boxplot(alpha = 0.7, show.legend = FALSE) +
  geom_point(
    data = tibble(
      Estado = c("0", "1", "2", "3", "4"),
      TMR    = as.vector(1 / pi_true)
    ),
    aes(x = Estado, y = TMR),
    color = "red", size = 3, shape = 18
  ) +
  scale_fill_manual(
    values = c("0" = "#d73027", "1" = "#fc8d59",
               "2" = "#fee090", "3" = "#91bfdb", "4" = "#4575b4")
  ) +
  labs(
    title    = "Distribuição do TMR — Estudo de Monte Carlo",
    subtitle = paste0("B = ", B, " replicações | N = ", N_dias,
                      " dias | Ponto vermelho = valor verdadeiro"),
    x        = "Estado",
    y        = "TMR estimado (dias)"
  ) +
  theme_minimal(base_size = 12)

# 7.2 Comparação visual π verdadeiro vs estimado
tibble(
  Estado       = rep(c("0","1","2","3","4"), 2),
  Tipo         = rep(c("Verdadeiro", "Estimado (MC médio)"), each = 5),
  pi           = c(as.vector(pi_true),
                   colMeans(1 / tmr_mc) |> (\(x) 1/x)())
) |>
  ggplot(aes(x = Estado, y = pi, fill = Tipo)) +
  geom_col(position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("Verdadeiro" = "#2166AC",
                               "Estimado (MC médio)" = "#D6604D")) +
  labs(
    title    = "Distribuição Estacionária — Verdadeiro vs Estimado",
    subtitle = paste0("Média sobre B = ", B, " replicações de Monte Carlo"),
    x        = "Estado",
    y        = "π (probabilidade estacionária)",
    fill     = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")