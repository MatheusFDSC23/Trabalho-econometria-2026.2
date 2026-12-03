# Objetivo: Questao 2, contabilidade do crescimento e do desenvolvimento
# Autores: Miguel
# Data: 03/12/2026
# Inputs: input/pwt110.dta
# Outputs: output/q2_series.pdf, output/q2_solow.tex

# --- pacotes (tidyverse por ultimo, para dplyr vencer os conflitos) ---
library(haven)
library(car)
library(lmtest)
library(sandwich)
library(tidyverse)

# --- caminhos: o _master.R define INPDIR e OUTDIR; sozinho, usa as pastas locais ---
if (!exists("INPDIR")) INPDIR <- "input"
if (!exists("OUTDIR")) OUTDIR <- "output"
dir.create(OUTDIR, showWarnings = FALSE)

# --- dados ---
pwt <- read_dta(file.path(INPDIR, "pwt110.dta"))

dados <- pwt |>
  filter(countrycode %in% c("MOZ", "BRA", "KOR", "TZA"), year >= 1960) |>
  group_by(countrycode) |>
  arrange(year, .by_group = TRUE) |>
  mutate(y = rgdpna / emp, k = rnna / emp,
         alpha = 1 - mean(labsh, na.rm = TRUE),
         g_y = log(y) - lag(log(y)),
         g_k = log(k) - lag(log(k)),
         g_h = log(hc) - lag(log(hc)),
         g_A = g_y - alpha * g_k - (1 - alpha) * g_h,
         decada = 10 * floor(year / 10)) |>
  ungroup()

count(dados, countrycode)

tabela <- dados |>
  group_by(countrycode, decada) |>
  summarise(crescimento = 100 * mean(g_y, na.rm = TRUE),
            capital = 100 * mean(alpha * g_k, na.rm = TRUE),
            humano = 100 * mean((1 - alpha) * g_h, na.rm = TRUE),
            ptf = 100 * mean(g_A, na.rm = TRUE), .groups = "drop")

# ---- Item 2.1: series de ln y, ln k e ln h ----
series <- dados |>
  mutate(ln_y = log(y), ln_k = log(k), ln_h = log(hc)) |>
  select(countrycode, year, ln_y, ln_k, ln_h) |>
  pivot_longer(c(ln_y, ln_k, ln_h), names_to = "variavel", values_to = "valor")

fig_series <- ggplot(series, aes(year, valor, color = countrycode)) +
  geom_line() +
  facet_wrap(~ variavel, scales = "free_y") +
  labs(x = "Ano", y = "Log", color = "Pais")

fig_series
ggsave(file.path(OUTDIR, "q2_series.pdf"), fig_series, width = 9, height = 4)

# ---- Item 2.2: tabela de Solow por decada ----
tabela_fmt <- tabela |>
  mutate(across(c(crescimento, capital, humano, ptf), ~ round(.x, 2)))

tabela_fmt

# confere: capital + humano + ptf deve ser igual a crescimento
tabela |> mutate(soma = capital + humano + ptf, dif = crescimento - soma) |>
  summarise(max_dif = max(abs(dif), na.rm = TRUE))

knitr::kable(tabela_fmt, format = "latex", booktabs = TRUE,
             col.names = c("Pais", "Decada", "Crescimento", "Capital",
                           "Capital humano", "PTF")) |>
  writeLines(file.path(OUTDIR, "q2_solow.tex"))

# ---- Item 2.3: funcao de producao em primeiras diferencas (Tanzania) ----
ts <- dados |> filter(countrycode == "TZA") |>
  mutate(lnY = log(rgdpna), lnK = log(rnna), lnL = log(hc * emp),
         dY = lnY - lag(lnY), dK = lnK - lag(lnK), dL = lnL - lag(lnL)) |>
  filter(!is.na(dY), !is.na(dK), !is.na(dL))

dif <- lm(dY ~ dK + dL, data = ts)
summary(dif)
linearHypothesis(dif, "dK + dL = 1")

# alpha da Tanzania, para comparar com o coeficiente de dK (item b)
unique(dados$alpha[dados$countrycode == "TZA"])

# ---- Item 2.4: niveis vs diferencas, DW, BG e Newey-West ----
niv <- lm(lnY ~ lnK + lnL, data = ts)

summary(niv)$r.squared
summary(dif)$r.squared

dwtest(niv); dwtest(dif)
bgtest(niv, order = 1); bgtest(dif, order = 1)

coeftest(niv)
coeftest(niv, vcov = NeweyWest(niv, lag = 2, prewhite = FALSE))

# ---- Item 2.5: contabilidade do desenvolvimento ----
alpha <- 1/3
contas <- pwt |>
  filter(!is.na(cgdpo), !is.na(cn), !is.na(emp), !is.na(hc)) |>
  group_by(countrycode) |> filter(year == max(year)) |> ungroup() |>
  mutate(y = cgdpo / emp,
         y_kh = (cn / cgdpo)^(alpha / (1 - alpha)) * hc,
         A = y / y_kh, posicao = rank(A))

contas |> summarise(sucesso = var(log(y_kh)) / var(log(y)))
count(contas, year)
nrow(contas)
contas |> filter(countrycode %in% c("MOZ", "TZA")) |>
  select(countrycode, year, A, posicao)

# ---- Item 2.6(a): conta do retorno de 13% ao ano ----
0.13 * 7
exp(0.13 * 7)
