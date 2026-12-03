# Questão 1, item 4: Heterocedasticidade
# Objetivo: Analisar gráfico de resíduo, testes de Breusch-Pagan e White e comparação de erros 
# Autores: Grupo Nigéria
# Data: 02/12/2026
# Inputs: tmp/base_q1.rds, tmp/modelo_q1.rds
# Outputs: output/q1_residuos.png, output/q1_robustos.tex

# 4.0 Carregar as bases
base <- readRDS(file.path(TMPDIR, "base_q1.rds")) 
m <- readRDS(file.path(TMPDIR, "modelo_q1.rds"))

# 4.1 Gráfico do quadrado dos resíduos

base <- base |> mutate(u2 = resid(m)^2, yhat = fitted(m))
base |> select(u2, yhat, idade, hh_size) |>
  pivot_longer(-u2) |>
  ggplot(aes(value, u2)) + geom_point(alpha = .2) +
  facet_wrap(~ name, scales = "free_x")

ggsave(file.path(OUTDIR, "q1_residuos.png"))

# 4.2 Teste de Breusch-Pagan

aux <- lm(u2 ~ primaria * mulher + idade + I(idade^2) + hh_size + urbano +
            eletricidade + regiao, data = base)
k <- length(coef(aux))- 1
BP <- nobs(aux) * summary(aux)$r.squared
pchisq(BP, df = k, lower.tail = FALSE)
bptest(m)

BP

# 4.3 Teste de White

white <- lm(u2 ~ yhat + I(yhat^2), data = base)
W <- nobs(white) * summary(white)$r.squared
pchisq(W, df = 2, lower.tail = FALSE)

W

# 4.4 Erros

coeftest(m, vcov = vcovHC(m, type = "HC1"))

modelsummary(list("Usual" = m, "Robusto (HC1)" = m),
             vcov = list("classical", "HC1"),
             coef_omit = "regiao", stars = TRUE,
             output = file.path(OUTDIR, "q1_robustos.tex"))
