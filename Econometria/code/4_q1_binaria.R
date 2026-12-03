# Questão 1, item 5: Variável dependente binária
# Objetivo: estimar MPL, logit e probit para nonfarm_enterprise e comparar efeitos marginais
# Autores: Grupo Nigéria
# Data: 02/12/2026
# Inputs: tmp/base_q1.rds
# Outputs: output/q1_binaria.tex

# 5.0 Carregar base
 base <- readRDS(file.path(TMPDIR, "base_q1.rds"))
 
# 5.1 MPL, Logit e Probit
 f <- nonfarm_enterprise ~ primaria + mulher + idade + I(idade^2) + hh_size +
   urbano + eletricidade + regiao
 mpl <- lm(f, data = base)
 logit <- glm(f, family = binomial, data = base)
 probit <- glm(f, family = binomial(link = "probit"), data = base)
 
# 5.2 Efeitos marginais médios
 avg_slopes(logit, variables = "primaria")
 avg_slopes(probit, variables = "primaria")
 avg_slopes(mpl, variables = "primaria")           #acrescentado para comparação
 
  # Criação de tabela
   modelsummary(list("MPL"    = avg_slopes(mpl,    variables = "primaria"),
                   "Logit"  = avg_slopes(logit,  variables = "primaria"),
                   "Probit" = avg_slopes(probit, variables = "primaria")),
              output = file.path(OUTDIR, "q1_binaria.tex"))
   
# 5.3 Previsões do MPL fora de [0,1]
   
   sum(fitted(mpl) < 0 | fitted(mpl) > 1)