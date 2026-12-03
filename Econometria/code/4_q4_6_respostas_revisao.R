# =====================================================================
# 4_q4_6_respostas_revisao.R
# Objetivo: testes pedidos na revisao 1 ("Revisor 2"), em
#           quality_reports/01_revisor2_rascunho1.md
#   M2  sem anos de eleicao estadual (renuncia de governadores)
#   M3  efeito fixo de partido do prefeito
#   M4  selecao da amostra: quem declara ao FINBRA depende do alinhamento?
#   M5  erros clusterizados em duas dimensoes (municipio e estado x ano)
#   m1  MPL na mesma amostra do logit
# Autores:  grupo (ver _master_q4.R) | Data: 02/12/2026
# Inputs:   tmp/q4_painel.rds, tmp/q4_painel_completo.rds, tmp/q4_modelos.rds
# Outputs:  output/q4_tab_respostas.tex, output/q4_numeros.txt
# =====================================================================

base    <- readRDS(file.path(TMPDIR, "q4_painel.rds"))
painel  <- readRDS(file.path(TMPDIR, "q4_painel_completo.rds"))
modelos <- readRDS(file.path(TMPDIR, "q4_modelos.rds"))
CL <- ~ id_municipio

CTRL <- "alinhado + alinhado:ele_mun + alinhado:ele_est + ln_pop + alinhado_pres"

# M2: sem 2014, 2018 e 2022 (a interacao com ano de eleicao estadual sai)
v1 <- feols(ln_tve ~ alinhado + alinhado:ele_mun + ln_pop + alinhado_pres |
              id_municipio + uf_ano,
            data = filter(base, ele_est == 0), cluster = CL)

# M3: efeito fixo de partido do prefeito
v2 <- feols(as.formula(paste("ln_tve ~", CTRL, "| id_municipio + uf_ano + partido_pref")),
            data = base, cluster = CL)

# M5: cluster em duas dimensoes
v3 <- feols(as.formula(paste("ln_tve ~", CTRL, "| id_municipio + uf_ano")),
            data = base, cluster = ~ id_municipio + uf_ano)

# M4: o alinhamento preve quem declara ao FINBRA?
v4 <- feols(declarou ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = painel, cluster = CL)

# m1: MPL na amostra do logit
amostra_logit <- base[obs(modelos$e2), ]
v5 <- feols(recebeu ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = amostra_logit, cluster = CL)

etable(v1, v2, v3, v4, v5,
       headers = c("Sem ano eleit. estadual", "EF partido prefeito", "Cluster mun. + UF-ano",
                   "Declarou ao FINBRA", "MPL na amostra do logit"),
       keep = c("^Alinhado"),
       fitstat = ~ n + my, digits = 3, tex = TRUE,
       file = file.path(OUTDIR, "q4_tab_respostas.tex"), replace = TRUE)

b <- function(m, v = "alinhado") sprintf("%.4f (EP %.4f; p = %.3g)", coef(m)[v], se(m)[v], pvalue(m)[v])
registra("Revisao M2 (sem anos de eleicao estadual): b1 = ", b(v1))
registra("Revisao M3 (EF partido do prefeito): b1 = ", b(v2))
registra("Revisao M5 (cluster municipio + estado-ano): b1 = ", b(v3),
         "; interacao municipal: ", b(v3, "alinhado:ele_mun"),
         "; estadual: ", b(v3, "alinhado:ele_est"))
F2 <- wald(v3, keep = "^alinhado:ele_", print = FALSE)
registra("Revisao M5: F (b2 = b3 = 0) com cluster duplo = ", round(F2$stat, 3), "; p = ", signif(F2$p, 3))
registra("Revisao M4 (declarou ~ alinhado): b = ", b(v4), "; media de declarou = ",
         round(mean(painel$declarou), 4))
registra("Revisao m1 (MPL na amostra do logit): b = ", b(v5), "; N = ", nobs(v5))
