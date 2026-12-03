# =====================================================================
# 4_q4_4_estimacao.R
# Objetivo: modelo principal, testes t e F, margem extensiva (MPL e logit)
#           e placebo (cota-parte do ICMS) da Q4.
# Autores:  grupo (ver _master_q4.R) | Data: 02/12/2026
# Inputs:   tmp/q4_painel.rds
# Outputs:  output/q4_tab_principal.tex, output/q4_tab_extensiva.tex,
#           output/q4_numeros.txt
#
# Especificacao (Fase 0):
#   ln(1 + TVE pc)_mst = b1 Alinhado_mt + b2 Alinhado x EleMun_t
#                        + b3 Alinhado x EleEst_t + x'g + a_m + d_st + e_mst
#   a_m = EF de municipio; d_st = EF de estado x ano; erros clusterizados
#   por municipio. EleMun e EleEst sozinhos sao absorvidos por d_st; as
#   interacoes nao, porque variam entre municipios do mesmo estado-ano.
# =====================================================================

base <- readRDS(file.path(TMPDIR, "q4_painel.rds"))

CL <- ~ id_municipio   # erros clusterizados por municipio em todas as regressoes

# ---------------------------------------------------------------------
# 1. Modelo principal: escada de especificacoes
# ---------------------------------------------------------------------
m1 <- feols(ln_tve ~ alinhado | id_municipio + uf_ano, data = base, cluster = CL)
m2 <- feols(ln_tve ~ alinhado + alinhado:ele_mun + alinhado:ele_est |
              id_municipio + uf_ano, data = base, cluster = CL)
m3 <- feols(ln_tve ~ alinhado + alinhado:ele_mun + alinhado:ele_est +
              ln_pop + alinhado_pres | id_municipio + uf_ano, data = base, cluster = CL)
# Placebo: cota-parte do ICMS segue regra constitucional (nao deveria responder)
m4 <- feols(ln_icms ~ alinhado + alinhado:ele_mun + alinhado:ele_est +
              ln_pop + alinhado_pres | id_municipio + uf_ano, data = base, cluster = CL)

etable(m1, m2, m3, m4,
       headers = c("TVE", "TVE", "TVE", "Placebo: ICMS"),
       fitstat = ~ n + r2 + wr2 + my,
       digits = 3, digits.stats = 3, tex = TRUE,
       file = file.path(OUTDIR, "q4_tab_principal.tex"), replace = TRUE)

# ---------------------------------------------------------------------
# 2. Testes
# ---------------------------------------------------------------------
# (a) t de b1 no modelo completo
ct <- coeftable(m3)
registra("m3: b1 (alinhado) = ", round(ct["alinhado", 1], 4),
         " (EP ", round(ct["alinhado", 2], 4), "; t = ", round(ct["alinhado", 3], 2),
         "; p = ", signif(ct["alinhado", 4], 3), ")")
registra("m3: em %: 100*(exp(b1)-1) = ", round(100 * (exp(ct["alinhado", 1]) - 1), 2),
         "% (aprox. em ln(1+x); vale para quem recebe valores nao pequenos)")

# (b) F conjunto: H0: b2 = b3 = 0  (R = [0 1 0 0 0; 0 0 1 0 0], q = [0; 0])
F_ele <- wald(m3, keep = "^alinhado:ele_", print = FALSE)
registra("m3: F (b2 = b3 = 0) = ", round(F_ele$stat, 3), "; gl = (", F_ele$df1, ", ",
         F_ele$df2, "); p = ", signif(F_ele$p, 3))

# (c) Efeito total em ano de eleicao municipal e estadual: b1 + b2 e b1 + b3
lc_mun <- lincom(m3, c(alinhado = 1, "alinhado:ele_mun" = 1))
lc_est <- lincom(m3, c(alinhado = 1, "alinhado:ele_est" = 1))
registra("m3: b1 + b2 (ano de eleicao municipal) = ", round(lc_mun$estimativa, 4),
         " (EP ", round(lc_mun$ep, 4), "; p = ", signif(lc_mun$p, 3), ")")
registra("m3: b1 + b3 (ano de eleicao estadual) = ", round(lc_est$estimativa, 4),
         " (EP ", round(lc_est$ep, 4), "; p = ", signif(lc_est$p, 3), ")")

# (d) Placebo
cp <- coeftable(m4)
registra("Placebo ICMS: b1 = ", round(cp["alinhado", 1], 4), " (EP ",
         round(cp["alinhado", 2], 4), "; p = ", signif(cp["alinhado", 4], 3), ")")

# ---------------------------------------------------------------------
# 3. Margem extensiva: recebeu algum convenio? MPL x logit (EF)
#    No logit com EF de municipio, municipios que sempre (ou nunca) recebem
#    nao informam nada e saem da amostra (o fixest avisa quantos).
# ---------------------------------------------------------------------
e1 <- feols(recebeu ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano, data = base, cluster = CL)
e2 <- feglm(recebeu ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = base, family = binomial("logit"), cluster = CL)
# Margem intensiva: ln(TVE pc) entre quem recebeu
e3 <- feols(log(tve_pc) ~ alinhado + ln_pop + alinhado_pres | id_municipio + uf_ano,
            data = base |> filter(recebeu == 1), cluster = CL)

# Efeito marginal medio do logit: media de P(alinhado=1) - P(alinhado=0)
amostra_logit <- base[obs(e2), ]
p1 <- predict(e2, newdata = mutate(amostra_logit, alinhado = 1L), type = "response")
p0 <- predict(e2, newdata = mutate(amostra_logit, alinhado = 0L), type = "response")
ame_logit <- mean(p1 - p0, na.rm = TRUE)

ame_mpl <- coef(e1)["alinhado"]
registra("Margem extensiva: MPL b = ", round(ame_mpl, 4), "; logit EMM = ",
         round(ame_logit, 4), " (N logit = ", nobs(e2), " de ", nrow(base), ")")
registra("MPL: previsoes fora de [0,1]: ", sum(fitted(e1) < 0 | fitted(e1) > 1),
         " de ", nobs(e1))
registra("Margem intensiva (so quem recebeu): b = ", round(coef(e3)["alinhado"], 4),
         " (p = ", signif(pvalue(e3)["alinhado"], 3), ")")

etable(e1, e2, e3,
       headers = c("MPL", "Logit", "Intensiva"),
       fitstat = ~ n + my,
       extralines = list("Efeito marginal médio de Alinhado" =
                           c("= coef.", sprintf("%.3f", ame_logit), "")),
       digits = 3, digits.stats = 3, tex = TRUE,
       file = file.path(OUTDIR, "q4_tab_extensiva.tex"), replace = TRUE)

# Guarda os modelos para o script de robustez
saveRDS(list(m1 = m1, m2 = m2, m3 = m3, m4 = m4, e1 = e1, e2 = e2, e3 = e3),
        file.path(TMPDIR, "q4_modelos.rds"))
