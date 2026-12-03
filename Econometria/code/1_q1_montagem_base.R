# Trabalho de Econometria 
# Questão 1, item 1: Montagem da base
# Objetivo: Montar a base e analisar resultados 
# Data: 01/12/2026
# Inputs: tmp/Data/Household_dataset.dta e tmp/Data/Individual_dataset.dta
# Outputs: tmp/BASE_Q1.RDS
# Autores: Grupo Nigéria
# País : Nigéria e Onda : 4

# 1.1 Ler e analisar os arquivos

PAIS <-"Nigeria";ONDA <-4
domicilios <-read_dta(file.path(TMPDIR, "Data/Household_dataset.dta"),
                      col_select = c(country, wave, hh_id_obs, pw, admin_1,urban, hh_size,
                                     hh_electricity_access, nonfarm_enterprise, totcons_USD)) |>
  zap_labels() |>
  filter(country == PAIS, wave == ONDA)
chefes <-read_dta(file.path(TMPDIR, "Data/Individual_dataset.dta"),
                  col_select = c(country, wave, hh_id_obs, relationship_head, age, female,
                                 primary_education)) |>
  zap_labels() |>
  filter(country == PAIS, wave == ONDA, relationship_head == "Head") |>
  distinct(hh_id_obs, .keep_all = TRUE) |>
  select(hh_id_obs, age, female, primary_education)
base <-domicilios|>
  left_join(chefes, by = "hh_id_obs") |>
  mutate(ln_consumo = log(totcons_USD), primaria = primary_education,
         mulher = female, idade= age,urbano = urban,
         eletricidade= hh_electricity_access, regiao =factor(admin_1)) |>
  filter(is.finite(ln_consumo), !is.na(primaria), !is.na(mulher), !is.na(idade),
         !is.na(urbano), !is.na(eletricidade), !is.na(hh_size))
base |> summarise(across(c(ln_consumo,primaria, mulher, idade, hh_size),
                         ~ weighted.mean(.x, pw)))

# 1.2 Analisar composição da amostra
n_domicilios <- nrow(domicilios)
n_semchefe <- anti_join(domicilios,chefes, by = "hh_id_obs") |> nrow()
n_final <- nrow(base)

# 1.3 Contagem dos NA por variável
domicilios |>
  left_join(chefes, by= "hh_id_obs") |>
  summarise(across(everything(), ~sum(is.na(.x)))) |>
  glimpse()

# Tabela de descritivas pro overleaf
medias <- base |> summarise(across(c(ln_consumo, primaria, mulher, idade, hh_size),
                                   ~ weighted.mean(.x, pw)))

medias <- pivot_longer(medias, everything())
names(medias) <- c("Variavel", "Media")

tab <- knitr::kable(medias, "latex", booktabs = TRUE, digits = 3)
writeLines(tab, file.path(OUTDIR, "q1_descritivas.tex"))

# 1.4 Salvar base final
saveRDS(base, file.path(TMPDIR, "BASE_Q1.RDS"))
