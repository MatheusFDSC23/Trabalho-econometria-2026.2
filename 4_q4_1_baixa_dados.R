# =====================================================================
# 4_q4_1_baixa_dados.R
# Objetivo: baixar da Base dos Dados (BigQuery) os dados brutos da Q4.
#           Cada arquivo so e baixado se ainda nao existir em input/q4/;
#           depois disso input/ NUNCA e alterado.
# Autores:  grupo (ver _master_q4.R) | Data: 02/12/2026
# Inputs:   BigQuery: br_me_siconfi.municipio_receitas_orcamentarias,
#           br_tse_eleicoes.resultados_candidato, br_ibge_populacao.municipio,
#           br_ibge_pib.municipio
# Outputs:  input/q4/finbra_contas.csv, finbra_declarantes.csv,
#           finbra_diagnostico_contas.csv, tse_prefeitos.csv,
#           tse_governadores.csv, ibge_populacao.csv, ibge_pib.csv
# Custo:    alguns GB de leitura no BigQuery (cota gratuita: 1 TB/mes).
# =====================================================================

Q4IN <- file.path(INPDIR, "q4")
dir.create(Q4IN, showWarnings = FALSE, recursive = TRUE)

baixa <- function(arquivo, sql) {
  destino <- file.path(Q4IN, arquivo)
  if (file.exists(destino)) {
    message("Ja existe, nao baixo de novo: ", arquivo)
    return(invisible(destino))
  }
  if (BILLING_ID == "COLOQUEM-AQUI-O-ID-DO-PROJETO")
    stop("Preencham BILLING_ID no _master_q4.R (ID do projeto no Google Cloud).")
  basedosdados::set_billing_id(BILLING_ID)
  message("Baixando ", arquivo, " ...")
  dados <- basedosdados::read_sql(sql)
  readr::write_csv(dados, destino)
  message("  ", nrow(dados), " linhas")
  invisible(destino)
}

lista_sql <- function(x) paste0("'", x, "'", collapse = ", ")

# --- 1. FINBRA: so as contas da Q4 (convenios, ICMS, receitas correntes) ----
baixa("finbra_contas.csv", sprintf("
  SELECT ano, sigla_uf, id_municipio, estagio_bd, portaria, conta, valor
  FROM `basedosdados.br_me_siconfi.municipio_receitas_orcamentarias`
  WHERE ano BETWEEN 2013 AND 2024
    AND estagio_bd = 'Receitas Brutas Realizadas'
    AND portaria IN (%s)", lista_sql(unique(CONTAS_Q4$portaria))))

# --- 2. Quem declarou cada ano (para distinguir 'zero' de 'nao declarou') ---
baixa("finbra_declarantes.csv", "
  SELECT DISTINCT ano, id_municipio
  FROM `basedosdados.br_me_siconfi.municipio_receitas_orcamentarias`
  WHERE ano BETWEEN 2013 AND 2024")

# --- 3. Diagnostico: todas as contas com 'Conv' e 'Estado' no nome -----------
#        (serve para conferir, no artigo, que nenhuma conta ficou de fora)
baixa("finbra_diagnostico_contas.csv", "
  SELECT ano, portaria, conta, COUNT(*) AS n_municipios, SUM(valor) AS total
  FROM `basedosdados.br_me_siconfi.municipio_receitas_orcamentarias`
  WHERE ano BETWEEN 2013 AND 2024
    AND estagio_bd = 'Receitas Brutas Realizadas'
    AND LOWER(conta) LIKE '%conv%' AND LOWER(conta) LIKE '%estado%'
  GROUP BY ano, portaria, conta
  ORDER BY ano, portaria")

# --- 4. TSE: prefeitos eleitos (ordinarias 2012/2016/2020 + suplementares) ---
baixa("tse_prefeitos.csv", "
  SELECT ano, sigla_uf, id_municipio, tipo_eleicao, data_eleicao, turno,
         resultado, sigla_partido, numero_partido, votos
  FROM `basedosdados.br_tse_eleicoes.resultados_candidato`
  WHERE ano BETWEEN 2012 AND 2024
    AND LOWER(cargo) = 'prefeito'
    AND LOWER(resultado) LIKE 'eleito%'")

# --- 5. TSE: governadores eleitos 2010/2014/2018/2022 ------------------------
baixa("tse_governadores.csv", "
  SELECT ano, sigla_uf, tipo_eleicao, data_eleicao, turno, resultado,
         sigla_partido, numero_partido, votos
  FROM `basedosdados.br_tse_eleicoes.resultados_candidato`
  WHERE ano IN (2010, 2014, 2018, 2022)
    AND LOWER(cargo) = 'governador'
    AND LOWER(resultado) LIKE 'eleito%'")

# --- 6. IBGE: populacao e PIB municipais ----------------------------------
baixa("ibge_populacao.csv", "
  SELECT ano, sigla_uf, id_municipio, populacao
  FROM `basedosdados.br_ibge_populacao.municipio`
  WHERE ano BETWEEN 2012 AND 2024")

baixa("ibge_pib.csv", "
  SELECT ano, id_municipio, pib
  FROM `basedosdados.br_ibge_pib.municipio`
  WHERE ano BETWEEN 2011 AND 2024")
