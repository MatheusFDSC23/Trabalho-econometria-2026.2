#Questao 3
#Gabriel Alves
#01/12/2026
#tmp/Data/Plot_dataset.dta
#tabelas e graficos em output

#1 Base de parcelas

parcelas <- read_dta(file.path(TMPDIR, "Data/Plot_dataset.dta")) |> 
  select( 
    country, wave, hh_id_obs, manager_id_obs, ea_id_obs, admin_1, main_crop, plot_area_GPS, harvest_value_USD, total_labor_days, inorganic_fertilizer, irrigated, female_manager
    ) |>
  filter(
    country == "Tanzania", wave %in% 1:3,
    plot_area_GPS > 0, harvest_value_USD > 0
  ) |>
  mutate(
    ln_area = log(plot_area_GPS),
    ln_rend = log(harvest_value_USD / plot_area_GPS)
  ) |>
  group_by(wave) |>
  filter(
    ln_rend > quantile(ln_rend, .01), ln_rend < quantile(ln_rend, .99),
    ln_area > quantile(ln_area, .01), ln_area < quantile(ln_area, .99)
  ) |> 
  dplyr::ungroup()

  resumo_item1 <- parcelas |> 
    group_by(wave)|>
    summarise(
      n_parcelas = n(),
      n_domicilios = n_distinct(hh_id_obs),
      area_mediana = median(plot_area_GPS, na.rm = TRUE),
      rend_mediano = median(harvest_value_USD / plot_area_GPS, na.rm = TRUE),
      frac_fertilizante =mean(inorganic_fertilizer, na.rm = TRUE)
    )
  
  print(resumo_item1)
  
  #Item 2 Parcela ao painel de domicílios
  
  fazendas <- parcelas |>
    group_by(hh_id_obs, wave) |>
    summarise(valor = sum(harvest_value_USD), area = sum(plot_area_GPS),
              dias = sum(total_labor_days, na.rm = TRUE),
              fert = max(inorganic_fertilizer, na.rm = TRUE),
              irrig = max(irrigated, na.rm = TRUE),
              gerente_mulher = mean(female_manager, na.rm = TRUE),
              ea = first(ea_id_obs), .groups = "drop") |>
    filter(dias > 0, is.finite(fert), is.finite(irrig), !is.na(gerente_mulher)) |>
    mutate(ln_rend = log(valor / area), ln_area = log(area),
           ln_trab = log(dias / area))
  fazendas |> count(hh_id_obs, name = "T") |> count(T)

#Item 3 
  painel <- pdata.frame(fazendas, index = c("hh_id_obs", "wave"))
  form <- ln_rend ~ ln_area + fert + ln_trab + irrig + gerente_mulher
  pooled <- plm(form, data = painel, model = "pooling")
  ef <- plm(form, data = painel, model = "within")
  ea <- plm(form, data = painel, model = "random")
  phtest(ef, ea)
  
#Item 4
  dv <- ln_rend ~ ln_area + fert + ln_trab + irrig + gerente_mulher | hh_id_obs +
    wave
  etable(feols(dv, fazendas, vcov = "iid"),
         feols(dv, fazendas, vcov = ~ hh_id_obs),
         feols(dv, fazendas, vcov = ~ ea))
  
#Item 5
  parcelas <- parcelas |> mutate(ano_cultura = paste(wave, main_crop))
  etable(
    feols(ln_rend ~ ln_area, parcelas, vcov = "hetero"),
    feols(ln_rend ~ ln_area | ano_cultura^admin_1, parcelas, vcov = "hetero"),
    feols(ln_rend ~ ln_area | ano_cultura^ea_id_obs, parcelas, vcov = "hetero"),
    feols(ln_rend ~ ln_area | ano_cultura^hh_id_obs, parcelas, vcov = "hetero"),
    feols(ln_rend ~ ln_area | ano_cultura^manager_id_obs, parcelas, vcov = "hetero")
  )
  
#Item 6
  set.seed(2026)
  res_item6 <- bind_rows(lapply(c(0, .25, .5, .75), function(s) {
    d <- parcelas |>
      mutate(area_erro = ln_area + rnorm(n(), 0, s),
             rend_erro = log(harvest_value_USD) - area_erro)
    tibble(erro = s,
           so_regressor = coef(feols(ln_rend ~ area_erro | ano_cultura^hh_id_obs, d)),
           dois_lados = coef(feols(rend_erro ~ area_erro | ano_cultura^hh_id_obs, d)))
  }))

  
  