
# Questão 1, item 2: Regressão Múltipla
# Objetivo:  Fazer um binscatter do log do consumo contra idade do chefe
# Data: 02/12/2026
# Inputs: tmp/base_q1.rds
# Outputs: 

# 2.1 Carregar base 
base <- readRDS(file.path(TMPDIR, "base_q1.rds"))

# 2.1 Binscatter: log do consumo x idade do chefe
binned <-base |> mutate(faixa = ntile(idade, 20)) |> group_by(faixa) |>
  summarise(idade = mean(idade), ln_consumo= mean(ln_consumo))
ggplot(binned, aes(idade, ln_consumo))+ geom_point() +
  geom_smooth(data = base, method = "lm", se = FALSE) +
  labs(x = "Idade do chefe", y= "Logdo consumo por pessoa")

ggsave(file.path(OUTDIR, "q1_bincastter2.png"))

# 2.3 Regressão múltipla
m <-lm(ln_consumo~ primaria * mulher + idade + I(idade^2) + hh_size +
         urbano + eletricidade + regiao, data = base)
summary(m)

# 2.4 Tabela da regressão
modelsummary(m, coef_omit = "regiao", stars = TRUE, output = file.path(OUTDIR, "q1_regressao.tex"))

#2.5 Efeitos percentuais e idade de consumo de máx e mín
b<- coef(m)

  # Efeito do ensino primário com chefe homem
  100*(exp(b["primaria"])-1)
  
  # Efeito do ensino primário com chefe mulher
  100*(exp(b["primaria"]+b["primaria:mulher"])-1)
  
  # Idade que o consumo atinge máximo ou mínimo
  -b["idade"]/(2*b["I(idade^2)"])
  
# Questão 1, item 3: Testes t e F
  
# 3.1 Testes t
  summary(m)
  capture.output(summary(m),file= file.path(ROOT, "misc/summary_m.txt"))

# 3.2 Testes f
  
regioes <- grep("^regiao", names(coef(m)), value = TRUE)
linearHypothesis(m, regioes)
linearHypothesis(m, c("primaria + primaria:mulher = 0", "hh_size = 0"))

saveRDS (m, file.path(TMPDIR,"modelo_q1.rds"))
