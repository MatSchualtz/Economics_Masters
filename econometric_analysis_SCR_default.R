library(plm)
library(lmtest)
library(sandwich)
library(tidyverse)
library(stargazer)
library(car)

# --- 1. Preparar os dados ---
painel <- read.csv('/Volumes/SSD/SCR_DATA/scr_final_panel.csv')

painel <- painel %>%
  mutate(
    ano = as.character(ano),
    trimestre = as.character(trimestre),
    periodo = paste0(ano, "T", trimestre),
    dummy_covid = ifelse(periodo >= "2020T1" & periodo <= "2023T2", 1, 0),
    uf = as.factor(uf)
  ) %>%
  na.omit() %>%
  select(
    uf, periodo, credit_growth_pct, default_pct,
    renda_media_ocupados, taxa_desemprego, dummy_covid
  )

pdata <- pdata.frame(painel, index = c("uf", "periodo"))

# --- 2. Rodar os 12 modelos crescentes ---

# Modelos base (sem dummy covid)
pool_cl <- plm(default_pct ~ credit_growth_pct + renda_media_ocupados + taxa_desemprego, data = pdata, model = "pooling")
fe_cl   <- plm(default_pct ~ credit_growth_pct + renda_media_ocupados + taxa_desemprego, data = pdata, model = "within")
re_cl   <- plm(default_pct ~ credit_growth_pct + renda_media_ocupados + taxa_desemprego, data = pdata, model = "random")

# Modelos com dummy covid
pool_covid <- plm(default_pct ~ credit_growth_pct + renda_media_ocupados + taxa_desemprego + dummy_covid, data = pdata, model = "pooling")
fe_covid   <- plm(default_pct ~ credit_growth_pct + renda_media_ocupados + taxa_desemprego + dummy_covid, data = pdata, model = "within")
re_covid   <- plm(default_pct ~ credit_growth_pct + renda_media_ocupados + taxa_desemprego + dummy_covid, data = pdata, model = "random")

# Função para extrair erros padrão
get_se <- function(modelo, tipo = c("classic", "robust", "cluster")) {
  tipo <- match.arg(tipo)
  if (!inherits(modelo, "plm")) stop("Objeto não é modelo plm válido.")
  
  if (tipo == "classic") {
    se <- summary(modelo)$coefficients[, "Std. Error"]
  } else if (tipo == "robust") {
    se <- sqrt(diag(vcovHC(modelo, type = "HC1")))
  } else if (tipo == "cluster") {
    se <- sqrt(diag(vcovHC(modelo, type = "HC1", cluster = "group")))
  }
  as.numeric(se)
}

# Montar lista dos 12 modelos (com os erros padrão correspondentes)
todos_modelos <- list(
  pool_cl,
  pool_covid, pool_covid, pool_covid,
  fe_cl,
  fe_covid, fe_covid, fe_covid,
  re_cl,
  re_covid, re_covid, re_covid
)

todos_se <- list(
  get_se(pool_cl, "classic"),
  get_se(pool_covid, "classic"),
  get_se(pool_covid, "robust"),
  get_se(pool_covid, "cluster"),
  get_se(fe_cl, "classic"),
  get_se(fe_covid, "classic"),
  get_se(fe_covid, "robust"),
  get_se(fe_covid, "cluster"),
  get_se(re_cl, "classic"),
  get_se(re_covid, "classic"),
  get_se(re_covid, "robust"),
  get_se(re_covid, "cluster")
)

nomes_modelos <- c(
  "Pooled", "Pooled + Covid", "Pooled + Covid + Robust SE", "Pooled + Covid + Cluster SE",
  "FE", "FE + Covid", "FE + Covid + Robust SE", "FE + Covid + Cluster SE",
  "RE", "RE + Covid", "RE + Covid + Robust SE", "RE + Covid + Cluster SE"
)

# Salvar resumo com stargazer em HTML
stargazer(
  todos_modelos,
  type = "html",
  se = todos_se,
  title = "Modelos - Pooled, FE, RE com Covid e Erros Robustos",
  column.labels = nomes_modelos,
  model.names = FALSE,
  keep.stat = c("n", "rsq", "adj.rsq", "f"),
  out = "modelos_crescentes.html"
)

cat("1. Resumo dos 12 modelos salvo em modelos_crescentes.html\n\n")

# --- 3. Teste de Hausman para escolher FE ou RE ---
fe_model <- fe_covid    # usar com dummy covid (base para FE)
re_model <- re_covid    # usar com dummy covid (base para RE)

hausman <- phtest(fe_model, re_model)

cat("2. Resultado do Teste de Hausman:\n")
print(hausman)

# --- 4. Adicionar defasagens para taxa de desemprego e crescimento do crédito ---
painel <- painel %>%
  mutate(
    ano = as.numeric(substr(periodo, 1, 4)),
    trimestre = as.numeric(substr(periodo, 6, 6))
  ) %>%
  group_by(uf) %>%
  arrange(ano, trimestre) %>%
  mutate(
    taxa_desemprego_lag4 = lag(taxa_desemprego, 4),
    taxa_desemprego_lag8 = lag(taxa_desemprego, 8),
    taxa_desemprego_lag12 = lag(taxa_desemprego, 12),
    credit_growth_lag4 = lag(credit_growth_pct, 4)
  ) %>%
  ungroup()

pdata <- pdata.frame(painel, index = c("uf", "periodo"))
modelo_lag4 <- plm(default_pct ~ credit_growth_lag4 + taxa_desemprego_lag4 + dummy_covid, data = pdata, model = "within")
modelo_lag8 <- plm(default_pct ~ credit_growth_lag4 + taxa_desemprego_lag8 + dummy_covid, data = pdata, model = "within")
modelo_lag12 <- plm(default_pct ~ credit_growth_lag4 + taxa_desemprego_lag12 + dummy_covid, data = pdata, model = "within")

get_se <- function(modelo, tipo = c("classic", "robust", "cluster")) {
  tipo <- match.arg(tipo)
  if (tipo == "classic") {
    se <- summary(modelo)$coefficients[, "Std. Error"]
  } else if (tipo == "robust") {
    se <- sqrt(diag(vcovHC(modelo, type = "HC1")))
  } else if (tipo == "cluster") {
    se <- sqrt(diag(vcovHC(modelo, type = "HC1", cluster = "group")))
  }
  as.numeric(se)
}

todos_modelos <- list(modelo_lag4, modelo_lag8, modelo_lag12)
todos_se <- lapply(todos_modelos, function(m) get_se(m, "cluster"))


# Gerar tabela em html

nomes_modelos <- c(
  "Lag4 Desemprego",
  "Lag8 Desemprego",
  "Lag12 Desemprego"
)

stargazer(
  todos_modelos,
  type = "html",
  se = todos_se,
  title = "Modelos com Defasagens em Crédito e Desemprego",
  column.labels = nomes_modelos,
  model.names = FALSE,
  keep.stat = c("n", "rsq", "adj.rsq", "f"),
  out = "modelos_defasagem.html"
)
