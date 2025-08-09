##### MESTRADO EM ECONOMIA #####
### TRABALHO FINAL - ESTATÍSTICA ###

#install.packages("skimr")
#install.packages("knitr")
#install.packages("kableExtra")
library(skimr)
library(tidyverse)
library(car)
library(knitr)
library(kableExtra)
library(gt)
library(scales)

# Leitura dos Dados

df_2024 <- read.csv('/Users/matschualtz/Downloads/SCR_DATA/2024/SCR2024.csv')
 <- read.csv('/Users/matschualtz/Downloads/SCR_DATA/2023/SCR2023.csv')

total_carteira_2024 <- sum(df_2024$carteira_ativa) 
total_carteira_2023 <- sum(df_2023$carteira_ativa)

total_carteira_2024 + total_carteira_2023

df_2024 <- df_2024 %>% select(-data_base,-tcb,-sr,-cnae_secao,-cnae_subclasse,-origem,-indexador,-ocupacao)
df_2023 <- df_2023 %>% select(-data_base,-tcb,-sr,-cnae_secao,-cnae_subclasse,-origem,-indexador,-ocupacao)

df_2023$Taxa_Inadimplencia <- (df_2023$carteira_inadimplida_arrastada / df_2023$carteira_ativa) 
df_2023$Taxa_Ativo_Problematico <- (df_2023$ativo_problematico / df_2023$carteira_ativa) 
df_2024$Taxa_Inadimplencia <- (df_2024$carteira_inadimplida_arrastada / df_2024$carteira_ativa) 
df_2024$Taxa_Ativo_Problematico <- (df_2024$ativo_problematico / df_2024$carteira_ativa) 

df_final <- rbind(df_2023, df_2024)

# Análise Descritiva

##Comparação entre PF e PJ

ed_pf_pj <- df_2024 %>%
  group_by(cliente) %>%
  summarise(
    Media_Inadimplencia = mean(Taxa_Inadimplencia, na.rm = TRUE),
    Mediana_Inadimplencia = median(Taxa_Inadimplencia, na.rm = TRUE),
    DP_Inadimplencia = sd(Taxa_Inadimplencia, na.rm = TRUE),
    Min_Inadimplencia = min(Taxa_Inadimplencia, na.rm = TRUE),
    Max_Inadimplencia = max(Taxa_Inadimplencia, na.rm = TRUE),
    Media_AtivosProblematicos = mean(Taxa_Ativo_Problematico, na.rm = TRUE),
    Mediana_AtivosProblematicos = median(Taxa_Ativo_Problematico, na.rm = TRUE),
    DP_AtivosProblematicos = sd(Taxa_Ativo_Problematico, na.rm = TRUE),
    Min_AtivosProblematicos = min(Taxa_Ativo_Problematico, na.rm = TRUE),
    Max_AtivosProblematicos = max(Taxa_Ativo_Problematico, na.rm = TRUE),
    N = n() 
  )

print(ed_pf_pj)

ggplot(df_2024, aes(x = cliente, y = Taxa_Inadimplencia, fill = cliente)) +
  geom_boxplot(outlier.shape = NA) +
  labs(
    title = "Distribuição da Taxa de Inadimplência por Tipo de Cliente",
    x = "Tipo de Cliente",
    y = "Taxa de Inadimplência"
  ) +
  theme_minimal() + 
  scale_y_continuous(labels = scales::percent) + 
  theme(legend.position = "none") 

ggplot(df_2024, aes(x = cliente, y = Taxa_Ativo_Problematico, fill = cliente)) +
  geom_boxplot(outlier.shape = NA) +
  labs(
    title = "Distribuição da Taxa de Ativo Problemático por Tipo de Cliente",
    x = "Tipo de Cliente",
    y = "Taxa de Ativo Problemático"
  ) +
  theme_minimal() + 
  scale_y_continuous(labels = scales::percent) + 
  theme(legend.position = "none") 




#Ao análisar as estatísticas descritivas e o gráfico de boxplot da taxa de inadimplência e da taxa de ativo problemático
#para clientes PF e PJ, é possível notar uma média maior, e uma variabilidade maior para clientes PF, o que corrobora com a preocupação 
#do BC sobre a alta de apetite a risco das instituições sobre esse tipo de cliente. Fazer teste de hipóteses para 
#confirmar.



##Comparação sobre modalidade de crédito PF


df_pf <- df_2024 %>% 
  filter(cliente == 'PF')


ed_pf_modalidade <- df_pf %>%
  group_by(modalidade) %>%
  summarise(
    Media_Inadimplencia = mean(Taxa_Inadimplencia, na.rm = TRUE),
    Mediana_Inadimplencia = median(Taxa_Inadimplencia, na.rm = TRUE),
    DP_Inadimplencia = sd(Taxa_Inadimplencia, na.rm = TRUE),
    Min_Inadimplencia = min(Taxa_Inadimplencia, na.rm = TRUE),
    Max_Inadimplencia = max(Taxa_Inadimplencia, na.rm = TRUE),
    Media_AtivosProblematicos = mean(Taxa_Ativo_Problematico, na.rm = TRUE),
    Mediana_AtivosProblematicos = median(Taxa_Ativo_Problematico, na.rm = TRUE),
    DP_AtivosProblematicos = sd(Taxa_Ativo_Problematico, na.rm = TRUE),
    Min_AtivosProblematicos = min(Taxa_Ativo_Problematico, na.rm = TRUE),
    Max_AtivosProblematicos = max(Taxa_Ativo_Problematico, na.rm = TRUE),
    N = n() 
  )

print(ed_pf_modalidade)

ggplot(df_pf, aes(x = modalidade, y = Taxa_Inadimplencia, fill = cliente)) +
  geom_boxplot(outlier.shape = NA) +
  labs(
    title = "Distribuição da Taxa de Inadimplência por Modalidade de Crédito - PF",
    x = "Modalidade de Crédito",
    y = "Taxa de Inadimplência"
  ) +
  theme_minimal() + 
  scale_y_continuous(labels = scales::percent) + 
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(df_pf, aes(x = modalidade, y = Taxa_Ativo_Problematico, fill = cliente)) +
  geom_boxplot(outlier.shape = NA) +
  labs(
    title = "Distribuição da Taxa de Ativo Problemático por Modalidade de Crédito - PF",
    x = "Modalidade de Crédito",
    y = "Taxa de Ativo Problemático"
  ) +
  theme_minimal() + 
  scale_y_continuous(labels = scales::percent) + 
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))

## Qual modalidade de crédito teve mais carteira ativa em 2024? 

df_total_carteira_ativa <- df_pf %>%
  group_by(modalidade) %>%
  summarise(
    Total_Carteira_Ativa = sum(carteira_ativa, na.rm = TRUE)
  ) %>%
  arrange(desc(Total_Carteira_Ativa)) 

ggplot(df_total_carteira_ativa, aes(x = fct_reorder(modalidade, Total_Carteira_Ativa, .desc = TRUE),
                                    y = Total_Carteira_Ativa)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Total de Carteira Ativa por Modalidade de Crédito - PF",
    x = "Modalidade de Crédito",
    y = "Total de Carteira Ativa (R$)"
  ) +
  theme_minimal() +
  scale_y_continuous(labels = scales::dollar_format(prefix = "R$")) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    plot.title = element_text(hjust = 0.5)
  )

# Houve aumento no financiamento em 2024 em razao de 2023?


df_2024_Modalidade <- df_2024 %>% 
  filter(cliente == 'PF') %>% 
  filter(modalidade == 'PF - Veículos')

df_2024_Modalidade$ano <- 2024

df_2023_Modalidade <- df_2023 %>% 
  filter(cliente == 'PF') %>% 
  filter(modalidade == 'PF - Veículos')

df_2023_Modalidade$ano <- 2023

df_veiculos <- rbind(df_2023_Modalidade, df_2024_Modalidade)
df_veiculos$ano <- as.factor(df_veiculos$ano)


ggplot(df_veiculos, aes(x = ano, y = carteira_ativa, fill = ano)) +
  geom_boxplot(outlier.shape = NA) +
  labs(
    title = "Distribuição da Carteira Ativa de Financiamento de Veículos por Ano",
    x = "Ano",
    y = "Carteira Ativa de Financiamento de Veículos"
  ) +
  theme_minimal() + 
  scale_y_continuous(
    trans = "log10", 
    labels = scales::dollar 
  ) + 
  theme(legend.position = "none") 



#Através da análise descritiva e gráfica foi possível notar que as modalidades que apresentam maior risco são 
#os produtos sem garantias (cartões, emprestimos sem consignação em folha...)






##Comparação de Porte/Rendimento de PF com o endividamento

df_pf$porte <- as.factor(df_pf$porte)

df_pf$porte <- factor(
  df_pf$porte,
  levels = c(
    "PF - Sem rendimento                          ",
    "PF - Até 1 salário mínimo                    ",
    "PF - Mais de 1 a 2 salários mínimos          ",
    "PF - Mais de 2 a 3 salários mínimos          ",
    "PF - Mais de 3 a 5 salários mínimos          ",
    "PF - Mais de 5 a 10 salários mínimos         ",
    "PF - Mais de 10 a 20 salários mínimos        ",
    "PF - Acima de 20 salários mínimos            ",
    "PF - Indisponível                            "                       
  ),
  ordered = TRUE
)

#levels(df_pf$porte)

ed_pf_porte <- df_pf %>%
  group_by(porte) %>%
  summarise(
    Media_Inadimplencia = mean(Taxa_Inadimplencia, na.rm = TRUE),
    Mediana_Inadimplencia = median(Taxa_Inadimplencia, na.rm = TRUE),
    DP_Inadimplencia = sd(Taxa_Inadimplencia, na.rm = TRUE),
    Min_Inadimplencia = min(Taxa_Inadimplencia, na.rm = TRUE),
    Max_Inadimplencia = max(Taxa_Inadimplencia, na.rm = TRUE),
    Media_AtivosProblematicos = mean(Taxa_Ativo_Problematico, na.rm = TRUE),
    Mediana_AtivosProblematicos = median(Taxa_Ativo_Problematico, na.rm = TRUE),
    DP_AtivosProblematicos = sd(Taxa_Ativo_Problematico, na.rm = TRUE),
    Min_AtivosProblematicos = min(Taxa_Ativo_Problematico, na.rm = TRUE),
    Max_AtivosProblematicos = max(Taxa_Ativo_Problematico, na.rm = TRUE),
    N = n() 
  )

print(ed_pf_porte)

ggplot(df_pf, aes(x = porte, y = Taxa_Inadimplencia, fill = cliente)) +
  geom_boxplot(outlier.shape = NA) +
  labs(
    title = "Distribuição da Taxa de Inadimplência por Porte/Rendimento PF",
    x = "Porte/Rendimento PF",
    y = "Taxa de Inadimplência"
  ) +
  theme_minimal() + 
  scale_y_continuous(labels = scales::percent) + 
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(df_pf, aes(x = porte, y = Taxa_Ativo_Problematico, fill = cliente)) +
  geom_boxplot(outlier.shape = NA) +
  labs(
    title = "Distribuição da Taxa de Ativo Problemático por Porte/Rendimento PF",
    x = "Porte/Rendimento PF",
    y = "Taxa de Ativo Problemático"
  ) +
  theme_minimal() + 
  scale_y_continuous(labels = scales::percent) + 
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))


# Testes de Hipóteses 

## Teste 1 - Houve aumento na média de carteira ativa de financiamento de veículos em 2024?

# H0 (Hipótese Nula): A média da carteira ativa de financiamento de veículos é igual em 2023 e 2024.
# H1 (Hipótese Alternativa): A média da carteira ativa de financiamento de veículos de 2023 é menor da de 2024.

levene_test_resultado <- leveneTest(carteira_ativa ~ ano, data = df_veiculos)
print(levene_test_resultado)

# Com Pvalor abaixo de 5%, existe evidência estatística suficiente para rejeitar a hipóteses 
#de que as variâncias são iguais, por isso o parâmetro var.equal do teste será igual a False

t_test_risco_veiculos <- t.test(carteira_ativa ~ ano, data = df_veiculos, alternative = "less",var.equal = FALSE)

print(t_test_risco_veiculos)

#Há uma evidência estatística muito forte de que a média da carteira_ativa para a modalidade "PF - Veículos" 
#aumentou significativamente de 2023 para 2024. A diferença observada de aproximadamente 
#R$ 4.46 milhões (22.64 milhões - 18.17 milhões) é estatisticamente significativa.

## Teste 2 - O cliente PF oferece em média mais risco do que o cliente PJ?


# H0 (Hipótese Nula): A média da Taxa de Ativo Problemático de PF é igual à de PJ.
# H1 (Hipótese Alternativa): A média da Taxa de Ativo Problemático de PF é maior da de PJ.

levene_test_resultado <- leveneTest(Taxa_Ativo_Problematico ~ cliente, data = df_2024)
print(levene_test_resultado)

# Com Pvalor abaixo de 5%, existe evidência estatística suficiente para rejeitar a hipóteses 
#de que as variâncias são iguais, por isso o parâmetro var.equal do teste será igual a False

t_test_risco_pf_pj <- t.test(Taxa_Ativo_Problematico ~ cliente, data = df_2024, alternative = "greater",var.equal = FALSE)

print(t_test_risco_pf_pj)

#Há uma evidência estatística extremamente forte de que, em 2024, 
#a Taxa de Ativo Problemático média para clientes Pessoa Física (PF) 
#é significativamente maior do que para clientes Pessoa Jurídica (PJ).

## Teste 3 - As médias das taxa de ativos problemáticos são diferentes para as diferentes faixas de renda?


#H0 (Hipótese Nula): As médias de risco são iguais em todas as faixas de renda.
#H1 (Hipótese Alternativa): Pelo menos uma média de risco é diferente das outras faixas de renda.

anova_risco_renda <- aov(Taxa_Ativo_Problematico ~ porte, data = df_pf)

summary(anova_risco_renda)

#Há uma diferença estatisticamente significativa no risco médio (medido pela Taxa_Ativo_Problematico) 
#entre as diferentes faixas de renda dos clientes PF. As faixas de renda impactam o nível de risco.


# Tabela Descritiva 

# Certifique-se de que os pacotes estão carregados
library(dplyr)
library(tidyr) # Para pivot_longer e pivot_wider

# SEU CÓDIGO ORIGINAL PARA CRIAR df_sumario_completo
# df_sumario_completo <- df_final %>%
#   select(carteira_ativa, Taxa_Inadimplencia, Taxa_Ativo_Problematico) %>%
#   summarise(
#     Media_Carteira = mean(carteira_ativa, na.rm = TRUE),
#     Mediana_Carteira = median(carteira_ativa, na.rm = TRUE),
#     DP_Carteira = sd(carteira_ativa, na.rm = TRUE),
#     Min_Carteira = min(carteira_ativa, na.rm = TRUE),
#     Max_Carteira = max(carteira_ativa, na.rm = TRUE),
#     Q1_Carteira = quantile(carteira_ativa, 0.25, na.rm = TRUE),
#     Q3_Carteira = quantile(carteira_ativa, 0.75, na.rm = TRUE),
#     Media_Ativo_Problematico = mean(Taxa_Ativo_Problematico, na.rm = TRUE),
#     Mediana_Ativo_Problematico = median(Taxa_Ativo_Problematico, na.rm = TRUE),
#     DP_Ativo_Problematico = sd(Taxa_Ativo_Problematico, na.rm = TRUE),
#     Min_Ativo_Problematico = min(Taxa_Ativo_Problematico, na.rm = TRUE),
#     Max_Ativo_Problematico = max(Taxa_Ativo_Problematico, na.rm = TRUE),
#     Q1_Ativo_Problematico = quantile(Taxa_Ativo_Problematico, 0.25, na.rm = TRUE),
#     Q3_Ativo_Problematico = quantile(Taxa_Ativo_Problematico, 0.75, na.rm = TRUE),
#     Media_Inadimplencia = mean(Taxa_Inadimplencia, na.rm = TRUE),
#     Mediana_Inadimplencia = median(Taxa_Inadimplencia, na.rm = TRUE),
#     DP_Inadimplencia = sd(Taxa_Inadimplencia, na.rm = TRUE),
#     Min_Inadimplencia = min(Taxa_Inadimplencia, na.rm = TRUE),
#     Max_Inadimplencia = max(Taxa_Inadimplencia, na.rm = TRUE),
#     Q1_Inadimplencia = quantile(Taxa_Inadimplencia, 0.25, na.rm = TRUE),
#     Q3_Inadimplencia = quantile(Taxa_Inadimplencia, 0.75, na.rm = TRUE)
#   )

# ----------------------------------------------------------------------
# CÓDIGO CORRIGIDO E PRONTO PARA PRINT
# ----------------------------------------------------------------------

tabela_para_print_final <- df_sumario_completo %>%
  tidyr::pivot_longer(
    cols = everything(),
    names_to = c("Estatistica", "Variavel"),
    names_pattern = "([A-Za-z0-9]+)_(.*)", # CORREÇÃO AQUI: Adicionado '0-9' para números
    values_to = "Valor"
  ) %>%
  tidyr::pivot_wider(
    names_from = Estatistica,
    values_from = Valor,
    values_fn = mean # Adicionado para garantir que cada célula tenha um único valor
  ) %>%
  mutate(
    Variavel = case_when( # Renomeia a variável para algo mais legível
      Variavel == "Carteira" ~ "Carteira Ativa (R$)",
      Variavel == "Ativo_Problematico" ~ "Taxa Ativo Problemático (%)",
      Variavel == "Inadimplencia" ~ "Taxa Inadimplência (%)",
      TRUE ~ Variavel
    )
  ) %>%
  # Certifique-se de que as colunas Q1 e Q3 existem agora antes de selecioná-las
  select(Variavel, Media, Mediana, DP, Min, Max, Q1, Q3) %>%
  # Arredondar os valores para ter um visual mais limpo para o print
  mutate(across(c(Media, Mediana, DP, Min, Max, Q1, Q3), ~round(., 2))) # Arredonda para 2 casas decimais

# Imprimir a tabela formatada no console
print(tabela_para_print_final)



# Certifique-se de ter os pacotes instalados e carregados
# install.packages("gt")
# install.packages("scales")
# install.packages("webshot2")
# webshot2::install_phantomjs() # Execute esta linha UMA ÚNICA VEZ



tabela_final_mestrado <- tabela_para_print_final %>%
  gt() %>%
  tab_header(
    title = md("**Tabela 1: Sumário Estatístico Descritivo das Variáveis Financeiras**"),
    subtitle = "Medidas de Tendência Central, Dispersão e Posição para Análise de Risco de Crédito"
  ) %>%
  cols_label(
    Variavel = "Variável Analisada",
    Media = "Média",
    Mediana = "Mediana",
    DP = "Desvio Padrão",
    Min = "Mínimo",
    Max = "Máximo",
    Q1 = "1º Quartil",
    Q3 = "3º Quartil"
  ) %>%
  fmt_currency(
    columns = c(Media, Mediana, DP, Min, Max, Q1, Q3),
    rows = Variavel == "Carteira Ativa (R$)",
    currency = "BRL",
    sep_mark = ".",
    dec_mark = ",",
    suffix = TRUE,
    decimals = 0
  ) %>%
  fmt_percent(
    columns = c(Media, Mediana, DP, Min, Max, Q1, Q3),
    rows = Variavel %in% c("Taxa Ativo Problemático (%)", "Taxa Inadimplência (%)"),
    decimals = 2 # AQUI ESTÁ A CORREÇÃO: Removido 'accuracy = 0.01'
  ) %>%
  cols_align(
    align = "left",
    columns = Variavel
  ) %>%
  cols_align(
    align = "center",
    columns = c(Media, Mediana, DP, Min, Max, Q1, Q3)
  ) %>%
  tab_options(
    table.border.top.color = "lightgray",
    table.border.bottom.color = "lightgray",
    column_labels.border.bottom.color = "lightgray",
    column_labels.border.bottom.width = 2,
    data_row.padding = px(7),
    table.font.size = px(16),
    heading.background.color = "lightgray"
  ) %>%
  # AQUI ESTÁ A CORREÇÃO ANTERIOR: Removido 'add_col_labels = TRUE'
  opt_stylize(style = 6, color = "blue")

# Exibir a tabela
tabela_final_mestrado

gtsave(tabela_final_mestrado, "sumario_estatistico_mestrado.png", expand = 10)
