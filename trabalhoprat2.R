unlink("C:/Users/Dell/AppData/Local/R/win-library/4.4/00LOCK", recursive = TRUE)
install.packages("curl")


remotes::install_github(
  "rfsaldanha/microdatasus",
  ref = "dev"
)

library(microdatasus)
library(tidyverse)

# Extração de dados do SUS (2000-2024)
# Rodar em blocos

dados_brutos1 <- fetch_datasus(
  year_start = 2001,
  year_end = 2005,
  uf = "all",
  vars = c(
    "DTOBITO",
    "IDADE",
    "SEXO",
    "CODMUNRES",
    "CAUSABAS"
  ),
  information_system = "SIM-DO",
  stop_on_error = TRUE
)


sim1 <- process_sim(dados_brutos1)

sim_total <- bind_rows(sim, sim1)

# Seleção dos acidentes por automóveis

library(dplyr)
library(stringr)

automoveis <- sim_total %>%
  filter(
    str_sub(CAUSABAS, 1, 3) %in%
      c(
        "V40", "V41", "V42", "V43", "V44",
        "V45", "V46", "V47", "V48", "V49"
      )
  )

automoveis0 = bind_rows(automoveis, automoveis1, automoveis2, automoveis3)

# Tratamento das Idades
# Idades de 1 a 99 anos
automoveis0 = automoveis0 |>
  mutate(
    Idade = ifelse(IDADE <= 499 & IDADE >= 401, substr(IDADE, 2, 3), IDADE)
  )

# Idades com mais de 100 anos
automoveis0$Idade = as.numeric(automoveis0$Idade)

automoveis0 = automoveis0 |>
  mutate(
    Idade = ifelse(Idade >= 500, Idade-400, Idade)
  )

# Idade menor que 1 ano
automoveis0 = automoveis0 |>
  mutate(
    Idade = ifelse(IDADE <= 311, "<5 anos", Idade)
  )


# Dividir faixas quinquenais de idade

automoveis0 = automoveis0 |>
  mutate(Faixa_etaria = case_when(
    Idade %in% c(0:4) ~ "<5 anos",
    Idade %in% c(5:9) ~ "5 a 9 anos",
    Idade %in% c(10:14) ~ "10 a 14 anos",
    Idade %in% c(15:19) ~ "15 a 19 anos",
    Idade %in% c(20:24) ~ "20 a 24 anos",
    Idade %in% c(25:29) ~ "25 a 29 anos",
    Idade %in% c(30:34) ~ "30 a 34 anos",
    Idade %in% c(35:39) ~ "35 a 39 anos",
    Idade %in% c(40:44) ~ "40 a 44 anos",
    Idade %in% c(45:49) ~ "45 a 49 anos",
    Idade %in% c(50:54) ~ "50 a 54 anos",
    Idade %in% c(55:59) ~ "55 a 59 anos",
    Idade %in% c(60:64) ~ "60 a 64 anos",
    Idade %in% c(65:69) ~ "65 a 69 anos",
    Idade %in% c(70:74) ~ "70 a 74 anos",
    Idade %in% c(75:79) ~ "75 a 79 anos",
    Idade %in% c(80:115) ~ "80 anos ou mais")
  )

# Idade menor que 1 ano
automoveis0 = automoveis0 |>
  mutate(
    Faixa_etaria = ifelse(IDADE <= 311, "<5 anos", Faixa_etaria)
  )

automoveis0 = automoveis0 |>
  mutate(
    Faixa_etaria = ifelse(is.na(IDADE), "Desconhecido", Faixa_etaria)
  )

# Ano 
automoveis0_1 = automoveis0 |>
  mutate(
    Ano = substr(DTOBITO, 1, 4)
  )



# Divisões Geográficas
automoveis0_2 = automoveis0_1 |>
  mutate(
    Brasil = 0,
    Regiao = substr(CODMUNRES, 1, 1),
    UF = substr(CODMUNRES, 1, 2)
  )


# Agrupamento
automoveis0_2$Faixa_etaria <- factor(
  automoveis0_2$Faixa_etaria,
  levels = c(
    "<5 anos",
    "5 a 9 anos",
    "10 a 14 anos",
    "15 a 19 anos",
    "20 a 24 anos",
    "25 a 29 anos",
    "30 a 34 anos",
    "35 a 39 anos",
    "40 a 44 anos",
    "45 a 49 anos",
    "50 a 54 anos",
    "55 a 59 anos",
    "60 a 64 anos",
    "65 a 69 anos",
    "70 a 74 anos",
    "75 a 79 anos",
    "80 anos ou mais",
    "Desconhecido"
  )
)

# Tabela Brasil

automoveis0_0 = automoveis0_2 |>
  mutate(
    Ano = ifelse(is.na(Ano), 2000, Ano)
  )

automoveis_brasil = automoveis0_0 |>
  mutate(
    Cod_local = 0,
    Nome_local = "Brasil"
  )

tabela_brasil <- automoveis_brasil |>
  count(Ano, Cod_local, Nome_local, SEXO, Faixa_etaria) |>
  complete(
    Ano,
    Cod_local,
    Nome_local,
    SEXO = c("F", "M"), 
    Faixa_etaria = levels(Faixa_etaria), 
    fill = list(n = 0)
  ) |>
  group_by(Ano, Cod_local, Nome_local, Faixa_etaria) |>
  group_modify(~ {
    total_sexo <- sum(.x$n)
    
    .x |>
      #mutate(sexo = as.character(sexo)) %>%
      filter(!SEXO == "I") |>
      add_row(SEXO = "Total", n = total_sexo)
  }) |>
  group_by(Ano, Cod_local, Nome_local, SEXO) |>
  group_modify(~ {
    total_faixa <- sum(.x$n)
    
    .x |>
      #mutate(Faixa_etaria = as.character(faixa_etaria)) %>%
      filter(!Faixa_etaria == "Desconhecido") |>
      add_row(Faixa_etaria = "Total", n = total_faixa)
  }) |>
  ungroup()


tabela_brasil$Faixa_etaria <- factor(
  tabela_brasil$Faixa_etaria,
  levels = c(
    "<5 anos",
    "5 a 9 anos",
    "10 a 14 anos",
    "15 a 19 anos",
    "20 a 24 anos",
    "25 a 29 anos",
    "30 a 34 anos",
    "35 a 39 anos",
    "40 a 44 anos",
    "45 a 49 anos",
    "50 a 54 anos",
    "55 a 59 anos",
    "60 a 64 anos",
    "65 a 69 anos",
    "70 a 74 anos",
    "75 a 79 anos",
    "80 anos ou mais",
    "Total"
  )
)

tabela_brasil = tabela_brasil |>
  arrange(Ano, SEXO, Faixa_etaria)
  
# Tabela por Região

automoveis_regiao = automoveis0_0 |>
  mutate(
    Cod_local = substr(CODMUNRES, 1, 1),
    Nome_local = case_when(
      Cod_local == 1 ~ "Norte",
      Cod_local == 2 ~ "Nordeste",
      Cod_local == 3 ~ "Sudeste",
      Cod_local == 4 ~ "Sul",
      Cod_local == 5 ~ "Centro-Oeste"
    )
  )

tabela_regiao <- automoveis_regiao |>
  count(Ano, Cod_local, Nome_local, SEXO, Faixa_etaria) |>
  complete(
    Ano, 
    nesting(Cod_local, Nome_local),
    SEXO = c("F", "M"), 
    Faixa_etaria = levels(Faixa_etaria), 
    fill = list(n = 0)
  ) |>
  group_by(Ano, Cod_local, Nome_local, Faixa_etaria) |>
  group_modify(~ {
    total_sexo <- sum(.x$n)
    
    .x |>
      #mutate(sexo = as.character(sexo)) %>%
      filter(!SEXO == "I") |>
      add_row(SEXO = "Total", n = total_sexo)
  }) |>
  group_by(Ano, Cod_local, Nome_local, SEXO) |>
  group_modify(~ {
    total_faixa <- sum(.x$n)
    
    .x |>
      #mutate(Faixa_etaria = as.character(faixa_etaria)) %>%
      filter(!Faixa_etaria == "Desconhecido") |>
      add_row(Faixa_etaria = "Total", n = total_faixa)
  }) |>
  ungroup()


tabela_regiao$Faixa_etaria <- factor(
  tabela_regiao$Faixa_etaria,
  levels = c(
    "<5 anos",
    "5 a 9 anos",
    "10 a 14 anos",
    "15 a 19 anos",
    "20 a 24 anos",
    "25 a 29 anos",
    "30 a 34 anos",
    "35 a 39 anos",
    "40 a 44 anos",
    "45 a 49 anos",
    "50 a 54 anos",
    "55 a 59 anos",
    "60 a 64 anos",
    "65 a 69 anos",
    "70 a 74 anos",
    "75 a 79 anos",
    "80 anos ou mais",
    "Total"
  )
)

tabela_regiao = tabela_regiao |>
  arrange(Ano, Cod_local, Nome_local, SEXO, Faixa_etaria)

# Tabela por UF

automoveis_uf = automoveis0_0 |>
  mutate(
    Cod_local = substr(CODMUNRES, 1, 2),
    Nome_local = munResUf
    )


tabela_uf <- automoveis_uf |>
  count(Ano, Cod_local, Nome_local, SEXO, Faixa_etaria) |>
  complete(
    Ano, 
    nesting(Cod_local, Nome_local),
    SEXO = c("F", "M"), 
    Faixa_etaria = levels(Faixa_etaria), 
    fill = list(n = 0)
  ) |>
  group_by(Ano, Cod_local, Nome_local, Faixa_etaria) |>
  group_modify(~ {
    total_sexo <- sum(.x$n)
    
    .x |>
      #mutate(sexo = as.character(sexo)) %>%
      filter(!SEXO == "I") |>
      add_row(SEXO = "Total", n = total_sexo)
  }) |>
  group_by(Ano, Cod_local, Nome_local, SEXO) |>
  group_modify(~ {
    total_faixa <- sum(.x$n)
    
    .x |>
      #mutate(Faixa_etaria = as.character(faixa_etaria)) %>%
      filter(!Faixa_etaria == "Desconhecido") |>
      add_row(Faixa_etaria = "Total", n = total_faixa)
  }) |>
  ungroup()


tabela_uf$Faixa_etaria <- factor(
  tabela_uf$Faixa_etaria,
  levels = c(
    "<5 anos",
    "5 a 9 anos",
    "10 a 14 anos",
    "15 a 19 anos",
    "20 a 24 anos",
    "25 a 29 anos",
    "30 a 34 anos",
    "35 a 39 anos",
    "40 a 44 anos",
    "45 a 49 anos",
    "50 a 54 anos",
    "55 a 59 anos",
    "60 a 64 anos",
    "65 a 69 anos",
    "70 a 74 anos",
    "75 a 79 anos",
    "80 anos ou mais",
    "Total"
  )
)

tabela_uf = tabela_uf |>
  arrange(Ano, Cod_local, Nome_local, SEXO, Faixa_etaria)

# Tabela por municipio do RJ

automoveis_rj = automoveis0_0 |>
  mutate(
    Cod_local = CODMUNRES,
    Nome_local = munResNome
  ) |>
  filter(UF == 33)


tabela_rj <- automoveis_rj |>
  count(Ano, Cod_local, Nome_local, SEXO, Faixa_etaria) |>
  complete(
    Ano, 
    nesting(Cod_local, Nome_local),
    SEXO = c("F", "M"), 
    Faixa_etaria = levels(Faixa_etaria), 
    fill = list(n = 0)
  ) |>
  group_by(Ano, Cod_local, Nome_local, Faixa_etaria) |>
  group_modify(~ {
    total_sexo <- sum(.x$n)
    
    .x |>
      #mutate(sexo = as.character(sexo)) %>%
      filter(!SEXO == "I") |>
      add_row(SEXO = "Total", n = total_sexo)
  }) |>
  group_by(Ano, Cod_local, Nome_local, SEXO) |>
  group_modify(~ {
    total_faixa <- sum(.x$n)
    
    .x |>
      #mutate(Faixa_etaria = as.character(faixa_etaria)) %>%
      filter(!Faixa_etaria == "Desconhecido") |>
      add_row(Faixa_etaria = "Total", n = total_faixa)
  }) |>
  ungroup() |>
  filter(Faixa_etaria == "Total") 

tabela_rj = tabela_rj |>
  filter(!Cod_local == 330000)


# Juntar tabelas
tabela_brasil$Cod_local = as.character(tabela_brasil$Cod_local)

tabela_grande = bind_rows(tabela_brasil, tabela_regiao, tabela_uf, tabela_rj)

writexl::write_xlsx(tabela_grande, "tabela_grande.xlsx")

tabela_grande = tabela_grande |>
  rename(
    Sexo = SEXO,
    Obitos = n
  )

# Brpop - estimativas populacionais

install.packages("brpop")

library(brpop)

pop <- mun_sex_pop(
  source = "datasus2024"
)

pop = pop |>
  rename(
    Cod_local = code_muni,
    Ano = year,
    Faixa_etaria = age_group,
    Populacao = pop,
    Sexo = sex
  )

pop_0 = pop |>
  mutate(
    Cod_local = substr(Cod_local, 1, 6),
    Faixa_etaria = case_when(
      Faixa_etaria == "From 0 to 4 years" ~ "<5 anos",
      Faixa_etaria == "From 5 to 9 years" ~ "5 a 9 anos",
      Faixa_etaria == "From 10 to 14 years" ~ "10 a 14 anos",
      Faixa_etaria == "From 15 to 19 years" ~ "15 a 19 anos",
      Faixa_etaria == "From 20 to 24 years" ~ "20 a 24 anos",
      Faixa_etaria == "From 25 to 29 years" ~ "25 a 29 anos",
      Faixa_etaria == "From 30 to 34 years" ~ "30 a 34 anos",
      Faixa_etaria == "From 35 to 39 years" ~ "35 a 39 anos",
      Faixa_etaria == "From 40 to 44 years" ~ "40 a 44 anos",
      Faixa_etaria == "From 45 to 49 years" ~ "45 a 49 anos",
      Faixa_etaria == "From 50 to 54 years" ~ "50 a 54 anos",
      Faixa_etaria == "From 55 to 59 years" ~ "55 a 59 anos",
      Faixa_etaria == "From 60 to 64 years" ~ "60 a 64 anos",
      Faixa_etaria == "From 65 to 69 years" ~ "65 a 69 anos",
      Faixa_etaria == "From 70 to 74 years" ~ "70 a 74 anos",
      Faixa_etaria == "From 75 to 79 years" ~ "75 a 79 anos",
      Faixa_etaria == "From 80 years or more" ~ "80 anos ou mais",
      Faixa_etaria == "Total" ~ "Total"),
    Sexo = case_when(
      Sexo == "Male" ~ "M",
      Sexo == "Female" ~ "F"
    )
  )

# Por Brasil

pop_1 = pop_0 |>
  mutate(
    Cod_local = 0
  )

faixas_validas <- pop_1 |>
  pull(Faixa_etaria) |>
  as.character() |>
  unique() |>
  na.omit()


pop_brasil <- pop_1 |>
  group_by(Ano, Cod_local, Sexo, Faixa_etaria) |>
  summarise(n = sum(Populacao, na.rm = TRUE), 
            .groups = "drop") |>
  complete(
    Ano,
    Cod_local,
    Sexo = c("F", "M"), 
    Faixa_etaria = levels(Faixa_etaria), 
    fill = list(n = 0)
  ) |>
  group_by(Ano, Cod_local, Faixa_etaria) |>
  group_modify(~ {
    total_sexo <- sum(.x$n)
    
    .x |>
      add_row(Sexo = "Total", n = total_sexo)
  }) |>
  ungroup()

pop_brasil$Faixa_etaria <- factor(
  pop_brasil$Faixa_etaria,
  levels = c(
    "<5 anos",
    "5 a 9 anos",
    "10 a 14 anos",
    "15 a 19 anos",
    "20 a 24 anos",
    "25 a 29 anos",
    "30 a 34 anos",
    "35 a 39 anos",
    "40 a 44 anos",
    "45 a 49 anos",
    "50 a 54 anos",
    "55 a 59 anos",
    "60 a 64 anos",
    "65 a 69 anos",
    "70 a 74 anos",
    "75 a 79 anos",
    "80 anos ou mais",
    "Total"
  )
)

pop_brasil = pop_brasil |>
  arrange(Ano, Sexo, Faixa_etaria)

# Por Região

pop_2 = pop_0 |>
  mutate(
    Cod_local = substr(Cod_local, 1, 1)
  )

pop_regiao <- pop_2 |>
  group_by(Ano, Cod_local, Sexo, Faixa_etaria) |>
  summarise(n = sum(Populacao, na.rm = TRUE), 
            .groups = "drop") |>
  complete(
    Ano,
    Cod_local = levels(Cod_local),
    Sexo = c("F", "M"), 
    Faixa_etaria = levels(Faixa_etaria), 
    fill = list(n = 0)
  ) |>
  group_by(Ano, Cod_local, Faixa_etaria) |>
  group_modify(~ {
    total_sexo <- sum(.x$n)
    
    .x |>
      add_row(Sexo = "Total", n = total_sexo)
  }) |>
  ungroup()

pop_regiao$Faixa_etaria <- factor(
  pop_regiao$Faixa_etaria,
  levels = c(
    "<5 anos",
    "5 a 9 anos",
    "10 a 14 anos",
    "15 a 19 anos",
    "20 a 24 anos",
    "25 a 29 anos",
    "30 a 34 anos",
    "35 a 39 anos",
    "40 a 44 anos",
    "45 a 49 anos",
    "50 a 54 anos",
    "55 a 59 anos",
    "60 a 64 anos",
    "65 a 69 anos",
    "70 a 74 anos",
    "75 a 79 anos",
    "80 anos ou mais",
    "Total"
  )
)

pop_regiao = pop_regiao |>
  arrange(Ano, Cod_local, Sexo, Faixa_etaria)

# Por UF

pop_3 = pop_0 |>
  mutate(
    Cod_local = substr(Cod_local, 1, 2)
  )

pop_uf <- pop_3 |>
  group_by(Ano, Cod_local, Sexo, Faixa_etaria) |>
  summarise(n = sum(Populacao, na.rm = TRUE), 
            .groups = "drop") |>
  complete(
    Ano,
    Cod_local = levels(Cod_local),
    Sexo = c("F", "M"), 
    Faixa_etaria = levels(Faixa_etaria), 
    fill = list(n = 0)
  ) |>
  group_by(Ano, Cod_local, Faixa_etaria) |>
  group_modify(~ {
    total_sexo <- sum(.x$n)
    
    .x |>
      add_row(Sexo = "Total", n = total_sexo)
  }) |>
  ungroup()

pop_uf$Faixa_etaria <- factor(
  pop_uf$Faixa_etaria,
  levels = c(
    "<5 anos",
    "5 a 9 anos",
    "10 a 14 anos",
    "15 a 19 anos",
    "20 a 24 anos",
    "25 a 29 anos",
    "30 a 34 anos",
    "35 a 39 anos",
    "40 a 44 anos",
    "45 a 49 anos",
    "50 a 54 anos",
    "55 a 59 anos",
    "60 a 64 anos",
    "65 a 69 anos",
    "70 a 74 anos",
    "75 a 79 anos",
    "80 anos ou mais",
    "Total"
  )
)

pop_uf = pop_uf |>
  arrange(Ano, Cod_local, Sexo, Faixa_etaria)

# Por municipio do RJ

pop_4 = pop_0 |>
  mutate(
    UF = substr(Cod_local, 1, 2)
  ) |>
  filter(UF == 33)

pop_rj <- pop_4 |>
  group_by(Ano, Cod_local, Sexo, Faixa_etaria) |>
  summarise(n = sum(Populacao, na.rm = TRUE), 
            .groups = "drop") |>
  complete(
    Ano,
    Cod_local = levels(Cod_local),
    Sexo = c("F", "M"), 
    Faixa_etaria = levels(Faixa_etaria), 
    fill = list(n = 0)
  ) |>
  group_by(Ano, Cod_local, Faixa_etaria) |>
  group_modify(~ {
    total_sexo <- sum(.x$n)
    
    .x |>
      add_row(Sexo = "Total", n = total_sexo)
  }) |>
  ungroup() |>
  filter(Faixa_etaria == "Total")

pop_rj$Faixa_etaria <- factor(
  pop_rj$Faixa_etaria,
  levels = c(
    "<5 anos",
    "5 a 9 anos",
    "10 a 14 anos",
    "15 a 19 anos",
    "20 a 24 anos",
    "25 a 29 anos",
    "30 a 34 anos",
    "35 a 39 anos",
    "40 a 44 anos",
    "45 a 49 anos",
    "50 a 54 anos",
    "55 a 59 anos",
    "60 a 64 anos",
    "65 a 69 anos",
    "70 a 74 anos",
    "75 a 79 anos",
    "80 anos ou mais",
    "Total"
  )
)

pop_rj = pop_rj |>
  arrange(Ano, Cod_local, Sexo, Faixa_etaria)

# Juntar tabelas
pop_brasil$Cod_local = as.character(pop_brasil$Cod_local)

tabela_pop = bind_rows(pop_brasil, pop_regiao, pop_uf, pop_rj)

tabela_pop = tabela_pop |>
  rename(
    Populacao = n
  )

# Juntar tabelas de obitos e de população
tabela_pop$Ano = as.character(tabela_pop$Ano)

base_dados = left_join(tabela_grande, tabela_pop, 
                       by= c("Ano", "Cod_local", "Sexo", "Faixa_etaria"))

base_final = base_dados |>
  mutate(
    Taxa_mortalidade = (Obitos*100000)/Populacao
  )

writexl::write_xlsx(base_final, "projetoII.xlsx")


# Salvar em parquet

install.packages("arrow")
library(arrow)

write_parquet(
  base_final,
  "projeto_II.parquet"
)  
