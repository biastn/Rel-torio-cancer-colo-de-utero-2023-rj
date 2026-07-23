# =====================================================================
# Mortalidade por Câncer de Colo do Útero (CID C53)
# Parte 1: Download e Processamento de Dados - Rio de Janeiro (2020-2023)
# =====================================================================


install.packages("remotes")
library(remotes)

remotes::install_github("rfsaldanha/microdatasus")

library(microdatasus)

install.packages("dplyr")

# Carregar pacotes necessários
library(microdatasus)
library(dplyr)

install.packages("SpatialEpi")
install.packages("sf")
install.packages("spdep")
install.packages("mapview")
install.packages("RColorBrewer")
install.packages("leafpop")
install.packages("leafsync")
install.packages("htmlwidgets")

remove.packages("INLA")
remove.packages("fmesher")

library(SpatialEpi)
library(sf)
library(dplyr)
library(spdep)
library(mapview)
library(RColorBrewer)
library(leafpop)
library(leafsync)
library(htmlwidgets)
library(INLA)




#===================================
#instalando o inla
#===================================


install.packages("C:/Users/Talita/Downloads/INLA_24.12.11.zip", repos = NULL, type = "win.binary")

install.packages("fmesher")

library(INLA)

install.packages("stringr")
library(stringr)

###geobr

install.packages("geobr")
library(geobr)

rj_municipios <- geobr::read_municipality(code_muni = "RJ", year = 2023)


class(rj_municipios$cod_mun_sim)
class(colo_utero_rj$CODMUNOCOR)

rj_municipios <- rj_municipios %>%
  mutate(
    cod_mun_sim = str_sub(as.character(code_muni), 1, 6)
  )

rj_municipios <- rj_municipios %>%
  mutate(
    cod_muni_sim = substr(as.character(code_muni), 1, nchar(as.character(code_muni)) - 1)
  )

municipios_com_obito <- colo_utero_rj %>%
  distinct(CODMUNOCOR) %>%
  rename(cod_muni_sim = CODMUNOCOR)

municipios_com_obito <- colo_utero_rj %>%
  distinct(CODMUNOCOR) %>%
  mutate(
    cod_muni_sim = as.character(CODMUNOCOR),
    obito_colo_utero = 1
  ) %>%
  select(cod_muni_sim, obito_colo_utero)

rj_municipios <- rj_municipios %>%
  mutate(
    cod_muni_sim = as.character(cod_muni_sim)
  )

rj_municipios <- rj_municipios %>%
  left_join(municipios_com_obito, by = "cod_muni_sim") %>%
  mutate(
    obito_colo_utero = ifelse(is.na(obito_colo_utero), 0, obito_colo_utero)
  )

rj_municipios %>%
  count(obito_colo_utero)


rj_municipios %>%
  count(cod_muni_sim) %>%
  print(n = Inf)

library(haven)

write_sav(
  colo_utero_rj,
  "C:/Users/Talita/Documents/Doutorado/Disciplinas/Modelos/Atividade7/colo_utero_rj.sav"
)



############
#OBTEMOS A BASE DE POPULAÇÃO RJ COM BASE CENSO 2022 USANDO O SITE DO SIDRA
#https://sidra.ibge.gov.br/tabela/9514. A PARTIR DISSO, SUBIMOS O CSV


## juntando a variavel de populacao que obtivemos no censo 2022 para minha base rj_municipios

base_CENSO2022 <- read.csv("C:/Users/Talita/Documents/Doutorado/Disciplinas/Modelos/Atividade7/populacao_2022_mulheres_RJ.csv")

library(dplyr)

base_CENSO2022 <- base_CENSO2022 %>%
  mutate(
    cod_muni_sim = cod_muni
  )

rj_municipios <- rj_municipios %>%
  mutate(cod_muni_sim = as.character(cod_muni_sim))

base_CENSO2022 <- base_CENSO2022 %>%
  mutate(cod_muni_sim = as.character(cod_muni_sim))

pop_censo <- base_CENSO2022 %>%
  select(cod_muni_sim, populacao_municipio)

rj_municipios <- rj_municipios %>%
  left_join(pop_censo, by = "cod_muni_sim")

##subindo a base com numero de obitos por ca de colo de utero por municipio

library (haven)

n_obitosCA <- read_sav("C:/Users/Talita/Documents/Doutorado/Disciplinas/Modelos/Atividade7/numero_obitos_municipio.sav")

rj_municipios <- rj_municipios %>%
  mutate(cod_muni_sim = as.character(cod_muni_sim))

n_obitosCA <- n_obitosCA %>%
  mutate(cod_muni_sim = as.character(cod_muni_sim))

n_obitosCA_merge <- n_obitosCA %>%
  select(cod_muni_sim, n_obitos_CA)

rj_municipios <- rj_municipios %>%
  left_join(n_obitosCA_merge, by = "cod_muni_sim")

rj_municipios %>%
  count(n_obitos_CA)

##

library(dplyr)
library(tidyr)

rj_municipios <- rj_municipios %>%
  mutate(
    n_obitos_CA = replace_na(n_obitos_CA, 0)
  )


# Limpeza e organização da base
base_mulheres_rj <- pop_mulheres_rj_2022 %>%
  select(
    codigo_ibge_7 = Município (Código),
    municipio = Município,
    sexo = Sexo,
    populacao_feminina = Valor
  ) %>%
  mutate(
    # Cria o código de 6 dígitos (padrão DATASUS)
    codigo_ibge_6 = str_sub(codigo_ibge_7, 1, 6) 
  ) %>%
  # Ordena das cidades mais populosas para as menos populosas
  arrange(desc(populacao_feminina))

print("Visualizando os 6 maiores municípios (Mulheres - 2022):")
head(base_mulheres_rj)





install.packages(c("sidrar", "dplyr", "stringr", "readr"))

library(sidrar)
library(dplyr)
library(stringr)
library(readr)



###########
# =====================================================================
# 1. Baixar dados do SIM para o RJ (Período: 2023)
# =====================================================================

sim_rj <- fetch_datasus(
  year_start = 2023,
  year_end = 2023,
  uf = "RJ",
  information_system = "SIM-DO"
)

#confirmando se foi corretamente

table(substr(sim_rj$DTOBITO, 5, 8))

table(substr(sim_rj$DTOBITO, 3, 4))

# =====================================================================
# 2. Processar dados (Aplica os dicionários e rótulos do DATASUS)
# =====================================================================

sim_rj <- process_sim(sim_rj)

# =====================================================================
# 3. Selecionar câncer de colo do útero (CID C53) e estruturar tempo
# =====================================================================

colo_utero_rj <- sim_rj %>%
  filter(substr(CAUSABAS, 1, 3) == "C53", "C530", "C531", "C532", "C538", "C539")

# =====================================================================
# 4. Número total de óbitos no período acumulado
# =====================================================================

cat("Total de óbitos acumulados em 2023:", nrow(colo_utero_rj), "\n")


# =====================================================================
# 5. Criar faixas etárias corrigindo a variável idade (IDADEanos)
# =====================================================================

colo_utero_rj <- colo_utero_rj %>%
  mutate(
    idade = as.numeric(IDADEanos),
    faixa_etaria = case_when(
      idade < 40 ~ "<40",
      idade >= 40 & idade < 50 ~ "40-49",
      idade >= 50 & idade < 60 ~ "50-59",
      idade >= 60 & idade < 70 ~ "60-69",
      idade >= 70 & idade < 80 ~ "70-79",
      idade >= 80 ~ "80+"
    )
  )

# =====================================================================
# 6. Distribuições Percentuais de 2023
# =====================================================================

# Faixa etária
round(prop.table(table(colo_utero_rj$faixa_etaria)) * 100, 1)

# Raça/cor
round(prop.table(table(colo_utero_rj$RACACOR)) * 100, 1)

# Escolaridade
round(prop.table(table(colo_utero_rj$ESC)) * 100, 1)

# Estado civil
round(prop.table(table(colo_utero_rj$ESTCIV)) * 100, 1)

# =====================================================================
# 7. Municípios do RJ com maior volume de óbitos no período
# =====================================================================

top_municipios_rj <- colo_utero_rj %>%
  count(munResNome, sort = TRUE)

head(top_municipios_rj, 20)


print(top_municipios_rj, n = Inf)

# =====================================================================
# 8. Salvar banco histórico filtrado do RJ
# =====================================================================

write.csv(
  colo_utero_rj,
  "obitos_cancer_colo_utero_RJ_2023.csv",
  row.names = FALSE
)

saveRDS(
  colo_utero_rj,
  "obitos_cancer_colo_utero_RJ_2023.rds"
)

#parte inicial composição da tabela1 ,importante para inicar modelo espacial#

# Instalar o gtsummary se ainda não tiver
if(!require(gtsummary)) 
  
install.packages("gtsummary")

library(gtsummary)

install.packages("dplyr")

library(dplyr)

# Selecionar e renomear as variáveis para a publicação
tabela_1_dados <- colo_utero_rj %>%
  select(faixa_etaria, RACACOR, ESC, ESTCIV) %>%
  mutate(
    faixa_etaria = factor(faixa_etaria, levels = c("<40", "40-49", "50-59", "60-69", "70-79", "80+")),
    RACACOR = tbl_summary_lang_biel <- case_when(
      RACACOR == "Branca" ~ "Branca",
      RACACOR == "Preta" ~ "Preta",
      RACACOR == "Parda" ~ "Parda",
      RACACOR == "Amarela" ~ "Amarela",
      RACACOR == "Indígena" ~ "Indígena",
      TRUE ~ "Ignorado/Não informado"
    )
  )

tabela_1_dados

# Gerar a tabela formatada em português
tabela_1 <- tabela_1_dados %>%
  tbl_summary(
    label = list(
      faixa_etaria ~ "Faixa Etária (anos)",
      RACACOR ~ "Raça/Cor Autodeclarada",
      ESC ~ "Escolaridade",
      ESTCIV ~ "Estado Civil"
    ),
    missing_text = "Dados Omitidos/Ignorados"
  ) %>%
  bold_labels()

print(tabela_1)

# Mostrar a tabela no painel "Viewer" do RStudio
tabela_1

###


library(dplyr)
library(geobr)
library(brpop)
library(stringr)
library(readr)

#########
#calculando 

library(dplyr)

rj_municipios <- rj_municipios %>%
  mutate(
    n_obitos_CA = ifelse(is.na(n_obitos_CA), 0, n_obitos_CA)
  )

# Taxa média estadual de mortalidade (R)
r <- sum(rj_municipios$n_obitos_CA, na.rm = TRUE) /
  sum(rj_municipios$populacao_municipio, na.rm = TRUE)


r * 100000


# Calcular número esperado de óbitos por município
rj_municipios <- rj_municipios %>%
  mutate(
    obitos_esperados_CA = r * populacao_municipio
  )

##Calcular SMR

rj_municipios <- rj_municipios %>%
  mutate(
    taxa_media_estadual = sum(n_obitos_CA, na.rm = TRUE) / 
      sum(populacao_municipio, na.rm = TRUE),
    
    obitos_esperados = taxa_media_estadual * populacao_municipio,
    
    SMR = ifelse(obitos_esperados > 0,
                 n_obitos_CA / obitos_esperados,
                 NA)
  )

##VIZUALIZAR O SMR POR MUNICIPIO

saida_smr <- rj_municipios %>%
  select(cod_muni_sim, populacao_municipio, n_obitos_CA, obitos_esperados, SMR) %>%
  print(n = Inf)

write.csv2(saida_SMR, 
           "C:/Users/Talita/Documents/Doutorado/Disciplinas/Modelos/Atividade7/SMR_municipios_RJ.csv", 
           row.names = FALSE)

### mapa tematico do SMR

library(dplyr)
library(sf)
library(geobr)
library(ggplot2)
library(viridis)

install.packages("viridis")

ggplot(rj_municipios) +
  geom_sf(aes(fill = SMR), color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    na.value = "grey90",
    name = "SMR"
  ) +
  labs(
    title = "Razão de Mortalidade Padronizada (SMR)",
    subtitle = "Óbitos por câncer de colo do útero nos municípios do Rio de Janeiro",
    caption = "SMR = óbitos observados / óbitos esperados"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    legend.position = "right"
  )


##Ajustar o modelo espacial com INLA, estimar o risco relativo municipal, RR = q i , e construir o mapa
#do RR estimado

# ------------------------------------------------------------
# 0. Pacotes
# ------------------------------------------------------------

library(sf)
library(dplyr)
library(spdep)
library(INLA)
library(ggplot2)
install.packages("tmap")

library(tmap)
library(viridis)


# ------------------------------------------------------------
# 1. Preparar a base espacial
# ------------------------------------------------------------

rj_municipios <- rj_municipios %>%
  st_make_valid() %>%
  arrange(cod_muni_sim) %>%
  mutate(
    ID_area = row_number(),
    n_obitos_CA = ifelse(is.na(n_obitos_CA), 0, n_obitos_CA),
    obitos_esperados = ifelse(is.na(obitos_esperados), 0, obitos_esperados),
    SMR_bruto = n_obitos_CA / obitos_esperados
  )


# Conferir se existe algum município com esperado igual a zero
rj_municipios %>%
  st_drop_geometry() %>%
  filter(obitos_esperados == 0) %>%
  select(cod_muni_sim, populacao_municipio, n_obitos_CA, obitos_esperados)


# Se a saída acima for vazia, está tudo certo.
# Como você disse que o mínimo é 0.1880, não precisa excluir município.


# Conferir resumo dos dados
summary(rj_municipios$n_obitos_CA)
summary(rj_municipios$obitos_esperados)
summary(rj_municipios$SMR_bruto)


# ------------------------------------------------------------
# 2. Criar a vizinhança espacial
# ------------------------------------------------------------

vizinhos <- poly2nb(
  rj_municipios,
  queen = TRUE
)

# Verificar quantidade de vizinhos por município
summary(card(vizinhos))

# Municípios sem vizinhos, se houver
which(card(vizinhos) == 0)


# Criar arquivo de grafo para o INLA
nb2INLA(
  file = "rj_municipios.adj",
  nb = vizinhos
)

grafo <- inla.read.graph("rj_municipios.adj")


# ------------------------------------------------------------
# 3. Preparar a base sem geometria para o INLA
# ------------------------------------------------------------

dados_inla <- rj_municipios %>%
  st_drop_geometry() %>%
  mutate(
    y = n_obitos_CA,
    E = obitos_esperados
  )


# Conferir se a ordem e o número de áreas estão corretos
nrow(rj_municipios)
nrow(dados_inla)
length(vizinhos)
grafo$n


# Todos devem corresponder ao número de municípios.


# ------------------------------------------------------------
# 4. Ajustar modelo espacial BYM2 com INLA
# ------------------------------------------------------------

modelo_bym2 <- inla(
  y ~ 1 +
    f(
      ID_area,
      model = "bym2",
      graph = grafo,
      scale.model = TRUE,
      constr = TRUE
    ),
  family = "poisson",
  data = dados_inla,
  E = E,
  control.predictor = list(
    compute = TRUE
  ),
  control.compute = list(
    dic = TRUE,
    waic = TRUE,
    cpo = TRUE,
    return.marginals.predictor = TRUE
  )
)


# Ver resumo do modelo
summary(modelo_bym2)


# Critérios de ajuste
modelo_bym2$dic$dic
modelo_bym2$waic$waic


# ------------------------------------------------------------
# 5. Conferir se o INLA retornou uma linha por município
# ------------------------------------------------------------

nrow(modelo_bym2$summary.fitted.values)
length(modelo_bym2$marginals.fitted.values)

# O esperado é que ambos tenham o mesmo número de linhas/itens
# que a base rj_municipios.


# ------------------------------------------------------------
# 6. Extrair RR estimado
# ------------------------------------------------------------

RR_resumo <- modelo_bym2$summary.fitted.values %>%
  as.data.frame() %>%
  transmute(
    RR_mean = mean,
    RR_sd   = sd,
    RR_q025 = `0.025quant`,
    RR_q500 = `0.5quant`,
    RR_q975 = `0.975quant`
  )


# Conferir se virou uma tabela
dim(RR_resumo)
head(RR_resumo)


# ------------------------------------------------------------
# 7. Calcular probabilidade posterior de RR > 1
# ------------------------------------------------------------

prob_RR_maior_1 <- sapply(
  modelo_bym2$marginals.fitted.values,
  function(marginal) {
    1 - inla.pmarginal(1, marginal)
  }
)


# Conferir tamanho
length(prob_RR_maior_1)
head(prob_RR_maior_1)


# Adicionar probabilidade à tabela de RR
RR_resumo$prob_RR_maior_1 <- prob_RR_maior_1


# Conferir resultado final
head(RR_resumo)
dim(RR_resumo)


# ------------------------------------------------------------
# 8. Juntar o RR estimado à base espacial
# ------------------------------------------------------------

rj_municipios <- rj_municipios %>%
  select(
    -any_of(c(
      "RR_mean",
      "RR_sd",
      "RR_q025",
      "RR_q500",
      "RR_q975",
      "prob_RR_maior_1"
    ))
  ) %>%
  bind_cols(RR_resumo)


# Conferir tabela final
rj_municipios %>%
  st_drop_geometry() %>%
  select(
    cod_muni_sim,
    populacao_municipio,
    n_obitos_CA,
    obitos_esperados,
    SMR_bruto,
    RR_mean,
    RR_q025,
    RR_q500,
    RR_q975,
    prob_RR_maior_1
  ) %>%
  print(n = Inf)


# ------------------------------------------------------------
# 9. Classificar municípios segundo evidência de risco elevado
# ------------------------------------------------------------

rj_municipios <- rj_municipios %>%
  mutate(
    classificacao_RR = case_when(
      prob_RR_maior_1 >= 0.95 ~ "Alta probabilidade de RR > 1",
      prob_RR_maior_1 <= 0.05 ~ "Alta probabilidade de RR < 1",
      TRUE ~ "Sem evidência forte"
    )
  )


# ------------------------------------------------------------
# 10. Mapa estático do RR estimado
# ------------------------------------------------------------

ggplot(rj_municipios) +
  geom_sf(
    aes(fill = RR_mean),
    color = "white",
    linewidth = 0.2
  ) +
  scale_fill_viridis_c(
    option = "magma",
    name = "RR estimado",
    trans = "sqrt"
  ) +
  theme_minimal() +
  labs(
    title = "Risco Relativo municipal estimado por modelo espacial INLA",
    subtitle = "Modelo BYM2 - Municípios do Rio de Janeiro",
    caption = "RR = q_i estimado pelo modelo espacial bayesiano"
  )



# ------------------------------------------------------------
# 12. Mapa interativo do RR estimado
# ------------------------------------------------------------

tmap_mode("view")

mapa_RR_interativo <- tm_shape(rj_municipios) +
  tm_polygons(
    col = "RR_mean",
    palette = "magma",
    style = "quantile",
    n = 5,
    title = "RR estimado",
    popup.vars = c(
      "Código do município" = "cod_muni_sim",
      "Óbitos observados" = "n_obitos_CA",
      "Óbitos esperados" = "obitos_esperados",
      "SMR bruto" = "SMR_bruto",
      "RR estimado" = "RR_mean",
      "IC95% inferior" = "RR_q025",
      "IC95% superior" = "RR_q975",
      "P(RR > 1)" = "prob_RR_maior_1",
      "Classificação" = "classificacao_RR"
    )
  ) +
  tm_layout(
    title = "RR municipal estimado pelo INLA"
  )

mapa_RR_interativo


# ------------------------------------------------------------
# 13. Salvar base espacial com o RR estimado
# ------------------------------------------------------------

st_write(
  rj_municipios,
  "C:/Users/Talita/Documents/Doutorado/Disciplinas/Modelos/Atividade7/rj_municipios_RR_INLA.gpkg",
  delete_dsn = TRUE
)


# Também salvar uma versão RDS
saveRDS(
  rj_municipios,
  "C:/Users/Talita/Documents/Doutorado/Disciplinas/Modelos/Atividade7/rj_municipios_RR_INLA.rds"
)


# E salvar tabela sem geometria em CSV
rj_municipios %>%
  st_drop_geometry() %>%
  write.csv(
    "C:/Users/Talita/Documents/Doutorado/Disciplinas/Modelos/Atividade7/rj_municipios_RR_INLA.csv",
    row.names = FALSE
  )


## salvando a base "core" 

library(sf)

st_write(
  rj_municipios,
  "C:/Users/Talita/Documents/Doutorado/Disciplinas/Modelos/Atividade7/rj_municipios.gpkg",
  delete_dsn = TRUE
)
