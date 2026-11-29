# ==============================================================================
# CE2: Elaboração de Mapas - código completo do grupo
#
#   Parte 1: geobr e rnaturalearth   (Felipe Bretas)
#   Parte 2: ggplot2 + geom_sf()     (Rita Veloso)
#   Parte 3: leaflet                 (Pedro Tepedino)
#   Parte 4: ggmap                   (Isabela Martins)
#
# O arquivo é autocontido: as bases do TSE são baixadas na primeira vez que
# alguma parte precisa delas e ficam guardadas na pasta dados/ (as próximas
# execuções reaproveitam). Rodar sempre a partir da pasta deste arquivo.
#
# Atenção: a primeira execução baixa ~900 MB do TSE e monta bases
# intermediárias grandes (precisa de uns 8 GB de RAM).
#
# Dica: no RStudio, Ctrl+Shift+O abre o sumário com as seções do arquivo.
# ==============================================================================


# 0. PREPARAÇÃO ================================================================

## Pacotes ----
# install.packages(c("tidyverse", "sf", "geobr", "rnaturalearth",
#                    "rnaturalearthdata", "ggrepel", "paletteer", "pals",
#                    "arrow", "data.table", "leaflet", "leaflet.extras",
#                    "leafpop", "ggmap", "curl", "png"))
# install.packages("rnaturalearthhires",
#                  repos = "https://ropensci.r-universe.dev", type = "source")

library(tidyverse)
library(sf)
library(geobr)
library(rnaturalearth)
library(rnaturalearthhires)
library(ggrepel)          # geom_text_repel() / geom_label_repel()
library(paletteer)        # escala "pals::coolwarm"
library(arrow)            # leitura do .parquet
library(leaflet)
library(leaflet.extras)   # mapa de calor (addHeatmap)
library(leafpop)          # gráfico ggplot no popup (addPopupGraphs)
library(ggmap)

`%notin%` <- Negate(`%in%`)


## Funções de download do TSE ----
# Portal de dados abertos: https://dadosabertos.tse.jus.br

PASTA_DADOS <- "dados"
dir.create(file.path(PASTA_DADOS, "tse"), recursive = TRUE, showWarnings = FALSE)

# Baixa um .zip do TSE uma única vez e devolve o caminho local.
# `url` pode ser o endereço completo ou só o final, a partir de
# https://cdn.tse.jus.br/estatistica/sead/odsele/
baixar_zip_tse <- function(url) {
  url_completa <- if (grepl("^https?://", url)) url else
    paste0("https://cdn.tse.jus.br/estatistica/sead/odsele/", url)

  zip <- file.path(PASTA_DADOS, "tse", basename(url_completa))
  if (!file.exists(zip)) {
    h <- curl::new_handle(
      useragent = "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/151.0.0.0 Safari/537.36",
      timeout = 3600,
      connecttimeout = 60,
      followlocation = TRUE)
    parcial <- paste0(zip, ".part")   # só vira .zip se o download terminar
    curl::curl_download(url_completa, parcial, handle = h)
    file.rename(parcial, zip)
  }
  zip
}

# Extrai um .csv de dentro do .zip (uma única vez) e devolve o caminho
extrair_csv_tse <- function(url, csv) {
  destino <- file.path(PASTA_DADOS, "tse", csv)
  if (!file.exists(destino)) {
    unzip(baixar_zip_tse(url), files = csv, exdir = file.path(PASTA_DADOS, "tse"))
  }
  destino
}

# Lê um .csv do TSE como data.frame
baixar <- function(url, csv, encoding = "Windows-1252") {
  dados <- read.csv2(
    extrair_csv_tse(url, csv),
    fileEncoding = encoding,
    na.strings = c("#NULO", "#NE"),
    stringsAsFactors = FALSE)

  assign(sub("\\.csv$", "", csv), dados, envir = parent.frame())

  invisible(dados)
}


## Bases agregadas usadas nas partes 2 e 3 ----
# Votos de presidente por seção (Brasil todo) e locais de votação.
# Daqui saem os três arquivos que as partes 2 e 3 leem.
# Só são montados se ainda não existirem.

regiao_da_uf <- function(uf) {
  case_when(
    uf %in% c("AC", "AP", "AM", "PA", "RO", "RR", "TO")             ~ "NORTE",
    uf %in% c("AL", "BA", "CE", "MA", "PB", "PE", "PI", "RN", "SE") ~ "NORDESTE",
    uf %in% c("DF", "GO", "MT", "MS")                               ~ "CENTRO-OESTE",
    uf %in% c("ES", "MG", "RJ", "SP")                               ~ "SUDESTE",
    uf %in% c("PR", "RS", "SC")                                     ~ "SUL"
  )
}

arq_mun    <- file.path(PASTA_DADOS, "votos_presidente_municipio_2026.csv")
arq_estado <- file.path(PASTA_DADOS, "votos_presidente_estado_2026.csv")
arq_locais <- file.path(PASTA_DADOS, "votos_secao_locais.parquet")

if (!all(file.exists(c(arq_mun, arq_estado, arq_locais)))) {

  # votação por seção: o arquivo _BR traz só presidente
  csv_secao <- extrair_csv_tse("votacao_secao/votacao_secao_2026_BR.zip",
                               "votacao_secao_2026_BR.csv")
  secao <- data.table::fread(
    csv_secao, sep = ";", encoding = "Latin-1",
    select = c("NR_TURNO", "SG_UF", "CD_MUNICIPIO", "NM_MUNICIPIO",
               "NR_ZONA", "NR_SECAO", "NR_LOCAL_VOTACAO", "NM_LOCAL_VOTACAO",
               "DS_CARGO", "NR_VOTAVEL", "NM_VOTAVEL", "QT_VOTOS")
  ) |>
    as_tibble() |>
    filter(toupper(DS_CARGO) == "PRESIDENTE") |>
    select(-DS_CARGO)

  # votos por município e por estado
  secao |>
    group_by(NR_TURNO, SG_UF, CD_MUNICIPIO, NM_MUNICIPIO, NR_VOTAVEL, NM_VOTAVEL) |>
    summarise(QT_VOTOS = sum(QT_VOTOS), .groups = "drop") |>
    mutate(REGIAO = regiao_da_uf(SG_UF)) |>
    write_csv2(arq_mun)

  secao |>
    group_by(NR_TURNO, SG_UF, NR_VOTAVEL, NM_VOTAVEL) |>
    summarise(QT_VOTOS = sum(QT_VOTOS), .groups = "drop") |>
    mutate(REGIAO = regiao_da_uf(SG_UF)) |>
    write_csv2(arq_estado)

  # coordenadas de cada seção (vêm com vírgula decimal)
  csv_locais <- extrair_csv_tse("eleitorado_locais_votacao/eleitorado_local_votacao_2026.zip",
                                "eleitorado_local_votacao_2026_BRASIL.csv")
  locais <- data.table::fread(
    csv_locais, sep = ";", encoding = "Latin-1",
    select = c("NR_TURNO", "SG_UF", "NR_ZONA", "NR_SECAO",
               "NR_LATITUDE", "NR_LONGITUDE"),
    colClasses = list(character = c("NR_LATITUDE", "NR_LONGITUDE"))
  ) |>
    as_tibble() |>
    mutate(across(c(NR_LATITUDE, NR_LONGITUDE),
                  \(x) as.numeric(sub(",", ".", x, fixed = TRUE))))

  # cada voto ganha a coordenada da sua seção; os nomes com .x
  # são os que o código da parte 2 espera
  secao |>
    left_join(locais, by = c("SG_UF", "NR_ZONA", "NR_SECAO", "NR_TURNO")) |>
    rename(NR_LOCAL_VOTACAO.x = NR_LOCAL_VOTACAO,
           NM_LOCAL_VOTACAO.x = NM_LOCAL_VOTACAO,
           CD_MUNICIPIO.x     = CD_MUNICIPIO,
           NM_MUNICIPIO.x     = NM_MUNICIPIO) |>
    arrow::write_parquet(arq_locais)

  rm(secao, locais); gc()
}



# PARTE 1: geobr e rnaturalearth - Felipe Bretas ===============================

## 1.1 geobr ----
?geobr
list_geobr()   # data frame com todas as bases disponíveis no pacote

### read_country(): fronteira nacional ----
brasil25 <- read_country(year = 2025)

# a mesma chamada, com os principais argumentos
brasil25 <- read_country(
  year         = 2025,
  simplified   = FALSE,  # FALSE: resolução original (recomendado p/ análise espacial)
                         # TRUE: geometria simplificada (mais leve, boa p/ mapas)
  output       = "sf",
  showProgress = TRUE,   # barra de progresso
  cache        = TRUE,   # reaproveita o download guardado localmente
  verbose      = TRUE    # mensagens sobre o download
)

ggplot(data = brasil25) +
  geom_sf(fill = "#2b5c8f", color = "white", linewidth = 0.2) +
  theme_minimal() +
  labs(title    = "Mapa do Brasil",
       subtitle = "Dados do IBGE via pacote geobr",
       caption  = "Fonte: geobr")

### read_region(): grandes regiões ----
regioes25 <- read_region(
  year = 2025, simplified = TRUE, output = "sf",
  showProgress = TRUE, cache = TRUE, verbose = TRUE
)

ggplot(data = regioes25) +
  geom_sf(fill = "#2b5c8f", color = "white", linewidth = 0.2) +
  theme_minimal() +
  labs(title    = "Mapa do Brasil - Regiões",
       subtitle = "Dados do IBGE via pacote geobr",
       caption  = "Fonte: geobr")

### read_municipality(): sf, arrow e duckdb ----
# códigos de UF no geobr: DF = 53, SP = 35, RJ = 33, MG = 31, BA = 29

# 1. Classe 'sf' (padrão: objeto espacial na RAM do R)
muni_sf <- read_municipality(code_muni = 53, year = 2020, output = "sf")   # DF
class(muni_sf)
plot(muni_sf$geometry)

# 2. Classe 'arrow' (tabela em memória colunar Arrow)
muni_arrow <- read_municipality(code_muni = 53, year = 2020, output = "arrow")
class(muni_arrow)

muni_arrow_filtrado <- muni_arrow %>%
  filter(name_muni == "Brasília") %>%
  collect()   # traz o resultado final para o R
muni_arrow_filtrado

# 3. Backend 'duckdb' (conexão com banco SQL DuckDB)
muni_duckdb <- read_municipality(code_muni = 29, year = 2020, output = "duckdb")   # BA
class(muni_duckdb)

muni_duckdb_resumo <- muni_duckdb %>%
  group_by(code_state) %>%
  summarise(total_munis = n()) %>%
  collect()   # traz o resumo calculado para o R
muni_duckdb_resumo

### read_state(): estados ----
# code_state = "all": todos os estados
estados25 <- read_state(
  year = 2025, code_state = "all", simplified = TRUE, output = "sf",
  showProgress = TRUE, cache = TRUE, verbose = TRUE
)

ggplot(data = estados25) +
  geom_sf(fill = "#2b5c8f", color = "white", linewidth = 0.2) +
  theme_minimal() +
  labs(title    = "Mapa do Brasil - Estados",
       subtitle = "Dados do IBGE via pacote geobr",
       caption  = "Fonte: geobr")

# code_state = sigla: só aquele estado
mg25 <- read_state(
  year = 2025, code_state = "mg", simplified = TRUE, output = "sf",
  showProgress = TRUE, cache = TRUE, verbose = TRUE
)

ggplot(data = mg25) +
  geom_sf(fill = "#2b5c8f", color = "white", linewidth = 0.2) +
  theme_minimal() +
  labs(title    = "Minas Gerais",
       subtitle = "Dados do IBGE via pacote geobr",
       caption  = "Fonte: geobr")

### read_biomes(): biomas ----
biomas <- read_biomes(
  year = 2025, simplified = TRUE, output = "sf",
  showProgress = TRUE, cache = TRUE, verbose = TRUE
)

ggplot(data = biomas) +
  geom_sf(fill = "#2b5c8f", color = "white", linewidth = 0.2) +
  theme_minimal() +
  labs(title    = "Mapa do Brasil - Biomas",
       subtitle = "Dados do IBGE via pacote geobr",
       caption  = "Fonte: geobr")


## 1.2 rnaturalearth ----
?rnaturalearth

### ne_countries(): países ----
mundo <- ne_countries(
  scale       = 110,          # 110, 50, 10 ou "small", "medium", "large"
  type        = "countries",  # "map_units", "sovereignty", "tiny_countries"
  continent   = NULL,         # "africa", "asia", "europe", "north america",
                              # "south america", "oceania", "antarctica"
  country     = NULL,         # nome dos países
  geounit     = NULL,
  sovereignty = NULL,
  returnclass = "sf"          # ou "sv" (terra)
)

ggplot(data = mundo) +
  geom_sf(fill = "darkblue", color = "white") +
  theme_minimal() +
  labs(title    = "Mapa-múndi",
       subtitle = "Dados extraídos via pacote rnaturalearth")

samerica <- ne_countries(scale = 110, continent = "south america", returnclass = "sf")

ggplot(data = samerica) +
  geom_sf(fill = "darkblue", color = "white") +
  theme_minimal() +
  labs(title    = "América do Sul",
       subtitle = "Dados extraídos via pacote rnaturalearth")

plot(samerica$geometry)

brazil1 <- ne_countries(scale = 110, country = "brazil", returnclass = "sf")
plot(brazil1$geometry)

### ne_states(): divisões internas (precisa do rnaturalearthhires) ----
guatemala <- ne_states(country = "guatemala", returnclass = "sf")
plot(guatemala$geometry)

ggplot(data = guatemala) +
  geom_sf(fill = "darkblue", color = "white") +
  theme_minimal() +
  labs(title    = "Mapa de Estados - Guatemala",
       subtitle = "Dados extraídos via pacote rnaturalearth")

brazil2 <- ne_states(country = "brazil", returnclass = "sf")
plot(brazil2$geometry)

ggplot(data = brazil2) +
  geom_sf(fill = "darkblue", color = "white") +
  theme_minimal() +
  labs(title    = "Mapa de Estados - Brasil",
       subtitle = "Dados extraídos via pacote rnaturalearth")

### ne_coastline() e ne_download(): outras camadas ----
mares <- ne_coastline(scale = 110, returnclass = "sf")
plot(mares$geometry)

world <- ne_download(
  scale       = 110,
  type        = "countries",  # "countries", "map_units", "map_subunits",
                              # "sovereignty", "states"
  category    = "cultural",   # "cultural", "physical" ou "raster"
  destdir     = tempdir(),
  load        = TRUE,
  returnclass = "sf"
)
plot(world$geometry)

# category = "cultural": dados políticos, administrativos e de infraestrutura
aeroportos <- ne_download(
  scale    = 10,
  type     = "airports",   # outros: "ports", "roads", "railroads",
                           # "urban_areas", "admin_1_states_provinces",
                           # "populated_places", "time_zones"
  category = "cultural",
  returnclass = "sf"
)

ggplot(aeroportos) +
  geom_sf(color = "red", size = 0.5) +
  theme_minimal() +
  labs(title = "Camada de Aeroportos Globais (ne_download)")

# category = "physical": elementos naturais
cl <- ne_download(
  scale    = 10,
  type     = "coastline",  # outros: "rivers_lake_centerlines", "lakes",
                           # "ocean", "land", "geographic_lines", "reefs"
  category = "physical",
  returnclass = "sf"
)

ggplot(cl) +
  geom_sf(color = "red", linewidth = 0.5) +
  theme_minimal() +
  labs(title = "Linhas de Costa (ne_download)")


## 1.3 Aplicação: 2º turno no Nordeste ----

### Dados do TSE ----
baixar_nordeste_2t <- function(url, encoding = "Windows-1252") {

  estados_ne <- c("AL", "BA", "CE", "MA", "PB", "PE", "PI", "RN", "SE")

  zip <- baixar_zip_tse(url)
  pasta <- tempfile()
  dir.create(pasta)
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE)

  conteudo_zip <- unzip(zip, list = TRUE)$Name
  csv_files    <- conteudo_zip[grepl("\\.csv$", conteudo_zip, ignore.case = TRUE)]
  csv_estados  <- csv_files[grepl(paste0("_", estados_ne, "\\.csv$", collapse = "|"),
                                  csv_files, ignore.case = TRUE)]

  # se o .zip tiver um arquivo por UF, lê só os do Nordeste
  arquivos_para_ler <- if (length(csv_estados) > 0) csv_estados else csv_files
  unzip(zip, files = arquivos_para_ler, exdir = pasta)

  lista_dados <- lapply(arquivos_para_ler, function(csv) {
    dados <- read.csv2(
      file.path(pasta, csv),
      fileEncoding = encoding,
      na.strings = c("#NULO", "#NE"),
      stringsAsFactors = FALSE
    )

    if ("SG_UF"    %in% names(dados)) dados <- dados[dados$SG_UF %in% estados_ne, ]
    if ("CD_UF"    %in% names(dados)) dados <- dados[dados$CD_UF %in% estados_ne, ]
    if ("NR_TURNO" %in% names(dados)) dados <- dados[dados$NR_TURNO == 2, ]
    if ("DS_CARGO" %in% names(dados)) dados <- dados[toupper(dados$DS_CARGO) == "PRESIDENTE", ]

    dados
  })

  dados_nordeste <- do.call(rbind, lista_dados)
  rownames(dados_nordeste) <- NULL

  invisible(dados_nordeste)
}

base_nordeste_2t <- baixar_nordeste_2t(
  url = "https://cdn.tse.jus.br/estatistica/sead/eleicoes/eleicoes2026/historicototalizacao/Historico_Totalizacao_Presidente_BR_2T_2026.zip"
)

if (interactive()) View(base_nordeste_2t)

### Percentual por candidato e UF ----
resumo_votacao_uf <- base_nordeste_2t %>%
  group_by(SG_UF, NM_CANDIDATO) %>%
  summarise(total_votos = sum(as.numeric(QT_VOTOS_TOTAL_ACUMULADO), na.rm = TRUE),
            .groups = "drop") %>%
  group_by(SG_UF) %>%
  mutate(pct_votos = (total_votos / sum(total_votos)) * 100)

# candidato a mapear (troque "LULA" por "BOLSONARO" para o outro)
nome_candidato <- str_subset(unique(resumo_votacao_uf$NM_CANDIDATO),
                             regex("LULA", ignore_case = TRUE))

resumo_candidato <- resumo_votacao_uf %>%
  filter(NM_CANDIDATO == nome_candidato)

### Geometrias + join ----
estados_br <- read_state(code_state = "all", year = 2020, output = "sf")
nordeste   <- estados_br %>% filter(name_region == "Nordeste")

mapa_tse_ne <- nordeste %>%
  left_join(resumo_candidato, by = c("abbrev_state" = "SG_UF"))

america_sul <- ne_countries(continent = "South America", scale = "medium",
                            returnclass = "sf")

### Mapa ----
ggplot() +
  geom_sf(data = america_sul, fill = "#f0f0f0", color = "#d9d9d9", linewidth = 0.3) +
  geom_sf(data = mapa_tse_ne, aes(fill = pct_votos), color = "white", linewidth = 0.4) +
  scale_fill_gradient(low = "#fee0d2", high = "#67000d",
                      name = "% de Votos", na.value = "gray80") +
  # para o Flávio, use a escala azul:
  # scale_fill_gradient(low = "#deebf7", high = "#08306b", name = "% de Votos", na.value = "gray80") +
  coord_sf(xlim = c(-49, -34), ylim = c(-18, -2)) +
  theme_minimal() +
  labs(title    = paste("Desempenho de", nome_candidato, "— Nordeste 2026"),
       subtitle = "Integração de dados abertos do TSE com geobr e rnaturalearth",
       x = NULL, y = NULL) +
  theme(
    panel.background = element_rect(fill = "#e0f3f8", color = NA),
    panel.grid       = element_line(color = "white", linetype = "dashed", linewidth = 0.2),
    plot.title       = element_text(face = "bold", size = 13),
    legend.position  = "right"
  )



# PARTE 2: ggplot2 + geom_sf - Rita Veloso =====================================

## 2.1 Por estado ----
votos_presidente_estado_2026 <- read_csv2(arq_estado)

estados <- read_state(2025)

estados_norte <- right_join(
  estados |> filter(name_region == "Norte"),
  votos_presidente_estado_2026 |> filter(REGIAO == "NORTE"),
  by = join_by(abbrev_state == SG_UF), keep = TRUE
)

# 13 = Lula, 22 = Flávio; porcentagem = fatia do Lula entre os dois
tab_graf_estados <- estados_norte |>
  select(name_state, abbrev_state, NR_TURNO, NR_VOTAVEL, QT_VOTOS, geometry) |>
  filter(NR_VOTAVEL %in% c(13, 22)) |>
  pivot_wider(names_from = NR_VOTAVEL, values_from = QT_VOTOS) |>
  mutate(porcentagem = `13` / (`13` + `22`))

rm(votos_presidente_estado_2026, estados, estados_norte)

### 1º turno ----
# escala ajustada ao intervalo dos dados
tab_graf_estados |>
  filter(NR_TURNO == 1) |>
  ggplot() +
  geom_sf(aes(fill = porcentagem), color = "black") +
  geom_sf_text(aes(label = abbrev_state)) +
  scale_fill_paletteer_c("pals::coolwarm", name = NULL,
                         limits = c(0.24, 0.73), breaks = c(0.24, 0.73),
                         labels = c("Flávio", "Lula")) +
  theme_minimal() +
  labs(x = NULL, y = NULL)

# escala de 0 a 1
tab_graf_estados |>
  filter(NR_TURNO == 1) |>
  ggplot() +
  geom_sf(aes(fill = porcentagem), color = "black") +
  geom_sf_text(aes(label = abbrev_state)) +
  scale_fill_paletteer_c("pals::coolwarm", name = NULL,
                         limits = c(0, 1), breaks = c(0, 1),
                         labels = c("Flávio", "Lula")) +
  theme_minimal() +
  labs(x = NULL, y = NULL)

### 2º turno ----
tab_graf_estados |>
  filter(NR_TURNO == 2) |>
  ggplot() +
  geom_sf(aes(fill = porcentagem), color = "black") +
  geom_sf_text(aes(label = abbrev_state)) +
  scale_fill_paletteer_c("pals::coolwarm", name = NULL,
                         limits = c(0.275, 0.725), breaks = c(0.275, 0.725),
                         labels = c("Flávio", "Lula")) +
  theme_minimal() +
  labs(x = NULL, y = NULL)

# geom_sf_label() no lugar de geom_sf_text()
tab_graf_estados |>
  filter(NR_TURNO == 2) |>
  ggplot() +
  geom_sf(aes(fill = porcentagem), color = "black") +
  geom_sf_label(aes(label = abbrev_state)) +
  scale_fill_paletteer_c("pals::coolwarm", name = NULL,
                         limits = c(0, 1), breaks = c(0, 1),
                         labels = c("Flávio", "Lula")) +
  theme_minimal() +
  labs(x = NULL, y = NULL)


## 2.2 Por município ----
votos_presidente_municipio_2026 <- read_csv2(arq_mun)

municipio_todos <- read_municipality(2025, code_muni = "all")

municipio_aux <- municipio_todos |> filter(name_region == "Norte")
municipio_aux$name_muni <- str_to_upper(municipio_aux$name_muni)

votos_norte <- votos_presidente_municipio_2026 |> filter(REGIAO == "NORTE")

# nomes escritos de forma diferente no TSE e no IBGE
votos_norte[which(votos_norte$NM_MUNICIPIO %in% "ELDORADO DOS CARAJÁS"),
            "NM_MUNICIPIO"] <- "ELDORADO DO CARAJÁS"
votos_norte[which(votos_norte$NM_MUNICIPIO %in% "SÃO LUIZ"),
            "NM_MUNICIPIO"] <- "SÃO LUIZ DO ANAUÁ"

# " DO " / " D " -> " D'" (ex.: PAU D'ARCO) nos que ainda não casaram
lista_2 <- which(votos_norte$NM_MUNICIPIO %notin% municipio_aux$name_muni)
votos_norte$NM_MUNICIPIO[lista_2] <- str_replace(votos_norte$NM_MUNICIPIO[lista_2],
                                                 "[:blank:]{1}D{1}O?[:blank:]{1}", " D'")

votos_norte_wider <- votos_norte |>
  select(-NM_VOTAVEL) |>
  pivot_wider(names_from = c(NR_TURNO, NR_VOTAVEL), values_from = QT_VOTOS)

municipio_norte <- inner_join(
  municipio_aux, votos_norte_wider,
  by = join_by(name_muni == NM_MUNICIPIO, abbrev_state == SG_UF),
  keep = TRUE
)

tab_graf_municipios <- municipio_norte |>
  select(name_state, abbrev_state, name_muni, contains("_13"), contains("_22"), geometry) |>
  mutate(porcentagem_1 = `1_13` / (`1_13` + `1_22`),
         porcentagem_2 = `2_13` / (`2_13` + `2_22`))

rm(votos_presidente_municipio_2026, municipio_todos, municipio_aux, votos_norte,
   lista_2, municipio_norte, votos_norte_wider)

### Mapa dos municípios ----
tab_graf_municipios |>
  ggplot() +
  geom_sf(aes(fill = porcentagem_1), color = "black") +
  scale_fill_paletteer_c("pals::coolwarm", name = NULL,
                         limits = c(0.092, 0.908), breaks = c(0.092, 0.908),
                         labels = c("Flávio", "Lula")) +
  theme_minimal() +
  labs(x = NULL, y = NULL)

# é possível colocar uma camada em cima da outra (contorno dos estados)
tab_graf_municipios |>
  ggplot() +
  geom_sf(aes(fill = porcentagem_2), color = "black") +
  scale_fill_paletteer_c("pals::coolwarm", name = NULL,
                         limits = c(0.136, 0.908), breaks = c(0.136, 0.908),
                         labels = c("Flávio", "Lula")) +
  theme_minimal() +
  labs(x = NULL, y = NULL) +
  geom_sf(data = tab_graf_estados, fill = "transparent", color = "black", linewidth = 0.3)

### Rótulos sem sobreposição: ggrepel ----
# geom_text_repel
tab_graf_municipios |>
  filter(abbrev_state == "AC") |>
  ggplot() +
  geom_sf(aes(fill = porcentagem_1)) +
  geom_text_repel(aes(label = str_wrap(name_muni, width = 12), geometry = geometry),
                  stat = "sf_coordinates", min.segment.length = 0, max.overlaps = Inf,
                  size = 3, box.padding = 0.7, point.padding = 0.3,
                  force = 5, force_pull = 0.5) +
  scale_fill_paletteer_c("pals::coolwarm", name = NULL,
                         limits = c(0.136, 0.908), breaks = c(0.136, 0.908),
                         labels = c("Flávio", "Lula")) +
  theme_minimal() +
  labs(x = NULL, y = NULL)

# geom_label_repel
tab_graf_municipios |>
  filter(abbrev_state == "AC") |>
  ggplot() +
  geom_sf(aes(fill = porcentagem_1), color = "black") +
  geom_label_repel(aes(label = str_wrap(name_muni, width = 12), geometry = geometry),
                   stat = "sf_coordinates", min.segment.length = 0, max.overlaps = Inf,
                   size = 3, box.padding = 0.7, point.padding = 0.3,
                   force = 5, force_pull = 0.5) +
  scale_fill_paletteer_c("pals::coolwarm", name = NULL,
                         limits = c(0.136, 0.908), breaks = c(0.136, 0.908),
                         labels = c("Flávio", "Lula")) +
  theme_minimal() +
  labs(x = NULL, y = NULL)


## 2.3 Símbolos proporcionais por município ----
# troca o polígono de cada município pelo seu centroide
tab_graf_municipios_1 <- tab_graf_municipios
tab_graf_municipios_1$geometry <- st_centroid(tab_graf_municipios$geometry)

tab_graf_municipios_1 |>
  ggplot() +
  geom_sf(data = tab_graf_estados, color = "black", linewidth = 0.3) +
  geom_sf(aes(size = `2_13`), pch = 21, fill = alpha("#cb181d", 0.6)) +
  scale_size_continuous(name = "Lula",
                        labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  theme_minimal()

tab_graf_municipios_1 |>
  ggplot() +
  geom_sf(data = tab_graf_estados, color = "black", linewidth = 0.3) +
  geom_sf(aes(size = `2_22`), pch = 21, fill = alpha("#2171b5", 0.6)) +
  scale_size_continuous(name = "Flávio",
                        labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  theme_minimal()


## 2.4 Por urna (seção eleitoral) ----
votos_secao_norte <- read_parquet(arq_locais) |>
  filter(SG_UF %in% c("AC", "AP", "AM", "PA", "RO", "RR", "TO"),
         NR_VOTAVEL %in% c(13, 22)) |>
  select(NR_LOCAL_VOTACAO.x, NM_LOCAL_VOTACAO.x, CD_MUNICIPIO.x, NM_MUNICIPIO.x,
         NR_ZONA, NR_SECAO, SG_UF, NR_TURNO, NR_VOTAVEL, QT_VOTOS,
         NR_LATITUDE, NR_LONGITUDE) |>
  pivot_wider(names_from = c(NR_TURNO, NR_VOTAVEL), values_from = QT_VOTOS) |>
  mutate(porcentagem_1 = `1_13` / (`1_13` + `1_22`),
         porcentagem_2 = `2_13` / (`2_13` + `2_22`)) |>
  mutate(across(where(is.numeric), ~ replace(.x, is.na(.x), 0)))

# longitude < -40 descarta seções sem coordenada (que ficaram com 0)
votos_secao_norte_brasil <- votos_secao_norte |> filter(NR_LONGITUDE < -40)

dados_sf <- st_as_sf(
  votos_secao_norte_brasil,
  coords = c("NR_LONGITUDE", "NR_LATITUDE"),
  crs = 4326,
  remove = FALSE
)

ggplot() +
  geom_sf(data = tab_graf_estados, fill = "grey") +
  geom_sf(data = dados_sf, aes(color = porcentagem_1)) +
  scale_color_paletteer_c("pals::coolwarm", name = NULL,
                          limits = c(0, 1), breaks = c(0, 1),
                          labels = c("Flávio", "Lula")) +
  theme_minimal() +
  labs(x = NULL, y = NULL)

ggplot() +
  geom_sf(data = tab_graf_estados, fill = "grey") +
  geom_sf(data = dados_sf, aes(color = porcentagem_2), alpha = 0.8) +
  scale_color_paletteer_c("pals::coolwarm", name = NULL,
                          limits = c(0, 1), breaks = c(0, 1),
                          labels = c("Flávio", "Lula")) +
  theme_minimal() +
  labs(x = NULL, y = NULL)



# PARTE 3: leaflet - Pedro Tepedino ============================================

## 3.0 Definições usadas na parte toda ----
UFS <- c("SP", "RJ", "MG", "ES")   # Sudeste

# cor amarrada ao NOME, não à ordem: Lula é sempre vermelho
candidatos <- tribble(
  ~NR_VOTAVEL, ~nome,              ~cor,
  22,          "Flávio Bolsonaro", "#1f77b4",
  13,          "Lula",             "#d62728",
  70,          "Augusto Cury",     "#ff7f0e",
  14,          "Renan Santos",     "#2ca02c"
)
cores <- setNames(candidatos$cor, candidatos$nome)

# TSE e IBGE usam códigos de município diferentes:
# casamos por UF + nome sem acento
chave_nome <- function(x) {
  x |>
    stringi::stri_trans_general("Latin-ASCII") |>
    toupper() |>
    str_replace_all("[^A-Z ]", " ") |>
    str_squish()
}


## 3.1 Mapa base ----

### Mapa cru ----
leaflet()

### Mapa de fundo (tiles) ----
leaflet() |>
  addProviderTiles(providers$OpenTopoMap)

### Centrando no Brasil: setView() ----
# centro + zoom
leaflet() |>
  addProviderTiles(providers$OpenTopoMap) |>
  setView(lng = -52, lat = -15, zoom = 4)

### Centrando no Brasil: fitBounds() ----
# o mapa se ajusta a um retângulo
leaflet() |>
  addProviderTiles(providers$OpenTopoMap) |>
  fitBounds(lng1 = -74, lat1 = -34, lng2 = -34, lat2 = 5.5)

### Outros providers ----
# satélite
leaflet() |>
  addProviderTiles(providers$Esri.WorldImagery) |>
  fitBounds(lng1 = -74, lat1 = -34, lng2 = -34, lat2 = 5.5)

# relevo
leaflet() |>
  addProviderTiles(providers$Esri.WorldShadedRelief) |>
  fitBounds(lng1 = -74, lat1 = -34, lng2 = -34, lat2 = 5.5)

# minimalista (o que usamos daqui pra frente)
leaflet() |>
  addProviderTiles(providers$Esri.WorldGrayCanvas) |>
  fitBounds(lng1 = -74, lat1 = -34, lng2 = -34, lat2 = 5.5)


## 3.2 Mapa do Sudeste ----

### Travando o mapa no Sudeste ----
# minZoom/maxBounds impedem o usuário de "fugir" da região
mapa <- leaflet(
  options = leafletOptions(
    minZoom = 5,
    maxBounds = list(c(-26.5, -54.5), c(-13, -38.5)),   # c(lat, lng)
    maxBoundsViscosity = 1
  )
) |>
  addProviderTiles(providers$Esri.WorldGrayCanvas) |>
  setView(lng = -46.5, lat = -19.5, zoom = 6)
mapa

### Estados desenhados ----
estados <- read_state(year = 2025, showProgress = FALSE) |>
  st_transform(4326)   # lon/lat WGS84

mapa_estados <- mapa |>
  addPolygons(data = estados, color = "#444444", weight = 1, fill = FALSE)
mapa_estados


## 3.3 Marcadores ----

### Um marcador por estado ----
# st_point_on_surface garante que o ponto cai DENTRO do polígono
pontos_estados <- estados |>
  filter(abbrev_state %in% UFS) |>
  st_point_on_surface()

mapa_estados |>
  addMarkers(data = pontos_estados, popup = ~name_state)

### Dados: votos por município ----
votos_mun_raw <- read_csv2(arq_mun) |>
  filter(NR_TURNO == 1, SG_UF %in% UFS)

votos_mun <- votos_mun_raw |>
  group_by(SG_UF, CD_MUNICIPIO, NM_MUNICIPIO) |>
  summarise(votos = sum(QT_VOTOS), .groups = "drop") |>
  mutate(CHAVE = chave_nome(NM_MUNICIPIO))

# sedes municipais: um ponto por município
sedes <- read_municipal_seat(year = 2010, showProgress = FALSE) |>
  filter(abbrev_state %in% UFS) |>
  st_transform(4326)

sedes_votos <- sedes |>
  mutate(CHAVE = chave_nome(name_muni)) |>
  inner_join(votos_mun, by = c("abbrev_state" = "SG_UF", "CHAVE"))

### Quem não casou? ----
# grafia diferente entre TSE e IBGE
votos_mun |>
  anti_join(st_drop_geometry(sedes_votos),
            by = c("SG_UF" = "abbrev_state", "CHAVE"))

### Municípios agrupados (cluster) ----
mapa_estados |>
  addMarkers(
    data  = sedes_votos,
    label = ~name_muni,
    popup = ~paste0("<b>", name_muni, "/", abbrev_state, "</b><br>",
                    format(votos, big.mark = "."), " votos"),
    clusterOptions = markerClusterOptions()
  )


## 3.4 Votos por candidato ----

### Dados por candidato ----
votos_cand <- votos_mun_raw |>
  filter(!NR_VOTAVEL %in% c(95, 96, 97)) |>   # tira branco, nulo e anulado
  mutate(CHAVE = chave_nome(NM_MUNICIPIO)) |>
  group_by(SG_UF, CHAVE, NR_VOTAVEL) |>
  summarise(votos_cand = sum(QT_VOTOS), .groups = "drop") |>
  group_by(SG_UF, CHAVE) |>
  mutate(validos = sum(votos_cand)) |>        # votos válidos do município
  ungroup()

k <- 30   # metros por raiz de voto

cand_mapa <- sedes_votos |>
  select(name_muni, abbrev_state, CHAVE) |>
  inner_join(votos_cand, by = c("abbrev_state" = "SG_UF", "CHAVE")) |>
  inner_join(candidatos, by = "NR_VOTAVEL") |>   # só os 4, já com nome e cor
  mutate(candidato   = factor(nome, levels = candidatos$nome),
         r_cand      = k * sqrt(votos_cand),
         pct_validos = votos_cand / validos) |>
  arrange(desc(votos_cand))

### O mapa ----
# addCircles: raio em METROS (acompanha o zoom)
# group = ~coluna: uma camada por valor, sem precisar de for
mapa_estados |>
  addCircles(
    data        = cand_mapa,
    radius      = ~r_cand,
    group       = ~candidato,
    stroke      = FALSE,
    fillColor   = ~cor,
    fillOpacity = 0.6,
    label       = ~name_muni,
    popup       = ~paste0("<b>", name_muni, "</b><br>",
                          candidato, ": ", sprintf("%.1f%%", 100 * pct_validos),
                          " dos válidos")
  ) |>
  addLayersControl(baseGroups = candidatos$nome,
                   options = layersControlOptions(collapsed = FALSE))


## 3.5 Mapa de calor ----

### Gradientes e intensidade ----
gradientes <- list(
  "Flávio Bolsonaro" = c("#c6dbef", "#2171b5", "#08306b"),
  "Lula"             = c("#fcbba1", "#cb181d", "#67000d"),
  "Augusto Cury"     = c("#fdd0a2", "#e6550d", "#7f2704"),
  "Renan Santos"     = c("#c7e9c0", "#238b45", "#00441b")
)

# intensidade relativa: 0 = pior município do candidato, 1 = melhor
cand_mapa <- cand_mapa |>
  group_by(nome) |>
  mutate(intensidade = (pct_validos - min(pct_validos)) /
           (max(pct_validos) - min(pct_validos))) |>
  ungroup()

### Mapa de calor ----
# addHeatmap não aceita group = ~col: aqui o for é necessário
mapa_calor <- mapa_estados

for (cand in candidatos$nome) {
  mapa_calor <- mapa_calor |>
    addHeatmap(
      data       = filter(cand_mapa, nome == cand),
      intensity  = ~intensidade * 100,
      group      = cand,
      gradient   = gradientes[[cand]],
      max        = 1,    # cor mais forte
      radius     = 20,   # px
      blur       = 25,   # suavização
      minOpacity = 0.05
    )
}

mapa_calor |>
  addLayersControl(baseGroups = candidatos$nome,
                   options = layersControlOptions(collapsed = FALSE)) |>
  hideGroup(candidatos$nome[-1])   # começa só com o 1º candidato


## 3.6 Vencedor por estado ----

### Dados por estado ----
votos_uf <- read_csv2(arq_estado) |>
  filter(NR_TURNO == 1,
         SG_UF %in% UFS,
         !NR_VOTAVEL %in% c(95, 96, 97))   # só votos válidos

vencedor_uf <- votos_uf |>
  group_by(SG_UF) |>
  slice_max(QT_VOTOS, n = 1) |>
  ungroup() |>
  left_join(select(candidatos, NR_VOTAVEL, vencedor = nome), by = "NR_VOTAVEL") |>
  select(SG_UF, vencedor)

estados_venc <- estados |>
  inner_join(vencedor_uf, by = c("abbrev_state" = "SG_UF"))

### Estados coloridos pelo vencedor ----
venc <- unique(estados_venc$vencedor)

mapa_venc <- mapa |>
  addPolygons(
    data        = estados_venc,
    fillColor   = ~unname(cores[vencedor]),
    fillOpacity = 0.7,
    color       = "white",
    weight      = 1,
    label       = ~name_state,
    group       = "estados",   # liga os polígonos ao popup
    highlightOptions = highlightOptions(weight = 3, color = "#333333",
                                        bringToFront = TRUE)
  ) |>
  addLegend(position = "bottomright",
            colors   = unname(cores[venc]),
            labels   = venc,
            title    = "Vencedor no 1º turno")
mapa_venc

### Um ggplot por estado ----
grafico_uf <- function(uf) {
  d <- votos_uf |>
    filter(SG_UF == uf) |>
    left_join(select(candidatos, NR_VOTAVEL, nome), by = "NR_VOTAVEL") |>
    mutate(nome = coalesce(nome, "Outros")) |>
    group_by(nome) |>
    summarise(votos = sum(QT_VOTOS)) |>
    mutate(pct  = votos / sum(votos),
           nome = fct_reorder(nome, pct))

  ggplot(d, aes(x = pct, y = nome, fill = nome)) +
    geom_col() +
    geom_text(aes(label = scales::percent(pct, accuracy = 0.1)),
              hjust = -0.1, size = 3.5) +
    scale_fill_manual(values = c(cores, Outros = "grey60")) +
    scale_x_continuous(labels = scales::percent,
                       expand = expansion(mult = c(0, 0.25))) +
    labs(title = paste0(uf, " - % dos votos válidos (1º turno)"),
         x = NULL, y = NULL) +
    theme_minimal() +
    theme(legend.position = "none")
}

grafico_uf("MG")   # testando um antes de gerar todos

### Gráfico no popup ----
# um gráfico por estado, na MESMA ordem das linhas de estados_venc
graficos <- lapply(estados_venc$abbrev_state, grafico_uf)

mapa_venc |>
  addPopupGraphs(graficos, group = "estados", width = 320, height = 220)



# PARTE 4: ggmap - Isabela Martins =============================================

dir.create("saida_isabela/cache/osm", recursive = TRUE, showWarnings = FALSE)
dir.create("saida_isabela/figuras",   recursive = TRUE, showWarnings = FALSE)
dir.create("saida_isabela/tabelas",   recursive = TRUE, showWarnings = FALSE)

## 4.1 Importação dos dados do TSE ----
# baixar(): função comum do grupo, definida na Preparação
if (file.exists("saida_isabela/cache/presidente_2026.rds")) {
  dados_tse <- readRDS("saida_isabela/cache/presidente_2026.rds")
} else {
  dados_tse <- baixar(
    "votacao_candidato_munzona/votacao_candidato_munzona_2026.zip",
    "votacao_candidato_munzona_2026_BR.csv")
  saveRDS(dados_tse, "saida_isabela/cache/presidente_2026.rds")
}

head(dados_tse)

## 4.2 Presidente, os dois turnos e as UFs de interesse ----
ufs_interesse <- c("DF", "GO", "MT", "MS", "PR", "SC", "RS")

dados <- dados_tse %>%
  filter(ANO_ELEICAO == 2026, CD_TIPO_ELEICAO == 2, CD_CARGO == 1,
         NR_TURNO %in% c(1, 2), SG_UF %in% ufs_interesse) %>%
  mutate(regiao = ifelse(SG_UF %in% c("DF", "GO", "MT", "MS"),
                         "Centro-Oeste", "Sul")) %>%
  select(regiao, uf = SG_UF, turno = NR_TURNO,
         numero_candidato = NR_CANDIDATO, candidato = NM_URNA_CANDIDATO,
         votos_validos = QT_VOTOS_NOMINAIS_VALIDOS)

## 4.3 Votos por UF, turno e candidato ----
votos_uf <- dados %>%
  group_by(regiao, uf, turno, numero_candidato, candidato) %>%
  summarise(votos_validos = sum(votos_validos), .groups = "drop") %>%
  group_by(regiao, uf, turno) %>%
  mutate(percentual = 100 * votos_validos / sum(votos_validos)) %>%
  ungroup()

## 4.4 Limites das UFs e posição dos círculos ----
if (file.exists("saida_isabela/cache/ufs_2025.rds")) {
  ufs <- readRDS("saida_isabela/cache/ufs_2025.rds")
} else {
  ufs <- read_state(year = 2025, code_state = "all", showProgress = FALSE)
  saveRDS(ufs, "saida_isabela/cache/ufs_2025.rds")
}
ufs <- st_transform(ufs, 4326)
ufs_recorte <- ufs %>% filter(abbrev_state %in% ufs_interesse)

# st_point_on_surface escolhe um ponto dentro de cada UF para o símbolo.
# Os pontos NÃO representam locais de votação.
pontos <- st_geometry(ufs_recorte) |>
  st_transform(5880) |>
  st_point_on_surface() |>
  st_transform(4326)
xy <- st_coordinates(pontos)

coordenadas <- data.frame(uf = ufs_recorte$abbrev_state,
                          longitude = xy[, 1], latitude = xy[, 2])

# contornos em longitude e latitude para geom_polygon
geometrias <- st_cast(st_geometry(ufs_recorte), "MULTIPOLYGON")
contornos  <- as.data.frame(st_coordinates(geometrias)) %>%
  mutate(grupo = interaction(L1, L2, L3))

## 4.5 Fundo rasterizado (tiles do OpenStreetMap) ----
zoom    <- 5
colunas <- 10:11
linhas  <- 16:19

h <- curl::new_handle(
  useragent = "CE2-Mapeadores-ggmap/1.0 (academic static map; one viewport)",
  timeout = 60, followlocation = TRUE)

# baixa cada tile (renovando o cache a cada 7 dias) e monta o mosaico
partes <- vector("list", length(linhas))

for (i in seq_along(linhas)) {
  blocos <- vector("list", length(colunas))
  for (j in seq_along(colunas)) {
    nome    <- paste0(zoom, "_", colunas[j], "_", linhas[i], ".png")
    arquivo <- file.path("saida_isabela/cache/osm", nome)
    url     <- paste0("https://tile.openstreetmap.org/", zoom, "/",
                      colunas[j], "/", linhas[i], ".png")
    desatualizado <- !file.exists(arquivo) ||
      difftime(Sys.time(), file.info(arquivo)$mtime, units = "days") > 7
    if (desatualizado) curl::curl_download(url, arquivo, handle = h)

    blocos[[j]] <- as.matrix(as.raster(png::readPNG(arquivo)))
  }
  partes[[i]] <- do.call(cbind, blocos)
}

mosaico <- do.call(rbind, partes)

# recorte do mosaico no mesmo enquadramento usado nos slides
mapa_base <- as.raster(mosaico[150:839, 114:512])

# bordas do recorte na grade de pixels do zoom 5 (projeção Web Mercator)
esquerda <- 2673
direita  <- 3072
topo     <- 4245
fundo    <- 4935
tamanho_mundo <- 256 * 2^zoom

lon_esquerda <- esquerda / tamanho_mundo * 360 - 180
lon_direita  <- direita  / tamanho_mundo * 360 - 180
lat_topo     <- atan(sinh(pi * (1 - 2 * topo  / tamanho_mundo))) * 180 / pi
lat_fundo    <- atan(sinh(pi * (1 - 2 * fundo / tamanho_mundo))) * 180 / pi

# transforma o raster no objeto que o ggmap() espera
class(mapa_base) <- c("ggmap", "raster")
attr(mapa_base, "bb") <- data.frame(ll.lat = lat_fundo, ll.lon = lon_esquerda,
                                    ur.lat = lat_topo,  ur.lon = lon_direita)
attr(mapa_base, "source") <- "OpenStreetMap"
attr(mapa_base, "zoom")   <- zoom
attr(mapa_base, "attribution") <-
  "© OpenStreetMap contributors | https://www.openstreetmap.org/copyright"

saveRDS(mapa_base, "saida_isabela/cache/mapa_base_osm.rds")

## 4.6 Candidato mais votado em cada UF e turno ----
comparacao <- votos_uf %>%
  group_by(uf, turno) %>%
  filter(votos_validos == max(votos_validos)) %>%
  ungroup() %>%
  left_join(coordenadas, by = "uf") %>%
  mutate(turno_nome       = ifelse(turno == 1, "1º turno", "2º turno"),
         longitude_rotulo = longitude + ifelse(uf == "DF", 0.7, 0),
         rotulo = paste0(uf, "\n",
                         formatC(percentual, format = "f", digits = 1, decimal.mark = ","),
                         "%"))

limite_tamanho <- max(comparacao$votos_validos)

## 4.7 Mapa de símbolos proporcionais, camada por camada ----
dados_1_turno <- comparacao %>% filter(turno == 1)

mapa_original  <- ggmap(mapa_base)
mapa_suavizado <- ggmap(mapa_base, darken = c(0.75, "white"))

mapa_fundo <- mapa_suavizado +
  labs(x = NULL, y = NULL,
       caption = "© OpenStreetMap contributors | openstreetmap.org/copyright") +
  theme_bw(base_size = 13) +
  theme(axis.text = element_blank(), axis.ticks = element_blank(),
        plot.caption = element_text(hjust = 0, size = 8))

mapa_contornos <- mapa_fundo +
  geom_polygon(data = contornos, aes(x = X, y = Y, group = grupo),
               inherit.aes = FALSE, fill = NA, color = "#D55E00", linewidth = 0.5)

mapa_posicoes <- mapa_contornos +
  geom_point(data = coordenadas, aes(x = longitude, y = latitude),
             size = 3, color = "#0072B2")

mapa_circulos <- mapa_contornos +
  geom_point(data = dados_1_turno,
             aes(x = longitude, y = latitude, size = votos_validos),
             color = "#0072B2", alpha = 0.65) +
  scale_size_area(name = "Votos do mais votado", max_size = 12,
                  limits = c(0, limite_tamanho),
                  breaks = c(1000000, 3000000),
                  labels = c("1 milhão", "3 milhões")) +
  theme(legend.position = "bottom")

mapa_rotulos <- mapa_circulos +
  geom_text(data = dados_1_turno,
            aes(x = longitude_rotulo, y = latitude, label = rotulo),
            nudge_y = 1.25, size = 4.5, fontface = "bold")

### Os dois turnos lado a lado ----
mapa_comparacao <- mapa_fundo +
  geom_polygon(data = contornos, aes(x = X, y = Y, group = grupo),
               inherit.aes = FALSE, fill = NA, color = "gray55") +
  geom_point(data = comparacao,
             aes(x = longitude, y = latitude, size = votos_validos),
             color = "#0072B2", alpha = 0.65) +
  geom_text(data = comparacao,
            aes(x = longitude_rotulo, y = latitude, label = rotulo),
            nudge_y = 1.25, size = 4.5, fontface = "bold") +
  scale_size_area(name = "Votos do mais votado", max_size = 12,
                  limits = c(0, limite_tamanho),
                  breaks = c(1000000, 3000000),
                  labels = c("1 milhão", "3 milhões")) +
  facet_wrap(~turno_nome, nrow = 1) +
  labs(subtitle = paste("Mais votado:",
                        paste(unique(comparacao$candidato), collapse = ", ")),
       caption = paste0("TSE | Geração: ",
                        paste(unique(dados_tse$DT_GERACAO), collapse = ", "),
                        "\n© OpenStreetMap contributors | openstreetmap.org/copyright")) +
  theme(legend.position = "bottom")

mapa_comparacao

## 4.8 Salvar as figuras ----
ggsave("saida_isabela/figuras/mapa_posicoes.png",   mapa_posicoes,   width = 5, height = 7, dpi = 160)
ggsave("saida_isabela/figuras/mapa_fundo.png",      mapa_fundo,      width = 5, height = 7, dpi = 160)
ggsave("saida_isabela/figuras/mapa_contornos.png",  mapa_contornos,  width = 5, height = 7, dpi = 160)
ggsave("saida_isabela/figuras/mapa_circulos.png",   mapa_circulos,   width = 5, height = 7, dpi = 160)
ggsave("saida_isabela/figuras/mapa_rotulos.png",    mapa_rotulos,    width = 5, height = 7, dpi = 160)
ggsave("saida_isabela/figuras/mapa_comparacao.png", mapa_comparacao, width = 9, height = 8, dpi = 200)
write_csv(comparacao, "saida_isabela/tabelas/comparacao.csv")

## 4.9 Tabelas dos slides ----
tabela_exemplo <- comparacao %>%
  filter(uf %in% c("PR", "SC")) %>%
  arrange(turno, uf) %>%
  transmute(
    UF        = uf,
    Candidato = str_to_title(candidato),
    Turno     = paste0(turno, "º"),
    Longitude = formatC(longitude, format = "f", digits = 2, decimal.mark = ","),
    Latitude  = formatC(latitude,  format = "f", digits = 2, decimal.mark = ","),
    Votos     = formatC(votos_validos, format = "f", digits = 0,
                        big.mark = ".", decimal.mark = ","),
    `Válidos (%)` = paste0(formatC(percentual, format = "f", digits = 1,
                                   decimal.mark = ","), "%"))

tabela_pr_sc <- tabela_exemplo %>% select(UF, Turno, Votos, `Válidos (%)`)
data_geracao <- paste(unique(dados_tse$DT_GERACAO), collapse = ", ")
write_csv2(tabela_exemplo, "saida_isabela/tabelas/exemplo_slides.csv")

tabela_coordenadas <- comparacao %>%
  filter(uf == "GO") %>%
  arrange(turno) %>%
  transmute(
    UF        = uf,
    Turno     = paste0(turno, "º"),
    Longitude = formatC(longitude, format = "f", digits = 2, decimal.mark = ","),
    Latitude  = formatC(latitude,  format = "f", digits = 2, decimal.mark = ","),
    Votos     = formatC(votos_validos, format = "f", digits = 0,
                        big.mark = ".", decimal.mark = ","))

tabela_go <- comparacao %>%
  filter(uf == "GO") %>%
  arrange(turno) %>%
  transmute(
    Turno = paste0(turno, "º"),
    Votos = formatC(votos_validos, format = "f", digits = 0,
                    big.mark = ".", decimal.mark = ","),
    `Válidos (%)` = paste0(formatC(percentual, format = "f", digits = 1,
                                   decimal.mark = ","), "%"))

write_csv2(tabela_coordenadas, "saida_isabela/tabelas/coordenadas_go.csv")
write_csv2(tabela_go,          "saida_isabela/tabelas/resultado_go.csv")

## 4.10 Resultados complementares ----

### Por UF ----
totais_uf <- votos_uf %>%
  group_by(regiao, uf, turno) %>%
  summarise(total_validos = sum(votos_validos), .groups = "drop")

mais_votados <- votos_uf %>%
  group_by(regiao, uf, turno) %>%
  filter(votos_validos == max(votos_validos)) %>%
  ungroup() %>%
  select(uf, turno, mais_votado = candidato, percentual_mais_votado = percentual)

resultados_uf <- left_join(totais_uf, mais_votados, by = c("uf", "turno"))
resultados_uf

### Por região ----
votos_regiao <- dados %>%
  group_by(regiao, turno, numero_candidato, candidato) %>%
  summarise(votos_validos = sum(votos_validos), .groups = "drop") %>%
  group_by(regiao, turno) %>%
  mutate(percentual = 100 * votos_validos / sum(votos_validos)) %>%
  ungroup() %>%
  arrange(regiao, turno, desc(votos_validos))

totais_regiao <- votos_regiao %>%
  group_by(regiao, turno) %>%
  summarise(total_validos = sum(votos_validos), .groups = "drop")
totais_regiao

### Diferença entre os turnos ----
diferenca <- comparacao %>%
  select(regiao, uf, candidato, turno, percentual) %>%
  pivot_wider(names_from = turno, values_from = percentual, names_prefix = "turno_") %>%
  mutate(diferenca_pp = turno_2 - turno_1)

grafico_diferenca <- ggplot(diferenca,
                            aes(x = reorder(uf, diferenca_pp), y = diferenca_pp)) +
  geom_col(fill = "#0072B2", width = 0.65) +
  geom_text(aes(label = paste0(formatC(diferenca_pp, format = "f", digits = 1,
                                       decimal.mark = ","), " p.p.")),
            hjust = -0.15, size = 5) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(title    = "Variação do percentual do mais votado",
       subtitle = "2º turno menos 1º turno | Mesmo candidato nos dois turnos",
       x = NULL, y = "Diferença em pontos percentuais",
       caption = paste0("TSE | Geração: ",
                        paste(unique(dados_tse$DT_GERACAO), collapse = ", "))) +
  theme_bw(base_size = 15)

grafico_diferenca
