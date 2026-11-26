# Econometria I — Garimpo e baixo peso ao nascer
# Mirela Mota Tanajura e Maitê Parrela Botelho

# Como rodar: abrir "Trabalho Econometria.Rproj" (ou este script) no RStudio
# e executar o script inteiro. Estrutura de pastas:
#   Trabalho Econometria.R  -> este código
#   Bases/                  -> bases de dados de entrada
#   Resultados/             -> tabelas, figura e base final (criada pelo código)

# Pasta de trabalho: ao abrir o arquivo .Rproj, o RStudio já usa a pasta do projeto.
# Se aparecer o erro abaixo, use Session > Set Working Directory > To Source File Location.
if (!dir.exists("Bases")) stop("Pasta 'Bases' não encontrada: abra o arquivo 'Trabalho Econometria.Rproj'.")

dir_bases      <- "Bases"
dir_resultados <- "Resultados"
dir.create(dir_resultados, showWarnings = FALSE)   # cria a pasta se não existir

# Pacotes (instala só os que faltam):
pacotes <- c("readxl", "dplyr", "sidrar", "AER", "modelsummary",
             "flextable", "ggplot2")
faltam <- pacotes[!pacotes %in% rownames(installed.packages())]
options(repos = c(CRAN = "https://cloud.r-project.org"))
if (length(faltam) > 0) install.packages(faltam)

library(readxl)        # Lê planilhas do Excel
library(dplyr)         # Ferramentas para manipular tabelas
library(sidrar)        # Baixa tabelas do IBGE/SIDRA
library(AER)           # coeftest(), vcovHC(), linearHypothesis(), bptest()
library(modelsummary)  # Tabelas de regressão
library(flextable)     # Exporta tabelas para Word
library(ggplot2)       # Gráficos

#1. Municípios da Amazônia Legal (IBGE):
amz <- read_excel(file.path(dir_bases, "Municipios_da_Amazonia_Legal_2024.xls"))
head(amz)    # Mostra as 6 primeiras linhas
nrow(amz)    # Conta quantas linhas (municípios) tem

# Limpando a base para ficar apenas com colunas e mais simples:
amz <- amz %>%
  select(cod_mun   = CD_MUN,
         municipio = NM_MUN,
         uf        = SIGLA_UF,
         area_km2  = AREA_TOT) %>%
  mutate(cod_mun = as.numeric(cod_mun))   # texto -> número
head(amz)

#2. Garimpo (MapBiomas, Coleção 11):
mineracao <- read_excel(
  file.path(dir_bases, "MAPBIOMAS-BRAZIL-MINED-SUBSTANCES-MUNICIPALITY-COLLECTION_11.xlsx"),
  sheet = "MINED_SUBSTANCE")
dim(mineracao)                    # Número de linhas e de colunas
table(mineracao$CLASS_LEVEL_1)    # Tipos de mineração
table(mineracao$CLASS_LEVEL_2)    # Estado da superfície

# Calculando o garimpo de cada município
garimpo <- mineracao %>%
  filter(CLASS_LEVEL_1 == "Garimpo") %>%
  group_by(cod_mun = GEOCODE) %>%
  summarise(
    garimpo_ativo_ha = sum(y2023[CLASS_LEVEL_2 == "Solo exposto"], na.rm = TRUE),
    garimpo_total_ha = sum(y2023, na.rm = TRUE)
  )
nrow(garimpo)
head(garimpo)

# Juntando o garimpo com a lista de municípios
# Código como número, igual ao da amz
garimpo <- garimpo %>%
  mutate(cod_mun = as.numeric(cod_mun))
# Junta: mantém os 773 municípios da Amazônia Legal e traz o garimpo de quem tem
base_mun <- amz %>%
  left_join(garimpo, by = "cod_mun")

sum(!is.na(base_mun$garimpo_ativo_ha))   # Quantos acharam par no MapBiomas

# Criando a variável de garimpo
# NA -> 0 (não aparecer na planilha de mineração = nenhuma área de garimpo mapeada pelo MapBiomas)
# Cálculo da % da área do município ocupada por garimpo
base_mun <- base_mun %>%
  mutate(
    garimpo_ativo_ha = ifelse(is.na(garimpo_ativo_ha), 0, garimpo_ativo_ha),
    garimpo_total_ha = ifelse(is.na(garimpo_total_ha), 0, garimpo_total_ha),
    # 1 km² = 100 ha
    garimpo_pct       = garimpo_ativo_ha / (area_km2 * 100) * 100,
    garimpo_total_pct = garimpo_total_ha / (area_km2 * 100) * 100,
    # dummy: 1 se tem garimpo ativo, 0 se não tem
    tem_garimpo = ifelse(garimpo_ativo_ha > 0, 1, 0)
  )

summary(base_mun$garimpo_pct)
table(base_mun$tem_garimpo)

#3. Nascimentos (SINASC 2023, DataSUS):
ufs_amz <- c("AC", "AM", "AP", "MA", "MT", "PA", "RO", "RR", "TO")
arq_sinasc <- file.path(dir_bases, "sinasc_2023.rds")

# Baixa só se a cópia não estiver na pasta Bases (a cópia já vai junto com o trabalho)
if (!file.exists(arq_sinasc)) {
  # Pacote disponível só no GitHub:
  # install.packages("remotes"); remotes::install_github("rfsaldanha/microdatasus")
  library(microdatasus)
  sinasc <- fetch_datasus(year_start = 2023, year_end = 2023,
                          uf = ufs_amz,
                          information_system = "SINASC",
                          vars = c("CODMUNRES", "PESO", "CONSULTAS", "IDADEMAE"))
  saveRDS(sinasc, arq_sinasc)
}
sinasc <- readRDS(arq_sinasc)

nrow(sinasc)
head(sinasc)

# Arrumando as variáveis do SINASC
sinasc <- sinasc %>%
  mutate(
    cod_mun6  = as.numeric(CODMUNRES),
    peso      = as.numeric(PESO),
    idade_mae = as.numeric(IDADEMAE),
    idade_mae = ifelse(idade_mae == 99, NA, idade_mae),    # 99 = ignorado
    # 1 se nasceu com menos de 2.500 g
    baixo_peso = ifelse(peso < 2500, 1, 0),
    # 1 se a mãe fez 7 ou mais consultas (código 4); 9 = ignorado
    prenatal_7 = ifelse(CONSULTAS == "9", NA,
                        ifelse(CONSULTAS == "4", 1, 0))
  )

# Conferindo
summary(sinasc$peso)
mean(sinasc$baixo_peso, na.rm = TRUE)   # Proporção de baixo peso
mean(sinasc$prenatal_7, na.rm = TRUE)   # Proporção com 7+ consultas
summary(sinasc$idade_mae)

# Agregando por município de residência da mãe
sinasc_mun <- sinasc %>%
  group_by(cod_mun6) %>%
  summarise(
    nascidos        = n(),
    pct_baixo_peso  = mean(baixo_peso, na.rm = TRUE) * 100,
    pct_prenatal_7  = mean(prenatal_7, na.rm = TRUE) * 100,
    idade_mae_media = mean(idade_mae, na.rm = TRUE)
  )

nrow(sinasc_mun)
summary(sinasc_mun$pct_baixo_peso)

# Juntando SINASC com a base
base_mun <- base_mun %>%
  mutate(cod_mun6 = floor(cod_mun / 10)) %>%
  left_join(sinasc_mun, by = "cod_mun6")

# Municípios sem dado no SINASC
sum(is.na(base_mun$pct_baixo_peso))
base_mun %>% filter(is.na(pct_baixo_peso)) %>% select(municipio, uf)

#4. Controles (Censo 2022, IBGE/SIDRA):
# Baixa do SIDRA só se a cópia não estiver na pasta Bases (evita depender de internet)
arq_censo <- file.path(dir_bases, "censo_2022.rds")
if (!file.exists(arq_censo)) {
# População residente
pop   <- get_sidra(api = "/t/4714/n6/all/v/93/p/2022")
# % da população em área urbana
urb   <- get_sidra(api = "/t/9923/n6/all/v/1000093/p/2022/c1/1")
# Taxa de alfabetização (15 anos ou mais)
alf   <- get_sidra(api = "/t/9543/n6/all/v/2513/p/2022/c2/6794/c86/95251/c287/100362")
# Renda domiciliar per capita média (R$)
renda <- get_sidra(api = "/t/10295/n6/all/v/13431/p/2022/c2/6794/c86/95251/c58/95253")

nrow(pop); nrow(urb); nrow(alf); nrow(renda)
head(renda)

# Juntando Censo com a base
censo <- pop %>%
  select(cod_mun = `Município (Código)`, populacao = Valor) %>%
  left_join(urb %>% select(cod_mun = `Município (Código)`, pct_urbana = Valor),
            by = "cod_mun") %>%
  left_join(alf %>% select(cod_mun = `Município (Código)`, alfabetizacao = Valor),
            by = "cod_mun") %>%
  left_join(renda %>% select(cod_mun = `Município (Código)`, renda_pc = Valor),
            by = "cod_mun") %>%
  mutate(cod_mun = as.numeric(cod_mun))
saveRDS(censo, arq_censo)
}
censo <- readRDS(arq_censo)

# Juntando os controles na base principal
base_mun <- base_mun %>%
  left_join(censo, by = "cod_mun")

summary(base_mun[, c("populacao", "pct_urbana", "alfabetizacao", "renda_pc")])

#5. Base final:
base_final <- base_mun %>%
  filter(!is.na(pct_baixo_peso), !is.na(renda_pc)) %>%   # Tira municípios sem nascimentos ou sem dados do Censo
  select(cod_mun, municipio, uf,
         pct_baixo_peso,                                   # Dependente
         garimpo_pct, garimpo_total_pct, tem_garimpo,      # Interesse
         populacao, pct_urbana, alfabetizacao, renda_pc,   # Controles do Censo
         pct_prenatal_7, idade_mae_media,                  # Controles do SINASC
         nascidos, area_km2, garimpo_ativo_ha)             # Auxiliares

base_final <- base_final %>%
  mutate(renda_mil = renda_pc/1000) #Renda em R$ mil (para a tabela 2)
nrow(base_final)
sum(is.na(base_final))   # Tem que dar 0

#6. Estatísticas descritivas:
vars <- c("pct_baixo_peso", "garimpo_pct", "tem_garimpo",
          "populacao", "pct_urbana", "alfabetizacao", "renda_pc",
          "pct_prenatal_7", "idade_mae_media")

descritivas <- data.frame(
  media  = sapply(base_final[vars], mean),
  dp     = sapply(base_final[vars], sd),
  minimo = sapply(base_final[vars], min),
  maximo = sapply(base_final[vars], max)
)

round(descritivas, 2)

# Comparando municípios com e sem garimpo
base_final %>%
  group_by(tem_garimpo) %>%
  summarise(
    n             = n(),
    baixo_peso    = mean(pct_baixo_peso),
    renda_pc      = mean(renda_pc),
    pct_urbana    = mean(pct_urbana),
    alfabetizacao = mean(alfabetizacao),
    prenatal_7    = mean(pct_prenatal_7)
  )

# A diferença no baixo peso é estatisticamente significante?
t.test(pct_baixo_peso ~ tem_garimpo, data = base_final)

# Participação do ouro na área de garimpo ativo (amostra final, 2023)
# Substâncias garimpadas que aparecem na planilha:
table(mineracao$CLASS_NAME[mineracao$CLASS_LEVEL_1 == "Garimpo"])

ouro <- mineracao %>%
  mutate(cod_mun = as.numeric(GEOCODE)) %>%
  filter(CLASS_LEVEL_1 == "Garimpo",
         CLASS_LEVEL_2 == "Solo exposto",
         cod_mun %in% base_final$cod_mun) %>%
  summarise(
    area_ouro  = sum(y2023[grepl("ouro", CLASS_NAME, ignore.case = TRUE)], na.rm = TRUE),
    area_total = sum(y2023, na.rm = TRUE)
  ) %>%
  mutate(pct_ouro = area_ouro / area_total * 100)
ouro

# Conferência: deve dar o mesmo valor que area_total
sum(base_final$garimpo_ativo_ha)

# Persistência do garimpo: a área de 2022 é parecida com a de 2023?
persist <- mineracao %>%
  filter(CLASS_LEVEL_1 == "Garimpo", CLASS_LEVEL_2 == "Solo exposto") %>%
  group_by(cod_mun = as.numeric(GEOCODE)) %>%
  summarise(a22 = sum(y2022, na.rm = TRUE),
            a23 = sum(y2023, na.rm = TRUE)) %>%
  filter(cod_mun %in% base_final$cod_mun)

# Amostra: só os municípios da base final que aparecem na planilha de garimpo
# do MapBiomas (com garimpo ativo em algum ano da série), não os 772
nrow(persist)                               # quantos municípios entram na comparação
sum(persist$a22 == 0 & persist$a23 == 0)    # sem garimpo ativo em 2022 nem em 2023

cor(persist$a22, persist$a23)              # correlação entre as áreas de 2022 e 2023
sum(persist$a22 > 0 & persist$a23 > 0)     # municípios com garimpo nos dois anos
sum(persist$a22 > 0 & persist$a23 == 0)    # só em 2022
sum(persist$a22 == 0 & persist$a23 > 0)    # só em 2023

#7. Regressões:

# (1) Só o garimpo
m1 <- lm(pct_baixo_peso ~ garimpo_pct, data = base_final)

# (2) + controles socioeconômicos do Censo
m2 <- lm(pct_baixo_peso ~ garimpo_pct + log(populacao) + pct_urbana +
           alfabetizacao + renda_mil, data = base_final)

# (3) + controles das mães e dummies de estado
m3 <- lm(pct_baixo_peso ~ garimpo_pct + log(populacao) + pct_urbana +
           alfabetizacao + renda_mil + pct_prenatal_7 + idade_mae_media +
           factor(uf), data = base_final)

coeftest(m1, vcov = vcovHC, type = "HC1")
coeftest(m2, vcov = vcovHC, type = "HC1")
coeftest(m3, vcov = vcovHC, type = "HC1")

#8. Robustez:
# (4) Dummy: tem ou não garimpo
m4 <- lm(pct_baixo_peso ~ tem_garimpo + log(populacao) + pct_urbana +
           alfabetizacao + renda_mil + pct_prenatal_7 + idade_mae_media +
           factor(uf), data = base_final)

# (5) Garimpo total (ativo + área em revegetação)
m5 <- lm(pct_baixo_peso ~ garimpo_total_pct + log(populacao) + pct_urbana +
           alfabetizacao + renda_mil + pct_prenatal_7 + idade_mae_media +
           factor(uf), data = base_final)

# (6) Sem o pré-natal (possível "mau controle")
m6 <- lm(pct_baixo_peso ~ garimpo_pct + log(populacao) + pct_urbana +
           alfabetizacao + renda_mil + idade_mae_media +
           factor(uf), data = base_final)

coeftest(m4, vcov = vcovHC, type = "HC1")[2, ]
coeftest(m5, vcov = vcovHC, type = "HC1")[2, ]
coeftest(m6, vcov = vcovHC, type = "HC1")[2, ]
m3_sem_renda <- lm(pct_baixo_peso ~ garimpo_pct + log(populacao) + pct_urbana +
                                                   alfabetizacao + pct_prenatal_7 + idade_mae_media +
                                                   factor(uf), data = base_final)
coeftest(m3_sem_renda, vcov = vcovHC, type = "HC1")[2, ]

# Robustez: baixo peso sem os nascimentos com menos de 500 g
sinasc_mun_500 <- sinasc %>%
  filter(is.na(peso) | peso >= 500) %>%
  group_by(cod_mun6) %>%
  summarise(pct_baixo_peso_500 = mean(baixo_peso, na.rm = TRUE) * 100)

base_final <- base_final %>%
  mutate(cod_mun6 = floor(cod_mun / 10)) %>%
  left_join(sinasc_mun_500, by = "cod_mun6")
sum(is.na(base_final$pct_baixo_peso_500))   # deve dar 0

m3_500 <- lm(pct_baixo_peso_500 ~ garimpo_pct + log(populacao) + pct_urbana +
               alfabetizacao + renda_mil + pct_prenatal_7 + idade_mae_media +
               factor(uf), data = base_final)
coeftest(m3_500, vcov = vcovHC, type = "HC1")[2, ]

#9. Tabelas para o artigo:

# Tabela 1: estatísticas descritivas
tab1 <- data.frame(Variável = c("Baixo peso ao nascer (%)", "Garimpo (% da área)",
                                "Tem garimpo (dummy)", "População",
                                "População urbana (%)", "Alfabetização (%)",
                                "Renda per capita (R$)", "Pré-natal 7+ consultas (%)",
                                "Idade média da mãe"),
                   round(descritivas, 2))
names(tab1) <- c("Variável", "Média", "Desvio-padrão", "Mínimo", "Máximo")
save_as_docx(flextable(tab1), path = file.path(dir_resultados, "tabela1_descritivas.docx"))

# Tabela 2: regressões
modelos <- list("(1)" = m1, "(2)" = m2, "(3)" = m3,
                "(4)" = m4, "(5)" = m5, "(6)" = m6)

nomes <- c("garimpo_pct"       = "Garimpo (% da área)",
           "tem_garimpo"       = "Tem garimpo (dummy)",
           "garimpo_total_pct" = "Garimpo total (% da área)",
           "log(populacao)"    = "Log da população",
           "pct_urbana"        = "População urbana (%)",
           "alfabetizacao"     = "Alfabetização (%)",
           "renda_mil"          = "Renda per capita (R$ mil)",
           "pct_prenatal_7"    = "Pré-natal 7+ consultas (%)",
           "idade_mae_media"   = "Idade média da mãe",
           "(Intercept)"       = "Constante")

linha_uf <- data.frame("termo" = "Dummies de UF",
                       "(1)" = "Não", "(2)" = "Não", "(3)" = "Sim",
                       "(4)" = "Sim", "(5)" = "Sim", "(6)" = "Sim",
                       check.names = FALSE)

tab2 <- modelsummary(modelos,
                     vcov      = "HC1",
                     stars     = TRUE,
                     coef_map  = nomes,
                     gof_map   = c("nobs", "r.squared"),
                     add_rows  = linha_uf,
                     output    = "flextable")
tab2
save_as_docx(tab2, path = file.path(dir_resultados, "tabela2_regressoes.docx"))

#10. Gráfico:

# Figura 1: área de garimpo e proporção de baixo peso
fig1 <- ggplot(base_final, aes(x = garimpo_pct, y = pct_baixo_peso)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", color = "darkred") +
  labs(x = "Área com garimpo ativo (% da área do município)",
       y = "Nascidos com baixo peso (%)") +
  theme_minimal()

fig1
ggsave(file.path(dir_resultados, "figura1_garimpo_baixopeso.png"), fig1,
       width = 7, height = 4.5, dpi = 300)

# Testes F (robustos)
# (a) Todos os regressores do modelo 3 juntos (H0: todos os betas = 0)
waldtest(m3, vcov = vcovHC(m3, type = "HC1"))

# (b) Os controles do Censo juntos, no modelo 2
linearHypothesis(m2, c("log(populacao) = 0", "pct_urbana = 0",
                       "alfabetizacao = 0", "renda_mil = 0"),
                 vcov = vcovHC(m2, type = "HC1"))

# (c) As dummies de UF juntas, no modelo 3
dummies_uf <- grep("factor\\(uf\\)", names(coef(m3)), value = TRUE)
linearHypothesis(m3, paste(dummies_uf, "= 0"),
                 vcov = vcovHC(m3, type = "HC1"))

# Teste de Breusch-Pagan (H0: homocedasticidade)
bptest(m3)

# Checando se o efeito do garimpo é linear (testa o termo quadrático)
m7 <- lm(pct_baixo_peso ~ garimpo_pct + I(garimpo_pct^2) + log(populacao) +
           pct_urbana + alfabetizacao + renda_mil + pct_prenatal_7 +
           idade_mae_media + factor(uf), data = base_final)
coeftest(m7, vcov = vcovHC, type = "HC1")[2:3, ]

# Verificando se o efeito do garimpo é maior em municípios mais rurais?
m8 <- lm(pct_baixo_peso ~ tem_garimpo * pct_urbana + log(populacao) +
           alfabetizacao + renda_mil + pct_prenatal_7 + idade_mae_media +
           factor(uf), data = base_final)
coeftest(m8, vcov = vcovHC, type = "HC1")[c("tem_garimpo", "pct_urbana",
                                            "tem_garimpo:pct_urbana"), ]
# Efeito de ter garimpo em dois níveis de urbanização da amostra
urb_media <- mean(base_final$pct_urbana)               # urbanização média
urb_q1    <- quantile(base_final$pct_urbana, 0.25)     # 25% menos urbanizados
c(media = urb_media, q1 = unname(urb_q1))

# Tamanho do efeito (em pontos percentuais de baixo peso)
b <- coef(m8)
c(efeito_na_media = unname(b["tem_garimpo"] + urb_media * b["tem_garimpo:pct_urbana"]),
  efeito_no_q1    = unname(b["tem_garimpo"] + urb_q1    * b["tem_garimpo:pct_urbana"]))

# Significância de cada efeito (teste F robusto)
linearHypothesis(m8, paste0("tem_garimpo + ", urb_media, " * tem_garimpo:pct_urbana = 0"),
                 vcov = vcovHC(m8, type = "HC1"))
linearHypothesis(m8, paste0("tem_garimpo + ", urb_q1, " * tem_garimpo:pct_urbana = 0"),
                 vcov = vcovHC(m8, type = "HC1"))

# Salva a base final com todas as variáveis usadas no artigo
write.csv(base_final, file.path(dir_resultados, "base_final.csv"), row.names = FALSE)