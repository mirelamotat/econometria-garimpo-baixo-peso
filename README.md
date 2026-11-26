# Garimpo e baixo peso ao nascer na Amazônia Legal

Trabalho de Econometria I — Maitê Parrela Botelho e Mirela Mota Tanajura (2026).

## Como rodar

1. Baixe o repositório (botão **Code → Download ZIP**) e descompacte.
2. Abra `Trabalho Econometria.Rproj` no RStudio (ou abra diretamente `Trabalho Econometria.R`).
3. Execute o script inteiro (**Ctrl+Shift+Enter**).

O script instala os pacotes que faltarem, lê as bases da pasta `Bases/` e grava as tabelas, a figura e a base final na pasta `Resultados/` (criada automaticamente). Não é preciso internet: as cópias do SINASC e do Censo já estão em `Bases/`.

## Estrutura

| Pasta/arquivo | Conteúdo |
|---|---|
| `Trabalho Econometria.R` | Código completo: construção da base, estatísticas, regressões, testes, tabelas e figura |
| `Bases/Municipios_da_Amazonia_Legal_2024.xls` | Municípios da Amazônia Legal e área territorial (IBGE, 2024) |
| `Bases/MAPBIOMAS-...-COLLECTION_11.xlsx` | Área minerada por município, tipo e ano (MapBiomas, Coleção 11) |
| `Bases/sinasc_2023.rds` | Microdados de nascidos vivos 2023 (SINASC/DATASUS, via `microdatasus`) |
| `Bases/censo_2022.rds` | População, % urbana, alfabetização e renda por município (Censo 2022, via `sidrar`) |
| `Resultados/` | Tabela 1, Tabela 2, Figura 1 e base final (`base_final.csv`), gerados pelo código |
