
<!-- README.pt-BR.md is generated from README.pt-BR.Rmd. Please edit that file -->

# welfarebR

<!-- badges: start -->

[![R-CMD-check](https://github.com/SidneyBissoli/welfarebR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/SidneyBissoli/welfarebR/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

🇺🇸 [Read in
English](https://github.com/SidneyBissoli/welfarebR/blob/master/README.md)

O welfarebR tem funções para baixar e processar dados da assistência
social brasileira em formato tidy. O pacote dá acesso fácil aos dados
de:

- **Censo SUAS**: censo anual do Sistema Único de Assistência Social
  (CRAS, CREAS, Gestão Municipal)
- **CadÚnico**: amostra desidentificada do Cadastro Único para Programas
  Sociais

Os dados vêm do Ministério do Desenvolvimento Social (MDS).

> **Projeto independente.** O welfarebR não tem vínculo com o Ministério
> do Desenvolvimento Social (MDS) nem é endossado por ele. Os dados são
> do MDS, como ele os publica.

## Instalação

Você pode instalar a versão de desenvolvimento do welfarebR a partir do
GitHub:

``` r
# install.packages("pak")
pak::pak("SidneyBissoli/welfarebR")

# ou com o remotes
# install.packages("remotes")
remotes::install_github("SidneyBissoli/welfarebR")
```

## Uso

### Censo SUAS

``` r
library(welfarebR)

# conjuntos de dados disponíveis
available_censo_suas()

# dados dos CRAS de 2017
cras_2017 <- get_censo_suas(year = 2017, questionnaire = "cras")

# só o estado de São Paulo
cras_sp <- get_censo_suas(year = 2017, questionnaire = "cras", uf = "SP")

# dicionário de variáveis
dict <- dictionary_censo_suas(year = 2017, questionnaire = "cras")
```

### CadÚnico

``` r
# anos disponíveis
available_cadunico()

# amostra do CadÚnico de 2018
cad_2018 <- get_cadunico(year = 2018)

# como objeto de desenho amostral (para a análise ponderada correta)
cad_survey <- get_cadunico(year = 2018, as_survey = TRUE)

# exemplo: estatísticas ponderadas
library(srvyr)
cad_survey |>
  summarise(mean_income = survey_mean(renda_per_capita, na.rm = TRUE))
```

### Cache

Os dados ficam em cache local por padrão, para evitar downloads
repetidos:

``` r
# pasta do cache
get_cache_dir()

# outra pasta de cache
set_cache_dir("~/my_cache")

# limpar o cache
clear_welfarebr_cache()
```

## Fontes dos dados

| Conjunto   | Descrição                                | Anos      | Fonte    |
|------------|------------------------------------------|-----------|----------|
| Censo SUAS | Censo das unidades da assistência social | 2011-2017 | MDS/SAGI |
| CadÚnico   | Amostra do Cadastro Único                | 2012-2018 | MDS/SAGI |

## Como contribuir

Contribuições são bem-vindas! Abra uma issue ou envie um pull request no
[GitHub](https://github.com/SidneyBissoli/welfarebR).

## Licença

MIT
