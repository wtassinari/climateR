# climateR <img src="sticker_climateR.png" align="right" height="138" />

<!-- badges: start -->
[![Versão](https://img.shields.io/badge/vers%C3%A3o-0.4.1-blue.svg)](https://github.com/wtassinari/climateR)
[![Licença: MIT](https://img.shields.io/badge/licen%C3%A7a-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![R >= 4.1](https://img.shields.io/badge/R-%3E%3D%204.1-276DC3.svg)](https://cran.r-project.org/)
<!-- badges: end -->

O **climateR** baixa as séries por município brasileiro de dois conjuntos de dados da
[plataforma Mosqlimate](https://mosqlimate.org/) e, para o que ela não publica, de um terceiro
conjunto obtido no Open-Meteo:

| Conjunto | Endpoint | Resolução | Variáveis |
| --- | --- | --- | --- |
| **Clima** | `/api/datastore/climate/` | diária | temperatura, precipitação, pressão e umidade (reanálise Copernicus ERA5-Land) |
| **Vegetação** | `/api/datastore/vegetation/` | 16 dias | NDVI, EVI, SAVI e NDWI (MOD13Q1 v6.1, MODIS/Terra, via INPE WTSS) |
| **Extras** | Open-Meteo `archive-api` | diária | radiação, vento, ET₀, umidade e temperatura do solo, sensação térmica, nuvens, VPD e insolação (ERA5) |
| **Previsão** | Open-Meteo `forecast` | diária, até 16 dias | as mesmas variáveis, previstas, mais a probabilidade de chuva |
| **Sazonal** | Open-Meteo `seasonal` (SEAS5 do ECMWF) | mensal, até 7 meses | temperatura média, precipitação total e anomalias do modelo |

A função principal recebe o período e o município — por nome ou código IBGE — e devolve um
`data.frame` pronto para análise, já com o nome do município, a UF e a semana epidemiológica.
O pacote cuida da paginação da API, da autenticação, das novas tentativas em falhas temporárias
e da base de municípios do IBGE, de modo que o usuário não precisa montar URLs nem percorrer
páginas manualmente.

## Instalação

```r
# Via GitHub
install.packages("remotes")
remotes::install_github("wtassinari/climateR")

# A partir do arquivo .tar.gz
install.packages("climateR_0.4.1.tar.gz", repos = NULL, type = "source")
```

Dependências: `httr2` e `jsonlite`. São opcionais o `ggplot2` (gráficos) e, só para a rota do
CDS da previsão sazonal, o `ecmwfr` e o `ncdf4`.

## Autenticação

Toda requisição à API do Mosqlimate exige uma chave pessoal (`X-UID-Key`), obtida gratuitamente
na [página de perfil](https://mosqlimate.org/profile/auth).

```r
library(climateR)

mosqlimate_set_key("sua_chave_aqui")   # vale para a sessão atual
```

Para não repetir isso a cada sessão, grave a chave no `.Renviron`
(`usethis::edit_r_environ()`) como `MOSQLIMATE_API_KEY=sua_chave_aqui`. O pacote procura a chave
nesta ordem: argumento `api_key` da função, opção `mosqlimate.key`, variável de ambiente
`MOSQLIMATE_API_KEY`.

**Sem cadastro:** se nenhuma chave estiver configurada, o pacote pede sozinho uma chave
temporária de convidado na primeira chamada e a reaproveita na sessão, renovando-a se expirar:

```r
library(climateR)
clima <- get_climate("2023-01-01", "2023-03-31", municipio = "Seropedica")
#> Nenhuma chave configurada: usando uma chave temporária de convidado (limite de 100 requisições por dia).
#>   Para ampliar o limite, crie sua conta em <https://mosqlimate.org/profile/auth> e use mosqlimate_set_key().
```

O limite de convidado é de 100 requisições por dia, o que atende a poucos municípios e períodos
curtos (cada página de 300 registros consome uma requisição). Para trabalho regular, use a chave
da conta; para desativar o modo convidado, `options(mosqlimate.guest = FALSE)`. A função
`create_guest_key()` continua disponível para renovar a chave manualmente.

**Chave nenhuma:** as funções de previsão (`get_forecast()` e `get_forecast_seasonal()`) não
consultam o Mosqlimate e não pedem cadastro. As duas usam o Open-Meteo, cuja API é aberta; só a
rota opcional do CDS, na previsão sazonal, exige token.

## Clima diário

```r
library(climateR)

# 1. Confira o nome do município (aceita sem acento e com pequenos erros)
search_municipio("Seropedica")
#>   geocodigo    municipio uf     uf_nome  regiao distancia correspondencia
#> 1   3305554 Seropédica RJ Rio de Janeiro Sudeste         0          exata

# 2. Baixe o período desejado
clima <- get_climate(
  start_date = "2023-01-01",
  end_date   = "2023-12-31",
  municipio  = "Seropedica"
)

clima
#> <climateR_climate> dados: ERA5-Land (Copernicus), media municipal
#>   Período: 2023-01-01 a 2023-12-31
#>   Municípios: 1 (Seropédica - RJ)
#>   Variáveis: 13 (temp_min, temp_med, temp_max, precip_min, precip_med,
#>   precip_max, precip_tot, pressao_min, pressao_med, pressao_max, umid_min,
#>   umid_med, umid_max)
#>   Linhas: 365 | valores ausentes: 0
#>   Download: 2026-12-10 11:28 | precipitação corrigida
```

Parâmetros úteis:

| Argumento | Para quê serve |
| --- | --- |
| `geocode` | código IBGE (escalar ou vetor), alternativa ao nome |
| `municipio` | nome do município, com ou sem acento |
| `uf` | desfaz ambiguidade de nomes; sozinha, baixa todos os municípios do estado |
| `variables` | nomes (`"temp_med"`) ou grupos (`"temperatura"`, `"chuva"`, `"pressao"`, `"umidade"`) |
| `complete` | `TRUE` gera série contínua, com `NA` nos dias sem registro |
| `precip_fixed` | `FALSE` recupera os valores de precipitação antigos (miscalculados) |
| `parallel` | `FALSE` baixa página por página, útil para depurar |

O resultado traz uma linha por município e dia:

| Coluna | Descrição |
| --- | --- |
| `date` | data (`Date`) |
| `geocodigo` | código IBGE do município |
| `municipio`, `uf` | nome do município e sigla da UF |
| `epiweek` | semana epidemiológica ISO (`AAAASS`) |
| `temp_min`, `temp_med`, `temp_max` | temperatura diária mínima, média e máxima (°C) |
| `precip_min`, `precip_med`, `precip_max`, `precip_tot` | precipitação diária (mm); `precip_tot` é o total acumulado |
| `pressao_min`, `pressao_med`, `pressao_max` | pressão ao nível do mar (atm) |
| `umid_min`, `umid_med`, `umid_max` | umidade relativa (%) |

![Séries climáticas diárias do Rio de Janeiro em 2023](man/figures/README-clima.png)

```r
plot(clima)                                    # painel com todas as variáveis
plot(clima, variables = "precip_tot")          # só a chuva
plot(clima, type = "calor", variables = "temp_med")  # matriz de dias
summary(clima)                                 # estatísticas por variável
export_climate(clima, "clima.csv", sep = ";", dec = ",")
```

Vários municípios ao mesmo tempo funcionam do mesmo jeito:

```r
capitais <- get_climate(
  start_date = "2022-01-01",
  end_date   = "2022-12-31",
  geocode    = c(3304557, 3550308, 3106200),  # Rio, São Paulo, Belo Horizonte
  variables  = "temperatura"
)
```

## Radiação, vento e solo

O Mosqlimate entrega temperatura, chuva, pressão e umidade. As demais variáveis usadas em
modelos de dengue, fogo ou produtividade agrícola — radiação, vento, evapotranspiração,
umidade do solo, sensação térmica — vêm da mesma reanálise ERA5, mas por outra porta: a API de
arquivo do [Open-Meteo](https://open-meteo.com/en/docs/historical-weather-api), que não exige
cadastro nem chave.

```r
library(climateR)

# 35 variáveis em um catálogo: radiacao, vento, solo, et0, umidade, ...
climate_extra_variables()

extra <- get_climate_extra(
  start_date = "2023-01-01",
  end_date   = "2023-12-31",
  municipio  = "Campinas",
  variables  = c("radiacao", "vento", "solo_umidade", "et0")
)

extra
#> <climateR_climate> dados: Open-Meteo / ERA5 (Copernicus)
#>   Período: 2023-01-01 a 2023-12-31
#>   Municípios: 1 (Campinas - SP)
#>   Variáveis: 17 (radiacao_global, radiacao_global_med, radiacao_direta,
#>   radiacao_difusa, radiacao_dni, insolacao, vento_med, vento_max, vento_min,
#>   vento_100_med, rajada_max, direcao_vento, solo_umid_0_7, solo_umid_7_28,
#>   solo_umid_28_100, solo_umid_0_100, solo_umid_100_255)
#>   Linhas: 365 | valores ausentes: 0
#>   Download: 2026-12-10 12:16
#>   Grade: -23.00, -47.00 (682 m) | modelo era5 | fuso UTC
```

O objeto tem a mesma classe e as mesmas colunas de identificação (`date`, `geocodigo`,
`municipio`, `uf`, `epiweek`), então `print()`, `summary()`, `plot()`, `export_climate()` e a
indexação por colunas funcionam sem mudança.

![Radiação, ET₀, vento e umidade do solo em Campinas, 2023](man/figures/README-extra.png)

Os grupos aceitos em `variables` são `radiacao`, `vento`, `umidade`, `temperatura`,
`evapotranspiracao`, `solo_umidade`, `solo_temperatura`, `nuvens`, `pressao` e `chuva`; o
atalho `"solo"` pega as duas camadas de solo e `"todos"` (padrão) baixa o catálogo inteiro.

| Variável | Unidade | Observação |
| --- | --- | --- |
| `radiacao_global` | MJ/m²/dia | soma diária da radiação global horizontal |
| `radiacao_direta`, `radiacao_difusa`, `radiacao_dni` | MJ/m²/dia | somadas a partir da série horária |
| `insolacao` | h | horas de sol direto (definição da OMM) |
| `et0` | mm/dia | evapotranspiração de referência FAO-56 |
| `vento_med`, `vento_max`, `vento_min`, `rajada_max` | m/s | vento a 10 m |
| `vento_100_med` | m/s | vento na altura de aerogeradores |
| `direcao_vento` | graus | 0° = norte, 90° = leste |
| `umid_rel_med`, `umid_rel_max`, `umid_rel_min` | % | umidade relativa a 2 m |
| `orvalho_med`, `temp_aparente_min/med/max` | °C | ponto de orvalho e sensação térmica |
| `vpd_med`, `vpd_max` | kPa | déficit de pressão de vapor |
| `nuvens_med` | % | cobertura de nuvens |
| `pressao_msl_med` | hPa | pressão ao nível do mar |
| `horas_chuva` | h | horas com precipitação |
| `solo_umid_*` | m³/m³ | 0-7, 7-28, 28-100, 0-100 e 100-255 cm |
| `solo_temp_*` | °C | mesmas camadas |

Três diferenças em relação ao Mosqlimate valem registro. O valor representa a célula da grade
mais próxima da sede municipal, não a média sobre o polígono do município. O padrão
`cell_selection = "land"` evita que municípios litorâneos, como o Rio de Janeiro, caiam numa
célula de oceano sem chuva. E o ERA5-Land servido pelo Open-Meteo não traz radiação nem ET₀,
por isso o padrão é `model = "era5"`; quem escolher `model = "era5_land"` recebe um aviso.

O dia é fechado em UTC por padrão; use `timezone = "America/Sao_Paulo"` para acompanhar o
horário local. Como cada município custa uma requisição, baixar um estado inteiro é rápido, mas
o Open-Meteo pede uso não comercial e atribuição (CC BY 4.0).

## Previsão (16 dias)

A série histórica termina ontem; o futuro imediato vem da API de previsão do Open-Meteo, que
devolve até 16 dias no mesmo formato da série do Mosqlimate — mesma classe, mesmas colunas de
identificação, `print()`, `plot()` e `export_climate()` sem ajuste.

```r
library(climateR)

# 16 dias para o Rio de Janeiro, restrito ao município (nome ou código IBGE)
prev <- get_forecast(geocode = 3304557, variables = c("temperatura", "chuva"))
prev
#> <climateR_climate> dados: Open-Meteo / previsão - melhor modelo disponível (ECMWF IFS, GFS e outros)
#>   Período: 2026-12-11 a 2026-12-26
#>   Municípios: 1 (Rio de Janeiro - RJ)
#>   Variáveis: 9 (temp_min, temp_med, temp_max, precip_tot, prob_chuva, horas_chuva, temp_aparente_min, temp_aparente_med, temp_aparente_max)
#>   Linhas: 16 | valores ausentes: 0
#>   Download: 2026-12-11 12:50
#>   Previsão: horizonte de 16 dia(s)
#>   Grade: -22.95, -43.22 (11 m) | modelo best_match | fuso America/Sao_Paulo
#>          date geocodigo      municipio uf epiweek temp_min temp_med temp_max ...
#>  2026-12-11   3304557 Rio de Janeiro RJ  202650     24.8     27.6     32.6 ...
#>  2026-12-12   3304557 Rio de Janeiro RJ  202650     23.7     25.5     27.6 ...
```

O catálogo de 40 variáveis sai em `forecast_variables()` e aceita os mesmos grupos de
`get_climate_extra()` (`temperatura`, `chuva`, `vento`, `solo`, ...). Além das variáveis da
série histórica, a previsão traz `prob_chuva` (probabilidade de chuva, %), que não existe para
o passado.

```r
get_forecast(municipio = "Seropedica", days = 7, past_days = 3)   # 3 dias para trás + 7 à frente
get_forecast(uf = "RJ", variables = "chuva", model = "ecmwf_ifs025")
```

Três observações. O horizonte máximo é de 16 dias, limite da própria API. O dia é fechado no
fuso de `timezone` (padrão `America/Sao_Paulo`), enquanto a série histórica usa UTC — uma
diferença de até 3 horas no fechamento diário. E a previsão é determinística: um valor por
variável e dia, que muda a cada atualização do modelo; para incerteza, o caminho é o conjunto
sazonal abaixo ou a comparação entre modelos (`model = c(...)` em chamadas separadas).

## Previsão sazonal (até 7 meses, sem cadastro)

Para além dos 16 dias, o pacote baixa a previsão sazonal mensal do SEAS5 — o sistema sazonal do
ECMWF, 51 membros, até 7 meses — pela API sazonal do Open-Meteo, que não pede cadastro nem chave:

```r
sazonal <- get_forecast_seasonal(municipio = "Rio de Janeiro", meses = 6)
sazonal
#> <climateR_climate> dados: Open-Meteo / SEAS5 (ECMWF)
#>   Período: 2026-12-01 a 2027-05-01
#>   Municípios: 1 (Rio de Janeiro - RJ)
#>   Variáveis: 2 (temp_med, precip_tot)
#>   Linhas: 6 | valores ausentes: 0
#>   Download: 2026-12-12 07:57
#>   Sazonal: emissão 2026-12 | horizonte de 6 mês(es)
#>   Grade: -22.90, -43.33 (11 m) | modelo ecmwf_seas5 | fuso UTC

sazonal[, c("date", "temp_med", "temp_anom_modelo", "precip_tot",
            "precip_anom_modelo")]
#>         date temp_med temp_anom_modelo precip_tot precip_anom_modelo
#>   2026-12-01     25.9              0.9      233.2               27.7
#>   2027-01-01     27.0              1.2      209.2               -2.0
#>   2027-02-01     27.0              1.1      188.3               15.5
#>   2027-03-01     26.3              1.4      150.4              -21.9
#>   2027-04-01     24.8              1.5      122.8               18.6
#>   2027-05-01     22.8              1.2       82.8               17.1
```

A primeira linha é o mês da emissão corrente. `temp_anom_modelo` e `precip_anom_modelo` são as
anomalias que o próprio ECMWF calcula em relação à climatologia do modelo (hindcast do mesmo
SEAS5): valores positivos indicam meses previstos mais quentes ou mais chuvosos que o normal
daquele sistema, e não que o ano médio observado.

O lado a lado com a série histórica fica com `compare_forecasts()`, que monta a climatologia
mensal a partir do `get_climate()` e calcula as anomalias em relação ao observado:

```r
clima <- get_climate("2016-01-01", "2025-12-31", geocode = 3304557,
                     variables = c("temperatura", "precipitacao"))

compare_forecasts(clima, sazonal)
#> <climate_comparison> previsão x climatologia
#>   Emissão: 2026-12
#>   Climatologia: 2016 a 2025 (10 anos)
#>
#>  mes  mes_nome temp_obs temp_prev temp_anom chuva_obs chuva_prev chuva_anom n_anos
#>   12  Dezembro     25.3      25.9       0.6     154.1      233.2       79.1     10
#>    1   Janeiro     26.4      27.0       0.6     200.2      209.2        9.0     10
#>    2 Fevereiro     26.4      27.0       0.6     157.4      188.3       30.9     10
#>    3     Março     25.7      26.3       0.6     156.9      150.4       -6.5     10
#>    4     Abril     23.7      24.8       1.1      99.9      122.8       22.9     10
#>    5      Maio     21.7      22.8       1.1      60.8       82.8       22.0     10
```

As linhas seguem a ordem do horizonte, mesmo quando ele cruza o ano, e `base = 2021:2025`
restringe os anos da climatologia.

### Direto do CDS, com os 51 membros

Quem quiser os membros individuais do conjunto (e não só a média) pode ir direto ao Climate Data
Store do Copernicus com `fonte = "cds"`, que usa o pacote `ecmwfr`:

```r
install.packages(c("ecmwfr", "ncdf4"))
ecmwfr::wf_set_key(key = "seu_token_do_cds")   # UUID do perfil do CDS, não a senha

com_membros <- get_forecast_seasonal(geocode = 3304557, meses = 6,
                                     membros = TRUE, fonte = "cds")
com_membros[, c("date", "temp_med", "temp_p10", "temp_p90")]
```

Nessa rota é preciso aceitar as licenças da previsão sazonal no perfil do CDS ("Licence to use
Copernicus Products" e "Additional licence to use non European contributions"), o horizonte vai
até 6 meses e o valor vem da célula de 1 grau mais próxima da sede (o CDS reamostra o SEAS5, que
roda a cerca de 36 km). O pedido usa `system = "51"`, o SEAS5 operacional — o `"5"` é o hindcast,
que para em 2022 —, e o `forecastMonth` 1 é o próprio mês de emissão. A temperatura chega em
kelvin e a chuva em metro por segundo; o pacote converte para °C e para milímetros no mês,
usando o número de dias de cada mês.

As duas rotas devolvem o mesmo objeto `climateR_climate`, então `compare_forecasts()` e
`plot()` funcionam sem ajuste em ambas.

## Vegetação

O endpoint de vegetação segue a mesma lógica, com a diferença de que os dados são composições
de 16 dias — cerca de 23 observações por ano, não uma por dia.

```r
ndvi <- get_vegetation(
  start_date = "2021-01-01",
  end_date   = "2023-12-31",
  municipio  = "Rio de Janeiro",
  attributes = c("NDVI", "EVI")
)

ndvi
#> <climateR_vegetation> índices de vegetação - MOD13Q1 v6.1 (MODIS/Terra)
#>   Período: 2021-01-01 a 2023-12-31
#>   Municípios: 1 (Rio de Janeiro - RJ)
#>   Índices: EVI, NDVI
#>   Linhas: 138 | valores ausentes: 0
```

O formato padrão é longo (`date`, `geocodigo`, `municipio`, `uf`, `collection`, `attribute` e a
estatística escolhida). Com `wide = TRUE`, cada índice vira uma coluna:

```r
ndvi_largo <- get_vegetation(
  start_date = "2021-01-01",
  end_date   = "2023-12-31",
  municipio  = "Rio de Janeiro",
  attributes = c("NDVI", "EVI", "NDWI", "SAVI"),
  wide       = TRUE
)
head(ndvi_largo)
```

![Índices de vegetação do Rio de Janeiro, 2021-2023](man/figures/README-vegetacao.png)

As estatísticas espaciais calculadas sobre os pixels de cada município são `mean` (padrão),
`std`, `median`, `q25`, `q75`, `min` e `max`; escolha com `statistic = c("mean", "std")`.

## Semana epidemiológica

As duas bases podem ser integradas pela coluna `epiweek`/`semana`, já que o Mosqlimate organiza
os dados de vigilância nessa unidade:

```r
clima$semana <- date_to_epiweek(clima$date)
veg$semana   <- date_to_epiweek(veg$date)

clima_semana <- aggregate(cbind(temp_med, precip_tot) ~ semana, clima, mean)
veg_semana   <- aggregate(mean ~ semana, veg[veg$attribute == "NDVI", ], mean)

painel <- merge(clima_semana, veg_semana, by = "semana")
cor(painel$temp_med, painel$mean)   # ex.: 0,36 para o Rio em 2021-2023
```

Há também `get_climate_weekly()`, que consulta a série semanal já agregada pela plataforma
(médias semanais de temperatura e umidade e total de chuva).

## Funções

| Função | O que faz |
| --- | --- |
| `get_climate()` / `download_climate()` | série climática diária por município |
| `get_climate_extra()` / `download_climate_extra()` | radiação, vento, solo e demais variáveis via Open-Meteo |
| `get_climate_weekly()` | série climática semanal (`AAAASS`) |
| `get_vegetation()` | índices de vegetação, formato longo ou largo |
| `get_forecast()` / `download_forecast()` | previsão diária de até 16 dias via Open-Meteo |
| `get_forecast_seasonal()` / `download_forecast_seasonal()` | previsão sazonal mensal do SEAS5 (Open-Meteo, sem chave; CDS com `fonte = "cds"`) |
| `compare_forecasts()` | previsão x climatologia do `get_climate()`, mês a mês |
| `search_municipio()` | busca municípios por nome, tolerante a acentos e erros |
| `list_municipios()` | lista a base do IBGE por UF ou trecho do nome |
| `climate_variables()`, `climate_variables_weekly()`, `climate_extra_variables()`, `forecast_variables()`, `seasonal_variables()`, `vegetation_indices()`, `vegetation_statistics()` | dicionários de variáveis |
| `mosqlimate_set_key()`, `mosqlimate_key()`, `mosqlimate_has_key()`, `create_guest_key()` | autenticação |
| `date_to_epiweek()` | converte datas em semana epidemiológica |
| `print()`, `summary()`, `plot()` | inspeção e visualização |
| `export_climate()` | grava CSV (com metadados JSON) ou RDS |

## Notas sobre a API

A API devolve no máximo 300 itens por página, por isso o pacote consulta a primeira página para
descobrir o total e baixa as demais em paralelo, respeitando cerca de 10 requisições por segundo.
Contas autenticadas têm esse limite; chaves de convidado ficam em 100 requisições por dia.
Períodos longos com muitos municípios geram muitas páginas, então vale dividir a consulta por
ano ou por UF.

Os dados de precipitação passaram por uma correção: até 2026-08-01, os valores calculados pela
rotina antiga estavam deslocados por causa da convenção de acumulação do ERA5-Land. O padrão
`precip_fixed = TRUE` entrega os valores corrigidos; `FALSE` mantém os antigos para
reprodutibilidade de análises anteriores.

## Fonte e citação

Os dados são públicos e fornecidos pela plataforma Mosqlimate, que agrega por município a
reanálise ERA5-Land do Copernicus (clima) e o produto MOD13Q1 do MODIS/Terra via INPE WTSS
(vegetação). As variáveis extras vêm do Open-Meteo, que redistribui o ERA5 e o ERA5-Land como
séries por ponto sob licença CC BY 4.0. Ao usar o pacote em trabalhos, cite também a plataforma:

> GANEM, Fabiana et al. Mosqlimate: a platform to providing automatable access to data and
> forecasting models for arbovirus disease. arXiv:2410.18945, 2024.
> <https://doi.org/10.48550/arXiv.2410.18945>

E o pacote:

> TASSINARI, Wagner. climateR: acesso a dados climáticos e de vegetação do Mosqlimate por
> município. Versão 0.4.1. 2026. Software. <https://github.com/wtassinari/climateR>

Se usar `get_forecast()` ou `get_forecast_seasonal()`, cite também o C3S:

> Copernicus Climate Change Service (C3S). Seasonal forecast monthly statistics on single
> levels. ECMWF. <https://doi.org/10.24381/cds.68dd14c3>

Se usar `get_climate_extra()`, cite também:

> Zippenfenig, P. Open-Meteo.com Weather API. 2023. <https://open-meteo.com>

## Licença

MIT © Wagner Tassinari
