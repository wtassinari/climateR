# climateR 0.4.1

* As saídas deixaram de citar o nome do Mosqlimate. O cabeçalho do `print()`
  mostra `dados: ERA5-Land (Copernicus), media municipal` e o aviso de
  download ficou `Baixando clima diario (ERA5-Land, media por municipio)`.
* Os títulos e legendas do `plot()` passaram a descrever o produto
  (ERA5-Land, MODIS MOD13Q1) em vez da plataforma.
* As mensagens de erro de autenticação continuam citando a API do Mosqlimate,
  porque é ela que pede a chave.

# climateR 0.4.0

* As classes dos objetos deixaram de carregar o nome do Mosqlimate: agora são
  `climateR_climate` (série diária) e `climateR_vegetation` (índices de
  vegetação). O cabeçalho do `print()` mostra `<climateR_climate>`.
* Compatibilidade: objetos salvos nas versões 0.1 a 0.3.x, com as classes
  antigas `mosqlimate_climate` e `mosqlimate_vegetation`, continuam
  imprimindo, resumindo, plotando e sendo indexados.
* As funções de autenticação `mosqlimate_set_key()`, `mosqlimate_key()` e
  `mosqlimate_has_key()` mantêm o nome, porque se referem à chave da API do
  Mosqlimate.

# climateR 0.3.3

* Mensagem de inicialização com a versão carregada e o padrão da previsão
  sazonal, para identificar na hora uma instalação antiga que ainda ia
  direto ao CDS.

# climateR 0.3.2

* `fonte = "cds"` avisa na hora, antes de contatar o CDS, quando não há token
  configurado, e lembra que `fonte = "open-meteo"` (o padrão) não precisa de
  cadastro.

# climateR 0.3.1

* `get_forecast_seasonal()` passou a usar, por padrão, a API sazonal do
  Open-Meteo (`fonte = "open-meteo"`), que serve as estatísticas mensais do
  SEAS5 sem cadastro e sem chave, com horizonte de até 7 meses e as anomalias
  em relação à climatologia do modelo (`temp_anom_modelo`,
  `precip_anom_modelo`).
* O CDS continua disponível com `fonte = "cds"` (exige `ecmwfr` e token) e é
  o único caminho para os 51 membros individuais.
* `compare_forecasts()` mantém a ordem do horizonte, inclusive quando ele
  cruza o ano.

# climateR 0.3.0

* Pacote renomeado de `mosqlimateR` para `climateR`; a classe dos objetos
  continua `mosqlimate_climate` e as funções existentes não mudaram de nome.
* `get_forecast()`: previsão diária de até 16 dias por município brasileiro,
  via API de previsão do Open-Meteo, no mesmo formato da série histórica.
  Novas variáveis: `temp_min`, `temp_med`, `temp_max`, `precip_tot` e
  `prob_chuva`; opções `days`, `past_days`, `model` e `cell_selection`.
* `forecast_variables()`: catálogo das 40 variáveis previstas.
* `get_forecast_seasonal()`: previsão sazonal mensal do C3S (SEAS5) pelo CDS,
  via `ecmwfr`, com até 6 meses, temperatura média e precipitação total (e
  percentis 10 e 90 com `membros = TRUE`).
* `compare_forecasts()`: previsão x climatologia do `get_climate()`, mês a
  mês, com anomalias de temperatura e chuva.
* `climate_extra_variables()` ganhou as colunas `arquivo` e `previsao`, que
  dizem em qual porta do Open-Meteo cada variável existe.
* `print()` mostra a fonte, o horizonte da previsão ou o mês de emissão da
  previsão sazonal.

# climateR 0.1.0

* Versão inicial.
* `get_climate()`: série climática diária por município (temperatura,
  precipitação, pressão e umidade) com paginação paralela e preenchimento
  opcional de dias ausentes.
* `get_climate_weekly()`: série semanal por semana epidemiológica.
* `get_vegetation()`: índices de vegetação (NDVI, EVI, SAVI, NDWI) do MOD13Q1,
  em formato longo ou largo.
* `search_municipio()`, `list_municipios()` e base `municipios` com os 5.570
  municípios do IBGE.
* `mosqlimate_set_key()`, `mosqlimate_key()`, `mosqlimate_has_key()` e
  `create_guest_key()` para autenticação.
* Métodos `print()`, `summary()`, `plot()` e `export_climate()`.
