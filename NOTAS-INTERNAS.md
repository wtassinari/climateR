# Notas de desenvolvimento (não vai para o pacote)

## API Mosqlimate
- Base: https://api.mosqlimate.org/api
- Clima diário: GET /datastore/climate/ (start, end, geocode, uf, precip_fixed, page, per_page)
  - per_page máx. 300 (valores maiores são truncados para 300)
  - campos: date, geocodigo, epiweek, temp_min/med/max, precip_min/med/max/tot, pressao_min/med/max, umid_min/med/max
  - dados desde 2000; sem start/end o padrão é 2024-01-01 a 2024-02-01
  - precip_fixed=true (padrão) entrega precipitação corrigida; após 2026-08-01 os valores são iguais
- Clima semanal: GET /datastore/climate/weekly/ (start/end em AAAASS inteiro)
- Vegetação: GET /datastore/vegetation/ (start, end, geocode, uf, collections/attributes repetidos)
  - MOD13Q1 v6.1, composições de 16 dias, atributos NDVI, EVI, NDWI, SAVI
  - campos: date, geocode, collection, attribute, mean, std, median, q25, q75, min, max
- Autenticação: header X-UID-Key; chave pessoal em https://mosqlimate.org/profile/auth (formato usuario:uuid)
- Chave de convidado: POST /api/user/create-temp-user/ → {"api_key": "guest_...", "status": "created"}
  - sem cadastro; limite de 100 requisições/dia por chave
- Limites: 10 req/s autenticado
- Observação: respostas parecem passar por cache por URL (chave inválida pode retornar 200 em URL já consultada)

## Decisões do pacote (mosqlimateR 0.1.0)
- Só clima + vegetação (pedido do usuário); infodengue/mosquito fora do escopo
- Chave: argumento api_key > opção mosqlimate.key > MOSQLIMATE_API_KEY > chave convidado automática
  (opção mosqlimate.guest = FALSE desativa; cache em mosqlimate.guest_key; renovação automática em 401)
- Paginação: 1ª página descobre total_pages; demais em paralelo (httr2, lotes de 40), throttle 10/s
- req_error(is_error = ~FALSE) para mensagens próprias em api_parse()
- Datas: AAAA-MM-DD, DD/MM/AAAA, Date; validação por round-trip
- Strings com acento em R/ usam \uXXXX (check portátil); comentários roxygen podem ter acento
- Base municipios: 5571 registros IBGE (API de localidades), inclui municipio_norm

## Verificações
- Testes: testthat (unitários + integração com NOT_CRAN=true e MOSQLIMATE_API_KEY)
- R CMD check --no-manual: Status 1 NOTE (strings UTF-8 na base de municípios)
- R 4.3.3, httr2 1.0.0 (req_throttle antigo: rate numérico)
- Artefatos: /home/ubuntu/mosqlimateR.zip, /home/ubuntu/mosqlimateR/mosqlimateR_0.1.0.tar.gz

## Versao 0.2.0: variaveis extras (Open-Meteo)
- Fonte: https://archive-api.open-meteo.com/v1/archive (ERA5 por padrao; ERA5-Land nao tem radiacao/ET0 no Open-Meteo)
- Catalogo em data-raw/openmeteo_variaveis.csv -> data/openmeteo_variaveis.rda (35 variaveis, 10 grupos)
- Nomes: radiacao_global, radiacao_global_med, radiacao_direta, radiacao_difusa, radiacao_dni,
  insolacao, et0, vento_med/max/min, vento_100_med, rajada_max, direcao_vento,
  umid_rel_med/max/min, orvalho_med, vpd_med, vpd_max, nuvens_med, pressao_msl_med, horas_chuva,
  temp_aparente_min/med/max, solo_umid_{0_7,7_28,28_100,0_100,100_255}, solo_temp_{...}
- Parametros diarios vem agregados da API; horarios (radiacao direta/difusa/DNI, vpd_med,
  vento_100_med, solo 100-255) sao somados/mediados no pacote; radiacao W/m2*h*3600/1e6 = MJ/m2
- Coordenadas: base municipios ganhou latitude/longitude (sede, IBGE 2020 via kelvins/municipios-brasileiros)
- Padroes: model="era5", timezone="UTC", cell_selection="land" (evita celula no mar em cidades litoraneas)
- Funcoes: get_climate_extra(), download_climate_extra(), climate_extra_variables()
- print() agora usa attr fonte e mostra grade/modelo/fuso
- CITATION com 3 entradas (pacote, Mosqlimate, Open-Meteo)

## Fontes externas consultadas (2026-12-11)
- ecmwfr >= 2.0 (README: https://raw.githubusercontent.com/bluegreen-labs/ecmwfr/master/README.md)
  - wf_request(request, user = "ecmwfr", transfer = TRUE, path = tempdir(), time_out = 3600, retry = 30, verbose = TRUE)
  - request: lista com dataset_short_name + parametros + target; servico inferido por guess_service()/wf_check_request()
  - wf_set_key(key = "<UUID do CDS>"); wf_get_key(); aceite da licenca no perfil do CDS
  - retorna o caminho do arquivo baixado (ou objeto R6 se transfer=FALSE)
- CDS previsao sazonal mensal: dataset "seasonal-monthly-single-levels"
  - product_type: ensemble_mean | monthly_mean; originating_centre "ecmwf"; system "5";
    variable c("2m_temperature","total_precipitation"); year; month; leadtime_month 1..7;
    area c(norte,oeste,sul,leste); data_format "netcdf"; download_format "unarchived"
  - referencias: https://cds.climate.copernicus.eu/datasets/seasonal-monthly-single-levels
    e forum https://forum.ecmwf.int/t/seasonal-forecast-monthly-statistics-on-single-levels-from-2017-to-present-product-type/1819
- SEAS5: 51 membros, horizonte 7 meses, ~36 km (ECMWF); ECMWF tambem distribui o mesmo sistema via servico proprio (MARS)
- Open-Meteo forecast: 16 dias, modelos best_match/ecmwf_ifs025/gfs_seamless/icon_seamless/meteofrance_seamless;
  aceita daily=temperature_2m_min/mean/max, precipitation_sum, precipitation_probability_max e todos os parametros do catalogo

## Estado em 2026-12-11 (climateR 0.3.0)
- get_forecast(): Open-Meteo forecast, 16 dias, formato mosqlimate_climate.
- get_forecast_seasonal(): CDS seasonal-monthly-single-levels, sistema "51"
  (operacional; "5" = hindcast ate 2022), forecastMonth 1 = mes de emissao,
  horizonte maximo 6 meses (limite do CDS para o ECMWF).
- ler_seasonal_nc() le dimensoes latitude/longitude/number/forecastMonth
  (estrutura real do CDS, conferida na documentacao de treinamento do C3S) e
  tambem tolera um eixo `time` com datas.
- compare_forecasts(): devolve so os meses previstos.
- Suite: 319 testes passando (inclui get_forecast_seasonal com wf_request
  simulado via testthat::with_mocked_bindings e NetCDF sintetico).
- R CMD check: 1 NOTE (UTF-8 nos dados).

## API sazonal do Open-Meteo (sem chave), 2026-12-12
- Base: https://seasonal-api.open-meteo.com/v1/seasonal
- Docs: https://open-meteo.com/en/docs/seasonal-forecast-api
- models=ecmwf_seas5 (funciona); models=ecmwf_ifs NAO serve previsao sazonal.
  EC46 cobre so 46 dias; SEAS5 ate 7 meses, atualizado todo dia 5.
- monthly=temperature_2m_mean (°C), precipitation_mean (mm, total do mes),
  temperature_2m_anomaly (K), precipitation_anomaly (mm)
- forecast_days ate 210; parametro cell_selection NAO e aceito (devolve vazio)
- com timezone=America/Sao_Paulo o rotulo do mes vem como 2026-11-30 para
  dezembro; com timezone=UTC vem 2026-12-01 (primeiro dia do mes) -> usar UTC
- a primeira linha e o mes da emissao corrente; ate 7 linhas
- monthly_mean NAO bate com a soma/media dos diarios do mesmo endpoint
  (produto mensal oficial do ECMWF, hindcast-based)
- CDS (fonte="cds") segue disponivel via ecmwfr para os 51 membros (max 6 meses)

## 0.4.0 (2026-12-12): classes sem o nome do Mosqlimate
- classes dos objetos: climateR_climate / climateR_vegetation
- R/compat.R repassa print/summary/plot/[ das classes antigas
  (mosqlimate_climate, mosqlimate_vegetation), para objetos salvos ate 0.3.x
- testes em tests/testthat/test-classes.R
