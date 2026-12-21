test_that("a base de municipios tem o tamanho esperado", {
  expect_true(nrow(municipios) >= 5570)
  expect_true(all(c("geocodigo", "municipio", "uf", "regiao") %in% names(municipios)))
  expect_equal(sort(unique(municipios$uf)), sort(c(
    "AC", "AL", "AP", "AM", "BA", "CE", "DF", "ES", "GO", "MA", "MT", "MS",
    "MG", "PA", "PB", "PR", "PE", "PI", "RJ", "RN", "RS", "RO", "RR", "SC",
    "SP", "SE", "TO"
  )))
})

test_that("search_municipio encontra nomes exatos", {
  r <- search_municipio("Rio de Janeiro")
  expect_equal(r$geocodigo[1], 3304557L)
  expect_equal(r$correspondencia[1], "exata")
})

test_that("search_municipio ignora acentos e caixa", {
  expect_equal(search_municipio("sao paulo")$geocodigo[1], 3550308L)
  expect_equal(search_municipio("BRASILIA")$geocodigo[1], 5300108L)
  expect_equal(search_municipio("Seropedica")$geocodigo[1], 3305554L)
})

test_that("search_municipio filtra por UF", {
  r <- search_municipio("Bonito", uf = "MS")
  expect_equal(nrow(r), 1L)
  expect_equal(r$geocodigo, 5002209L)
})

test_that("search_municipio devolve vazio quando nao encontra", {
  r <- search_municipio("Xyzabc")
  expect_equal(nrow(r), 0L)
  expect_true(all(c("geocodigo", "municipio", "distancia") %in% names(r)))
})

test_that("resolve_municipios aceita codigo, nome e UF", {
  expect_equal(resolve_municipios(geocode = 3304557)$municipio, "Rio de Janeiro")
  expect_equal(resolve_municipios(municipio = "Niteroi")$uf, "RJ")

  rj <- resolve_municipios(uf = "RJ")
  expect_true(nrow(rj) > 80)
  expect_true(all(rj$uf == "RJ"))
})

test_that("resolve_municipios aponta ambiguidade e nome desconhecido", {
  expect_error(resolve_municipios(municipio = "Bonito"), "ambiguo")
  expect_error(resolve_municipios(municipio = "Xyzabc"), "nao encontrado")
  expect_error(resolve_municipios(), "Informe o municipio")
})

test_that("list_municipios filtra por UF e nome", {
  sp <- list_municipios(uf = "SP")
  expect_true(nrow(sp) > 600)

  serra <- list_municipios(nome = "serra")
  expect_true(all(grepl("serra", serra$municipio, ignore.case = TRUE)))
})
