test_that("objetos novos usam as classes climateR_*", {
  df <- data.frame(date = as.Date("2024-01-01"), geocodigo = 3304557L,
                   municipio = "Rio de Janeiro", uf = "RJ", temp_med = 25)
  attr(df, "variaveis") <- "temp_med"
  attr(df, "fonte") <- "teste"

  clim <- df
  class(clim) <- c("climateR_climate", "data.frame")
  expect_false("mosqlimate_climate" %in% class(clim))
  expect_s3_class(clim, "climateR_climate")

  veg <- df
  class(veg) <- c("climateR_vegetation", "data.frame")
  expect_s3_class(veg, "climateR_vegetation")
})

test_that("objetos antigos (classe mosqlimate_*) continuam funcionando", {
  df <- data.frame(date = as.Date("2024-01-01"), geocodigo = 3304557L,
                   municipio = "Rio de Janeiro", uf = "RJ", temp_med = 25)
  attr(df, "variaveis") <- "temp_med"
  attr(df, "fonte") <- "teste"
  old <- df
  class(old) <- c("mosqlimate_climate", "data.frame")

  expect_output(print(old), "Rio de Janeiro")
  expect_silent(s <- summary(old))
  expect_true(is.data.frame(s))
  expect_s3_class(old[1, ], "mosqlimate_climate")
})

test_that("a impressao mostra o nome da classe nova", {
  df <- data.frame(date = as.Date("2024-01-01"), geocodigo = 3304557L,
                   municipio = "Rio de Janeiro", uf = "RJ", temp_med = 25)
  attr(df, "variaveis") <- "temp_med"
  attr(df, "fonte") <- "teste"
  class(df) <- c("climateR_climate", "data.frame")

  expect_output(print(df), "<climateR_climate>")
  expect_failure(expect_output(print(df), "mosqlimate_climate"))
})
