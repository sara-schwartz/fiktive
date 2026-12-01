smr_window <- c(as.Date("2016-01-01"), as.Date("2023-12-31"))

test_that("smr is deterministic, joins to the population and starts on 15 May 2018", {
  schema <- fixture_schema()
  pop <- tiny_pop(schema, n = 200L, seed = 93)
  a <- suppressWarnings(generate_register("smr", pop, schema, smr_window[1], smr_window[2], seed = 93))
  b <- suppressWarnings(generate_register("smr", pop, schema, smr_window[1], smr_window[2], seed = 93))
  expect_equal(a, b)
  expect_true(nrow(a) > 0L)
  expect_true(all(a$v_cpr %in% pop$pnr))
  expect_s3_class(a$d_adm, "POSIXct")
  expect_true(all(as.Date(a$d_adm) >= as.Date("2018-05-15")))
  expect_true(all(as.Date(a$d_adm) <= smr_window[2]))
  expect_true(all(a$d_ord_start <= a$d_adm))
  expect_true(all(a$c_slettet %in% c(0L, 1L)))
  expect_true(all(a$v_adm_dosis >= 0))
})

test_that("smr c_atc holds level-5 WHO ATC codes", {
  schema <- fixture_schema()
  pop <- tiny_pop(schema, n = 200L, seed = 94)
  a <- suppressWarnings(generate_register("smr", pop, schema, smr_window[1], smr_window[2], seed = 94))
  expect_true(all(grepl("^[A-Z][0-9]{2}[A-Z]{2}[0-9]{2}$", a$c_atc)))
})

test_that("smr is empty for a window before reporting started", {
  schema <- fixture_schema()
  pop <- tiny_pop(schema, n = 50L, seed = 95)
  a <- suppressWarnings(generate_register("smr", pop, schema, as.Date("2010-01-01"), as.Date("2018-05-14"), seed = 95))
  expect_equal(nrow(a), 0L)
})
