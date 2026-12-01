test_that("ftbarn and mfr name the same parents", {
  schema <- fixture_schema()
  pop <- generate_background_population(
    n = 600L, seed = 93, schema = schema,
    birth_from = as.Date("1940-01-01"), birth_to = as.Date("2010-12-31")
  )
  f <- suppressWarnings(generate_register("ftbarn", pop, schema, as.Date("1997-01-01"), as.Date("2010-12-31"), seed = 93))
  m <- generate_register("mfr", pop, schema, as.Date("1997-01-01"), as.Date("2010-12-31"), seed = 93)
  expect_true(nrow(f) > 0L)
  expect_true(all(f$PNR %in% pop$pnr))
  expect_equal(f$FOED_DAG, pop$foed_dag[match(f$PNR, pop$pnr)])
  expect_true(all(f$MOR1 %in% pop$pnr))
  k <- match(m$cpr_barn, f$PNR)
  expect_equal(f$MOR1[k], m$cpr_moder)
  expect_equal(f$FAR1[k], m$cpr_fader)
})
