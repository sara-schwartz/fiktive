mfr_from <- as.Date("2008-01-01")
mfr_to <- as.Date("2010-12-31")

schema_names <- function(schema, register) {
  vapply(schema$registers[[register]]$columns, function(col) col$name, character(1))
}

test_that("mfr is Levendefoedte event_from_person on cpr_barn", {
  schema <- fixture_schema()
  expect_identical(schema$registers$mfr$one_row_per, "event_from_person")
  expect_identical(schema$registers$mfr$join_keys, "cpr_barn")
  expect_true(isTRUE(schema$registers$mfr$deprecated))
  expect_match(schema$registers$mfr$name, "Levendefoedte", fixed = TRUE)
  # Schema relationship names BEF key `pnr`; register has no `pnr` column.
  expect_false("pnr" %in% schema_names(schema, "mfr"))
  # Births must reach the MFR window: the children are people in the population.
  pop <- generate_background_population(
    n = 400L, seed = 71, schema = schema,
    birth_from = as.Date("1950-01-01"), birth_to = as.Date("2010-12-31")
  )
  a <- generate_register("mfr", pop, schema, mfr_from, mfr_to, seed = 71)
  b <- generate_register("mfr", pop, schema, mfr_from, mfr_to, seed = 71)
  expect_equal(a, b)
  expect_true(all(names(a) %in% schema_names(schema, "mfr")))
  expect_true(nrow(a) > 0L)
  # Primary join_keys: map carefully to population (BEF.pnr rehearsal).
  expect_true(all(a$cpr_barn %in% pop$pnr))
  expect_false("pnr" %in% names(a))
  expect_true(all(a$foedselsdato >= mfr_from & a$foedselsdato <= mfr_to))
  # foedselsdato is the child's own birth date.
  birth <- pop$foed_dag[match(a$cpr_barn, pop$pnr)]
  expect_equal(a$foedselsdato, birth)
  expect_equal(a$foedselsaar, as.character(format(a$foedselsdato, "%Y")))
  # Mother and father are people in the population, so they join to bef.
  expect_type(a$cpr_moder, "character")
  expect_true(all(a$cpr_moder %in% pop$pnr))
  expect_true(all(a$cpr_fader %in% pop$pnr))
  # Bare role=code with no code_system → typed noise (do not invent lists).
  expect_type(a$koen_barn, "character")
  expect_type(a$levende_eller_doedfoedt, "character")
  expect_type(a$markoer_kejsersnit, "character")
  expect_type(a$laengde_barn, "character") # live type is character — honour it
  expect_type(a$vaegt_barn, "double")
  expect_type(a$gestationsalder_dage, "double")
  # bmi_moder / vaegt_moder coverage from 2003 — filled in 2008-2010 window
  expect_false(all(is.na(a$bmi_moder)))
  expect_false(all(is.na(a$vaegt_moder)))
})

test_that("mfr empty outside 1997-2018 coverage; no post-2018 invent", {
  schema <- fixture_schema()
  pop <- tiny_pop(schema, n = 12L, seed = 72)
  early <- generate_register(
    "mfr", pop, schema,
    as.Date("1990-01-01"), as.Date("1995-12-31"),
    seed = 72
  )
  expect_equal(nrow(early), 0L)
  expect_true(all(c("cpr_barn", "foedselsdato", "cpr_moder") %in% names(early)))
  late <- generate_register(
    "mfr", pop, schema,
    as.Date("2019-01-01"), as.Date("2024-12-31"),
    seed = 72
  )
  expect_equal(nrow(late), 0L)
})

test_that("mfr column coverage blanks pre-1998 amnioinfusion and pre-2003 BMI", {
  schema <- fixture_schema()
  # The children are people born in the window, so the population needs births
  # in 1997 (and mothers old enough then).
  pop <- generate_background_population(
    n = 400L, seed = 73, schema = schema,
    birth_from = as.Date("1950-01-01"), birth_to = as.Date("1997-12-31")
  )
  out <- generate_register(
    "mfr", pop, schema,
    as.Date("1997-01-01"), as.Date("1997-12-31"),
    seed = 73
  )
  expect_true(nrow(out) > 0L)
  if (nrow(out)) {
    expect_true(all(is.na(out$amnioinfusion)))
    expect_true(all(is.na(out$bmi_moder)))
    expect_true(all(is.na(out$vaegt_moder)))
    expect_false(all(is.na(out$vaegt_barn)))
    expect_false(all(is.na(out$markoer_kejsersnit)))
  }
})

test_that("lab_dm_forsker is implemented after STEP 6c", {
  expect_true("lab_dm_forsker" %in% fiktive:::.IMPLEMENTED_EVENTS)
})

test_that("mfr mothers are women of childbearing age with real repeat births and twins", {
  schema <- fixture_schema()
  pop <- generate_background_population(
    n = 6000L, seed = 74, schema = schema,
    birth_from = as.Date("1940-01-01"), birth_to = as.Date("2018-12-31")
  )
  m <- generate_register("mfr", pop, schema, as.Date("1997-01-01"), as.Date("2018-12-31"), seed = 74)
  expect_true(nrow(m) > 500L)
  mother <- match(m$cpr_moder, pop$pnr)
  father <- match(m$cpr_fader, pop$pnr)
  expect_true(all(pop$koen[mother] == 2L))
  expect_true(all(pop$koen[father] == 1L))
  age <- fiktive:::age_years(pop$foed_dag[mother], m$foedselsdato)
  expect_true(all(age >= 15 & age <= 49))
  # One delivery = one mother on one date; twins share both.
  delivery <- paste(m$cpr_moder, m$foedselsdato)
  per_delivery <- table(delivery)
  expect_true(any(per_delivery == 2L))
  share_multiple <- mean(per_delivery > 1L)
  expect_true(share_multiple > 0.005 && share_multiple < 0.05)
  # Some mothers have more than one delivery, at least a year apart.
  d <- unique(data.frame(mother = m$cpr_moder, date = m$foedselsdato))
  d <- d[order(d$mother, d$date), ]
  expect_true(any(duplicated(d$mother)))
  gaps <- diff(d$date)[d$mother[-1] == d$mother[-nrow(d)]]
  expect_true(all(gaps >= 365))
})
