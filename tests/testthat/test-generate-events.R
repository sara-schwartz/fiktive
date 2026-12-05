from <- as.Date("2008-01-01")
to <- as.Date("2010-12-31")

test_that("dod is at most one death per person, after birth, columns subset", {
  schema <- fixture_schema()
  pop <- tiny_pop(schema, seed = 1)
  a <- generate_register("dod", pop, schema, from, to, seed = 31)
  b <- generate_register("dod", pop, schema, from, to, seed = 31)
  expect_equal(a, b)
  schema_names <- vapply(schema$registers$dod$columns, function(col) col$name, character(1))
  expect_true(all(names(a) %in% schema_names))
  expect_equal(anyDuplicated(a$pnr), 0L)
  if (nrow(a)) {
    birth <- pop$foed_dag[match(a$pnr, pop$pnr)]
    expect_true(all(a$doddato >= birth))
    expect_true(all(a$doddato >= from & a$doddato <= to))
    expect_equal(a$alder_haend, {
      year_diff <- as.integer(format(a$doddato, "%Y")) - as.integer(format(birth, "%Y"))
      before <- format(a$doddato, "%m-%d") < format(birth, "%m-%d")
      year_diff - as.integer(before)
    })
  }
})

test_that("empty dod table is valid", {
  schema <- fixture_schema()
  pop <- tiny_pop(schema, seed = 2)
  empty <- generate_register("dod", pop, schema, "1960-01-01", "1960-12-31", seed = 1)
  expect_equal(nrow(empty), 0L)
  expect_true(all(c("pnr", "doddato") %in% names(empty)))
})

test_that("lmdb events join pnr, ATC WHO-form, cpr_kom/cpr_reg character+kom/reg", {
  skip_if_not_installed("codeCollection")
  schema <- fixture_schema()
  pop <- tiny_pop(schema, n = 40L, seed = 3)
  lmdb <- generate_register("lmdb", pop, schema, from, to, seed = 41)
  schema_names <- vapply(schema$registers$lmdb$columns, function(col) col$name, character(1))
  expect_true(all(names(lmdb) %in% schema_names))
  expect_true(all(lmdb$pnr %in% pop$pnr))
  if (nrow(lmdb)) {
    expect_true(all(lmdb$eksd >= from & lmdb$eksd <= to))
    expect_equal(lmdb$year, as.integer(format(lmdb$eksd, "%Y")))
    expect_type(lmdb$atc, "character")
    expect_true(all(nchar(lmdb$atc) == 7L))
    expect_equal(lmdb$atc1, substr(lmdb$atc, 1L, 1L))
    expect_type(lmdb$apk, "double")
    expect_type(lmdb$cpr_kom, "character")
    expect_type(lmdb$cpr_reg, "character")
    expect_true(all(lmdb$cpr_kom %in% names(schema$code_systems$kom$lookup)))
    expect_true(all(lmdb$cpr_reg %in% names(schema$code_systems$reg$lookup)))
  }
})

test_that("lmdb rows follow person-years (about 10 a year), not a fixed count per person", {
  # Before, every person got rpois(1.5) prescriptions whatever the window, so a
  # 30-year cohort had about as many as a 1-year one.
  skip_if_not_installed("codeCollection")
  counts <- event_counts("lmdb", 2000L, years = rep(3, 2000L))
  expect_equal(mean(counts), 30, tolerance = 0.05)
  expect_equal(event_counts("lmdb", 3L, years = c(0, 0, 0)), c(0L, 0L, 0L))

  schema <- fixture_schema()
  pop <- tiny_pop(schema, n = 40L, seed = 3)
  one <- generate_register("lmdb", pop, schema, as.Date("2010-01-01"), as.Date("2010-12-31"), seed = 41)
  three <- generate_register("lmdb", pop, schema, from, to, seed = 41)
  expect_gt(nrow(three), 2 * nrow(one))
})

test_that("vnds uses indud_kode lookup, not mixed with successors, empty is valid", {
  schema <- fixture_schema()
  pop <- tiny_pop(schema, n = 40L, seed = 4)
  vnds <- generate_register("vnds", pop, schema, from, to, seed = 51)
  schema_names <- vapply(schema$registers$vnds$columns, function(col) col$name, character(1))
  expect_true(all(names(vnds) %in% schema_names))
  expect_false("vnds_ind" %in% names(vnds))
  if (nrow(vnds)) {
    expect_true(all(vnds$indud_kode %in% c("I", "U")))
    expect_true(all(vnds$haend_dato >= from & vnds$haend_dato <= to))
    expect_type(vnds$indud_land, "character")
  }
  empty <- generate_register("vnds", pop, schema, "1960-01-01", "1960-12-31", seed = 1)
  expect_equal(nrow(empty), 0L)
})

# vnds_ind is now implemented -- see test-generate-events-extra.R for its
# happy-path coverage (it used to be a deliberately-unimplemented register).
