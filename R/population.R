#' Generate a stable background population
#'
#' One row per person. The same `pnr` always has the same `foed_dag`,
#' `koen`, and `familie_id`. People persist across time; this is not a
#' yearly random sample. `pnr` is a joinable character code (zero-padded).
#' It is not a CPR number and carries no checksum or validity claim.
#'
#' `familie_id` groups people into households (structural noise only --
#' sizes are a fixed, undocumented, made-up distribution, not a real DST
#' household-size statistic; who ends up together carries no family-graph
#' meaning, e.g. no encoded "these two are spouses"). It exists so a
#' household-grain register (`faik`) shares real, joinable household ids
#' with person-grain registers (`bef`) generated from the same population,
#' instead of each drawing its own independent, disconnected ids.
#'
#' About 2% of births are twins: two neighbouring `pnr`s with the same
#' `foed_dag` (20.9 twin deliveries per 1,000, Denmark 2010, Heino et al.
#' 2016, doi:10.1371/journal.pone.0149252). The MFR generator uses them as
#' twin deliveries with one mother.
#'
#' @param n Number of people.
#' @param seed Optional RNG seed. Restored on exit.
#' @param schema Schema from [load_registers_schema()]. Required: `koen` is sampled from `code-systems/koen.yaml`. `NULL` is a SCHEMA GAP.
#' @param birth_from,birth_to Date bounds on birth date (inclusive). Default
#'   1940-01-01 to 2007-12-31. Cannot be combined with `age_min`/`age_max`.
#' @param age_min,age_max Age in whole years (inclusive) at `reference_date`,
#'   as a friendlier alternative to `birth_from`/`birth_to` (e.g.
#'   `age_min = 65` for a retirement-age cohort). Default `0`/`100` when only
#'   one of the pair is given. Cannot be combined with `birth_from`/`birth_to`.
#' @param reference_date Date the `age_min`/`age_max` window is measured
#'   from. Default `Sys.Date()`. Ignored unless `age_min`/`age_max` is used.
#' @param ... Unused; reserved.
#'
#' @return A tibble with `pnr`, `foed_dag`, `koen`, and `familie_id`.
#' @export
generate_background_population <- function(n, seed = NULL, schema = NULL,
                                            birth_from = NULL, birth_to = NULL,
                                            age_min = NULL, age_max = NULL,
                                            reference_date = NULL, ...) {
  n <- as.integer(n)
  if (length(n) != 1L || is.na(n) || n < 1L) {
    stop("`n` must be a positive integer.", call. = FALSE)
  }
  age_given <- !is.null(age_min) || !is.null(age_max)
  birth_given <- !is.null(birth_from) || !is.null(birth_to)
  if (age_given && birth_given) {
    stop(
      "Use either `age_min`/`age_max` or `birth_from`/`birth_to`, not both.",
      call. = FALSE
    )
  }
  if (age_given) {
    ref <- as_date1(reference_date %||% Sys.Date())
    age_min <- as.integer(age_min %||% 0L)
    age_max <- as.integer(age_max %||% 100L)
    if (age_min < 0L || age_max < age_min) {
      stop("`age_max` must be >= `age_min`, both >= 0.", call. = FALSE)
    }
    # Oldest allowed (age_max) was born the day after ref - (age_max + 1)
    # years; youngest allowed (age_min) was born on ref - age_min years.
    birth_from <- ref - lubridate::years(age_max + 1L) + 1L
    birth_to <- ref - lubridate::years(age_min)
  } else {
    birth_from <- as_date1(birth_from %||% as.Date("1940-01-01"))
    birth_to <- as_date1(birth_to %||% as.Date("2007-12-31"))
  }
  if (birth_to < birth_from) {
    stop("`birth_to` must be on or after `birth_from`.", call. = FALSE)
  }

  with_rng_seed(seed, {
    pnr <- sprintf("%08d", seq_len(n))
    span <- as.integer(birth_to - birth_from)
    foed_dag <- birth_from + sample.int(span + 1L, n, replace = TRUE) - 1L
    koen_keys <- koen_lookup_keys(schema)
    koen <- as.integer(sample_koen(koen_keys, n))
    familie_id <- assign_familie_ids(n)
    # Drawn last, so koen and familie_id are the same as before twins existed.
    foed_dag <- make_twins(foed_dag)
    tibble::tibble(
      pnr = pnr,
      foed_dag = as.Date(foed_dag),
      koen = koen,
      familie_id = familie_id
    )
  })
}

# Twins: a share of the people get the same birth date as the person with the
# pnr just before theirs. Two neighbouring pnrs with the same foed_dag are one
# twin delivery; that is how the MFR generator (generate_mfr()) finds them.
# Rate: 20.9 twin deliveries per 1,000 deliveries in Denmark in 2010 (Heino et
# al. 2016, PLoS One 11(3):e0149252, doi:10.1371/journal.pone.0149252,
# Table 1). Triplets (0.1 per 1,000 there) are left out.
# With D deliveries and a twin share p, there are D * (1 + p) people and
# D * p pairs, so the number of pairs is n * p / (1 + p).
.TWIN_DELIVERY_SHARE <- 20.9 / 1000

make_twins <- function(foed_dag) {
  n <- length(foed_dag)
  n_pairs <- round(n * .TWIN_DELIVERY_SHARE / (1 + .TWIN_DELIVERY_SHARE))
  if (n < 2L || n_pairs < 1L) {
    return(foed_dag)
  }
  # Pairs are (1, 2), (3, 4), ...: never overlapping, so no one is in two pairs.
  first <- 2L * sample.int(n %/% 2L, n_pairs) - 1L
  foed_dag[first + 1L] <- foed_dag[first]
  foed_dag
}

# Groups n people into households, structural noise only (see
# generate_background_population()'s own doc for why sizes/membership carry
# no real-world meaning). Sizes drawn from a small fixed, made-up
# distribution (not a cited DST statistic) so most households have more
# than one member -- the point is real, shared, joinable ids across
# households, not realistic household composition.
.FAMILIE_SIZE_VALUES <- 1:5
.FAMILIE_SIZE_WEIGHTS <- c(0.35, 0.30, 0.15, 0.12, 0.08)

assign_familie_ids <- function(n) {
  sizes <- integer(0)
  total <- 0L
  while (total < n) {
    batch <- sample(
      .FAMILIE_SIZE_VALUES, max(10L, (n - total) %/% 2L + 5L),
      replace = TRUE, prob = .FAMILIE_SIZE_WEIGHTS
    )
    sizes <- c(sizes, batch)
    total <- sum(sizes)
  }
  cum <- cumsum(sizes)
  n_hh <- which(cum >= n)[[1]]
  sizes <- sizes[seq_len(n_hh)]
  sizes[[n_hh]] <- sizes[[n_hh]] - (cum[[n_hh]] - n)
  hh_ids <- sprintf("H%07d", sample.int(10000000L, n_hh, replace = FALSE) - 1L)
  rep(hh_ids, times = sizes)
}

# koen.yaml's own reader_note: sex is derived deterministically from the CPR
# number (even digit = female, odd = male), so a real delivery essentially
# never contains DST's residual `9` ("Uoplyst") code even though the
# classification defines it as valid. Draw the schema's binary sex codes
# (1/2) evenly and keep any other lookup keys (9, or a future addition) as a
# rare residual rather than uniform across the whole lookup.
sample_koen <- function(keys, n) {
  binary <- keys[keys %in% c(1L, 2L)]
  residual <- keys[!keys %in% c(1L, 2L)]
  if (!length(binary)) {
    return(as.integer(sample(keys, n, replace = TRUE)))
  }
  if (!length(residual)) {
    return(as.integer(sample(binary, n, replace = TRUE)))
  }
  weights <- c(
    rep(0.999 / length(binary), length(binary)),
    rep(0.001 / length(residual), length(residual))
  )
  as.integer(sample(c(binary, residual), n, replace = TRUE, prob = weights))
}

koen_lookup_keys <- function(schema) {
  if (is.null(schema) || is.null(schema$code_systems)) {
    schema_gap(
      "schema for `koen`",
      "a schema from load_registers_schema() with code-systems/koen.yaml"
    )
  }
  cs <- schema$code_systems[["koen"]]
  if (is.null(cs)) {
    schema_gap(
      "code system `koen`",
      "code-systems/koen.yaml with a lookup of sex codes"
    )
  }
  keys <- lookup_keys(cs)
  if (is.null(keys) || !length(keys)) {
    schema_gap(
      "code system `koen` lookup",
      "lookup keys in code-systems/koen.yaml"
    )
  }
  as.integer(keys)
}
