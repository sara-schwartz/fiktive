# SMR (Sygehusmedicinregisteret): medicine given or dispensed at public
# hospitals, one row per administration. Columns from the guide's smr.yaml,
# which follows Sundhedsdatastyrelsen's data declaration for SMR (June 2026).
#
# The generic column draw gives the structure; this file sets the columns that
# must agree with each other or with the declaration:
#   - d_adm: a datetime inside the window, never before 15 May 2018, when the
#     regions started reporting (declaration, section 1.2). The other
#     datetimes are placed around it so they read in a sensible order.
#   - c_slettet: 0 (not deleted) or 1 (deleted), the two values the
#     declaration gives (section 4.1.31).
#   - v_adm_dosis: dose 0 occurs, since several regions reported planned but
#     not given administrations with dose 0 (section 4.1.18).
# `c_atc` comes from the WHO ATC catalogue through the schema's code_system,
# drawn evenly like every code list in fiktive.
#
# Uncited, plausible-tier choices: 1.5 administrations per person over the
# window (the same rate fiktive uses for LMDB), 2% deleted rows, 5% dose 0,
# and doses spread evenly on a log scale from 0.1 to 1000. No published source
# gives any of these for SMR.

.SMR_START <- as.Date("2018-05-15")
.SMR_PER_PERSON <- 1.5
.SMR_DELETED_SHARE <- 0.02
.SMR_DOSE_0_SHARE <- 0.05

generate_smr <- function(population, schema, spec, from, to, seed) {
  pop <- validate_population(population)
  from <- as_date1(from)
  to <- as_date1(to)
  if (is.na(from) || is.na(to) || to < from) {
    stop("`from` must be a Date on or before `to`.", call. = FALSE)
  }
  win <- clip_requested_window(from, to, effective_coverage(spec, schema))
  win$from <- max(win$from, .SMR_START) # coverage is by month; reporting began on the 15th
  with_rng_seed(seed, {
    if (!nrow(pop) || win$to < win$from) {
      return(empty_from_spec(spec))
    }
    # Administrations per person, each on a day inside the person's own part
    # of the window (not before birth).
    k <- stats::rpois(nrow(pop), .SMR_PER_PERSON)
    lo <- pmax(pop$foed_dag, win$from)
    k[lo > win$to] <- 0L
    who <- rep(seq_len(nrow(pop)), k)
    if (!length(who)) {
      return(empty_from_spec(spec))
    }
    span <- as.integer(win$to - lo[who])
    day <- lo[who] + floor(stats::runif(length(who)) * (span + 1))
    rows <- tibble::tibble(
      pnr = pop$pnr[who],
      foed_dag = pop$foed_dag[who],
      koen = pop$koen[who],
      event_date = as.Date(day),
      referencetid = as.Date(day)
    )
    tbl <- emit_schema_table(spec, rows, schema)

    n <- nrow(rows)
    adm <- as.POSIXct(rows$event_date, tz = "UTC") + floor(stats::runif(n) * 24 * 3600)
    days <- function(max_days) floor(stats::runif(n) * max_days * 24 * 3600)
    dose <- round(exp(stats::runif(n, log(0.1), log(1000))), 2)
    dose[stats::runif(n) < .SMR_DOSE_0_SHARE] <- 0

    set <- function(col, value) {
      if (col %in% names(tbl)) tbl[[col]] <<- coerce_schema_type(value, spec_col_type(spec, col))
    }
    set("v_cpr", rows$pnr)
    set("d_adm", adm)
    set("d_ord_start", adm - days(14))          # the order starts before the administration
    set("d_ord_slut", adm + days(30))           # and ends after it
    set("d_oprettet", adm)
    set("d_aendret", adm + days(1))
    set("d_omkostning_srip", adm - days(365))   # the last known purchase price
    set("c_slettet", as.integer(stats::runif(n) < .SMR_DELETED_SHARE))
    set("v_adm_dosis", dose)
    tbl
  })
}
