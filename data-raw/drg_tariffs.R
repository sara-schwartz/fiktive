# Builds inst/extdata/drg-takster-2026.csv from Sundhedsdatastyrelsen's
# published DRG tariff list for 2026 ("DRG-takster 2026", linked from
# https://sundhedsdatastyrelsen.dk/data-og-registre/sundhedsoekonomi/drg/drg-takster).
# The tariff of a DRG group is the hospitals' average operating cost in that
# group. Keeps the group code, the 2026 and 2025 tariffs (kr.) and the 2026
# trim point (bed days covered by the tariff). Run by hand; needs readxl.

url <- "https://sundhedsdatastyrelsen.dk/Media/638998265504041700/DRG-takster%202026.xlsx"
xlsx <- tempfile(fileext = ".xlsx")
utils::download.file(url, xlsx, mode = "wb")
x <- readxl::read_excel(xlsx)
out <- data.frame(
  drg = x[["DRG 2026"]],
  tariff_2026 = x[["TAKST 2026"]],
  tariff_2025 = suppressWarnings(as.numeric(x[["TAKST 2025"]])), # new groups have none
  trim_point_2026 = suppressWarnings(as.integer(x[["TRIMPUNKT 2026"]]))
)
utils::write.csv(out, "inst/extdata/drg-takster-2026.csv", row.names = FALSE, na = "")
