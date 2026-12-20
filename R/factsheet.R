# names and topics match nfhs5_factsheet_indicators()
.nfhs1_fs_recode <- function(design, table, file, ...) {
  d <- .NFHS1_DESIGN[[design]]
  r <- c(
    table = table, w = d[["weight"]], ws = d[["sweight"]], st = d[["state"]],
    res = d[["res"]], file = file
  )
  o <- c(...)
  r[names(o)] <- o
  r
}

.NFHS1_FS_RECODES <- list(
  pr = .nfhs1_fs_recode("household", "household_member", "household members"),
  hr = .nfhs1_fs_recode("household", "household", "households"),
  ir = .nfhs1_fs_recode("individual", "individual", "women's interviews"),
  kr = .nfhs1_fs_recode("individual", "children", "births in the last 5 years")
)

.fsi <- function(id, recode, value, pop = TRUE, type = "pct") {
  list(
    id = id, recode = recode, value = rlang::enexpr(value), pop = rlang::enexpr(pop),
    type = type
  )
}

.NFHS1_FS_SCALE <- c(ratio1000 = 1000, pct = 100, mean = 1)

.nfhs1_fs_num_den <- function(v, w, type) {
  den <- if (type == "ratio1000") rlang::expr(!!w * (1 - !!v)) else w
  list(
    num = rlang::expr(sum(ifelse(is.na(!!v) | is.na(!!w), 0, !!w * !!v), na.rm = TRUE)),
    den = rlang::expr(sum(ifelse(is.na(!!v) | is.na(!!w), 0, !!den), na.rm = TRUE))
  )
}

.nfhs1_fs_defs <- function() {
  vax <- function(x) rlang::expr(!is.na(!!rlang::sym(x)) & !!rlang::sym(x) %in% 1:3)
  c1223 <- quote(b5 == 1 & v008 - b3 >= 12 & v008 - b3 <= 23)
  dpt3 <- rlang::expr(!!vax("h3") & !!vax("h5") & !!vax("h7"))
  polio3 <- rlang::expr(!!vax("h4") & !!vax("h6") & !!vax("h8"))
  full <- rlang::expr(!!vax("h2") & !!vax("h9") & !!polio3 & !!dpt3)

  defs <- list(
    .fsi(1, "pr", hv106 %in% 1:3, hv103 == 1 & hv104 == 2 & hv105 >= 6 & hv105 < 98),
    .fsi(2, "pr", hv105 < 15, hv103 == 1),
    .fsi(3, "pr", hv104 == 2, hv103 == 1 & hv104 %in% 1:2, type = "ratio1000"),
    .fsi(7, "hr", hv206 == 1, !is.na(hv206) & hv206 %in% 0:1),
    .fsi(16, "ir", !is.na(v133) & v133 >= 10 & v133 < 98, !is.na(v133) & v133 < 98),
    .fsi(20, "ir", !is.na(v511) & v511 < 18, v012 >= 20 & v012 <= 24),
    .fsi(23, "ir", (!is.na(v201) & v201 > 0) | (!is.na(v213) & v213 == 1), v012 >= 15 & v012 <= 19),
    .fsi(28, "ir", v313 > 0, v502 == 1),
    .fsi(29, "ir", v313 == 3, v502 == 1),
    .fsi(30, "ir", v312 == 6, v502 == 1),
    .fsi(31, "ir", v312 == 7, v502 == 1),
    .fsi(32, "ir", v312 == 2, v502 == 1),
    .fsi(33, "ir", v312 == 1, v502 == 1),
    .fsi(34, "ir", v312 == 5, v502 == 1),
    .fsi(36, "ir", v626 %in% 1:2, v502 == 1),
    .fsi(37, "ir", v626 == 1, v502 == 1),
    .fsi(41, "kr", !is.na(m14) & m14 >= 4 & m14 < 98, bidx == 1),
    .fsi(50, "kr", m15 >= 20 & m15 <= 39, !is.na(m15)),
    .fsi(51, "kr", m15 >= 20 & m15 <= 29, !is.na(m15)),
    .fsi(54, "kr", !is.na(m17) & m17 == 1, TRUE),
    .fsi(55, "kr", !is.na(m17) & m17 == 1, !is.na(m15) & m15 >= 30 & m15 <= 39),
    .fsi(56, "kr", !is.na(m17) & m17 == 1, !is.na(m15) & m15 >= 20 & m15 <= 29),
    .fsi(57, "kr", !!full, !!c1223),
    .fsi(59, "kr", !!vax("h2"), !!c1223),
    .fsi(60, "kr", !!polio3, !!c1223),
    .fsi(61, "kr", !!dpt3, !!c1223),
    .fsi(62, "kr", !!vax("h9"), !!c1223),
    .fsi(81, "kr", hw5 < -200, b5 == 1 & !is.na(hw5) & hw5 < 9996),
    .fsi(82, "kr", hw11 < -200, b5 == 1 & !is.na(hw11) & hw11 < 9996),
    .fsi(84, "kr", hw8 < -200, b5 == 1 & !is.na(hw8) & hw8 < 9996)
  )
  names(defs) <- vapply(defs, function(d) as.character(d$id), character(1))
  structure(defs, derived = list())
}

# Survey variables referenced inside quoted indicator definitions
utils::globalVariables(unique(unlist(lapply(.nfhs1_fs_defs(), function(d) c(all.vars(d$value), all.vars(d$pop))))))
