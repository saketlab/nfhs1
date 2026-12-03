NFHS1_JOINS <- list(
  mother_child = list(
    left = "individual",
    right = "children",
    sql = paste0(
      "SELECT i.*, c.* EXCLUDE (caseid, v000, v001, v002, v003, v004, v005, v006) ",
      "FROM individual i JOIN children c USING (caseid)"
    )
  ),
  mother_birth = list(
    left = "individual",
    right = "births",
    sql = paste0(
      "SELECT i.*, b.* EXCLUDE (caseid, v000, v001, v002, v003, v004, v005, v006) ",
      "FROM individual i JOIN births b USING (caseid)"
    )
  ),
  hh_individual = list(
    left = "household",
    right = "individual",
    sql = paste0(
      "SELECT h.*, i.* EXCLUDE (v000, v001, v002, v003, v004, v005, v006) ",
      "FROM household h JOIN individual i ON h.hv024 = i.v024 AND h.hv001 = i.v001 AND h.hv002 = i.v002"
    )
  ),
  hh_member = list(
    left = "household",
    right = "household_member",
    sql = paste0(
      "SELECT h.*, m.* EXCLUDE (hhid, hv000, hv001, hv002) ",
      "FROM household h JOIN household_member m USING (hhid)"
    )
  ),
  hh_wealth = list(
    left = "household",
    right = "wealth",
    sql = paste0(
      "SELECT h.*, w.* EXCLUDE (whhid) ",
      "FROM household h LEFT JOIN wealth w ON h.hhid = w.whhid"
    )
  ),
  children_who = list(
    left = "children",
    right = "heights_weights",
    sql = paste0(
      "SELECT c.*, hw.* EXCLUDE (hwcaseid, hwline) ",
      "FROM children c LEFT JOIN heights_weights hw ON c.caseid = hw.hwcaseid AND c.bidx = hw.hwline"
    )
  )
)

NFHS1_VIEW_NAMES <- names(NFHS1_JOINS)


register_views <- function(con) {
  available <- DBI::dbListTables(con)
  for (view_name in names(NFHS1_JOINS)) {
    spec <- NFHS1_JOINS[[view_name]]
    if (!spec$left %in% available || !spec$right %in% available) next
    tryCatch(
      DBI::dbExecute(
        con,
        sprintf(
          "CREATE OR REPLACE VIEW %s AS %s",
          DBI::dbQuoteIdentifier(con, view_name), spec$sql
        )
      ),
      error = function(e) {
        cli::cli_warn("Cannot register view {.val {view_name}}: {e$message}")
      }
    )
  }
}
