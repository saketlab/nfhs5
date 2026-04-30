# Internal: canonical join topology for NFHS5 (never changes between survey rounds)
#
# Each entry: left table, right table, SQL SELECT defining the view.
# Views are registered in nfhs5_connect(). No data is copied.
NFHS5_JOINS <- list(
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
  mother_couple = list(
    left = "individual",
    right = "couples",
    sql = paste0(
      "SELECT i.*, c.* EXCLUDE (caseid, v000, v001, v002, v003, v004, v005, v006) ",
      "FROM individual i JOIN couples c USING (caseid)"
    )
  ),
  hh_individual = list(
    left = "household",
    right = "individual",
    sql = paste0(
      "SELECT h.*, i.* EXCLUDE (v000, v001, v002, v003, v004, v005, v006) ",
      "FROM household h JOIN individual i ON h.hv001 = i.v001 AND h.hv002 = i.v002"
    )
  ),
  hh_member = list(
    left = "household",
    right = "household_member",
    sql = paste0(
      "SELECT h.*, m.* EXCLUDE (hhid, hv000, hv001, hv002) ",
      "FROM household h JOIN household_member m USING (hhid)"
    )
  )
)

# Names of all pre-joined views (used by nfhs5_tables() to classify output)
NFHS5_VIEW_NAMES <- names(NFHS5_JOINS)


# Register all pre-joined views on an open DuckDB connection.
# Called from nfhs5_connect() after parquet views are registered.
# Skips any view whose source tables are not present (e.g. if couples.parquet is missing).
register_views <- function(con) {
  available <- DBI::dbListTables(con)
  for (view_name in names(NFHS5_JOINS)) {
    spec <- NFHS5_JOINS[[view_name]]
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
        cli::cli_warn("Could not register view {.val {view_name}}: {e$message}")
      }
    )
  }
}
