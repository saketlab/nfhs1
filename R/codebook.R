#' Build a codebook tibble
#'
#' Returns one row per variable with its label and value labels collapsed into a
#' readable string. Use `table` to restrict to one table; omit for all tables.
#'
#' @param con Connection from [nfhs1_connect()].
#' @param table Table name, or `NULL` for all tables.
#' @param browse Open the result in the RStudio viewer (`DT::datatable()`) or
#'   fall back to `utils::View()`. Default `TRUE` in interactive sessions.
#' @param include_empty Include DHS recode slots India did not field
#'   (labels beginning `na - `, which are 100% missing). Default `FALSE`.
#'
#' @return Tibble with columns `table`, `variable`, `variable_label`,
#'   `n_values`, `value_labels`. `value_labels` is a semicolon-separated string
#'   (`"1=Urban; 2=Rural"`); empty for continuous or CMC variables.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs1_connect("~/data/nfhs1")
#'
#' # All variables, interactive viewer
#' nfhs1_codebook(con)
#'
#' # One table, returned as a tibble
#' nfhs1_codebook(con, table = "individual", browse = FALSE)
#'
#' # Search within the result
#' nfhs1_codebook(con, browse = FALSE) |>
#'   dplyr::filter(grepl("education", variable_label, ignore.case = TRUE))
#' }
nfhs1_codebook <- function(con, table = NULL, browse = interactive(),
                           include_empty = FALSE) {
  inner_filter <- if (!is.null(table)) "WHERE table_name = ?" else ""
  outer_filter <- if (!is.null(table)) "WHERE v.table_name = ?" else ""
  if (!include_empty) {
    outer_filter <- paste0(
      if (nzchar(outer_filter)) paste(outer_filter, "AND ") else "WHERE ",
      "v.", NA_SLOT_SQL
    )
  }
  params <- if (!is.null(table)) list(table, table) else list()

  q <- sprintf("
    SELECT
      v.table_name AS \"table\",
      v.variable,
      v.variable_label,
      COALESCE(agg.n_values, 0) AS n_values,
      COALESCE(agg.value_labels, '') AS value_labels
    FROM labels.meta_variable_labels v
    LEFT JOIN (
      SELECT table_name, variable,
             COUNT(*) AS n_values,
             STRING_AGG(CAST(value AS INTEGER) || '=' || label, '; '
                        ORDER BY value) AS value_labels
      FROM labels.meta_value_labels
      %s
      GROUP BY table_name, variable
    ) agg ON v.table_name = agg.table_name AND v.variable = agg.variable
    %s
    ORDER BY v.table_name, v.variable
  ", inner_filter, outer_filter)

  cb <- tibble::as_tibble(DBI::dbGetQuery(con, q, params = params))

  if (browse) {
    .browse_codebook(cb)
  }

  cb
}


.browse_codebook <- function(cb) {
  if (requireNamespace("DT", quietly = TRUE)) {
    print(DT::datatable(
      cb,
      filter    = "top",
      rownames  = FALSE,
      options   = list(pageLength = 25, scrollX = TRUE),
      caption   = paste("NFHS-1 codebook -", nrow(cb), "variables")
    ))
  } else {
    utils::View(cb, title = "NFHS-1 codebook")
  }
  invisible(cb)
}


#' Write an HTML codebook file
#'
#' Renders the codebook to a self-contained HTML file, grouped by table, with
#' one section per variable showing its label and value labels.
#'
#' @param con Connection from [nfhs1_connect()].
#' @param file Output path. Default `"nfhs1_codebook.html"` in the working
#'   directory.
#' @param table Table name to include, or `NULL` for all tables.
#' @param open Open the file in the default browser after writing. Default
#'   `TRUE` in interactive sessions.
#'
#' @return `file` invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs1_connect("~/data/nfhs1")
#' out <- tempfile(fileext = ".html")
#' nfhs1_render_codebook(con, out, open = FALSE)
#' nfhs1_render_codebook(con, tempfile(fileext = ".html"),
#'   table = "individual", open = FALSE
#' )
#' }
nfhs1_render_codebook <- function(con,
                                  file = "nfhs1_codebook.html",
                                  table = NULL,
                                  open = interactive()) {
  cb <- nfhs1_codebook(con, table = table, browse = FALSE)

  lines <- c(
    "<!DOCTYPE html>",
    "<html><head>",
    "<meta charset='UTF-8'>",
    "<title>NFHS-1 Codebook</title>",
    "<style>",
    "  body { font-family: sans-serif; max-width: 960px; margin: 2em auto; font-size: 14px; }",
    "  h1   { font-size: 1.4em; }",
    "  h2   { font-size: 1.1em; border-bottom: 1px solid #ccc; padding-bottom: 4px; margin-top: 2em; }",
    "  table { border-collapse: collapse; width: 100%; margin-bottom: 1.5em; }",
    "  th, td { border: 1px solid #ddd; padding: 6px 10px; text-align: left; vertical-align: top; }",
    "  th { background: #f5f5f5; }",
    "  .var { font-family: monospace; font-weight: bold; }",
    "  .lbl { color: #555; }",
    "</style>",
    "</head><body>",
    paste0("<h1>NFHS-1 Codebook</h1>"),
    paste0(
      "<p>", nrow(cb), " variables across ",
      length(unique(cb$table)), " tables.</p>"
    )
  )

  for (tbl in unique(cb$table)) {
    rows <- cb[cb$table == tbl, ]

    val_cells <- vapply(rows$value_labels, function(vl) {
      if (nchar(vl) > 0) {
        items <- strsplit(vl, "; ")[[1]]
        paste0(
          "<ul style='margin:0;padding-left:1.2em'>",
          paste0("<li>", items, "</li>", collapse = ""),
          "</ul>"
        )
      } else {
        "<span class='lbl'>-</span>"
      }
    }, character(1))

    row_html <- sprintf(
      "<tr><td class='var'>%s</td><td>%s</td><td>%s</td></tr>",
      rows$variable, rows$variable_label, val_cells
    )

    lines <- c(
      lines,
      paste0("<h2>", tbl, "</h2>"),
      "<table><tr><th>Variable</th><th>Label</th><th>Values</th></tr>",
      row_html,
      "</table>"
    )
  }

  lines <- c(lines, "</body></html>")
  writeLines(lines, file)
  cli::cli_alert_success("Codebook written to {.path {normalizePath(file)}}")

  if (open) utils::browseURL(file)
  invisible(file)
}


.nfhs1_var_topic <- function(variable, table) {
  num <- suppressWarnings(as.integer(gsub("[^0-9]", "", variable)))
  dplyr::case_when(
    table %in% c("births", "birth") ~ "Birth record",
    startsWith(variable, "hw") ~ "Child anthropometry",
    grepl("^s[0-9]", variable) ~ "State-specific module",
    startsWith(variable, "ml") ~ "Malaria",
    is.na(num) | num < 100 ~ "Survey administration",
    num < 200 ~ "Respondent background",
    num < 300 ~ "Reproductive history",
    num < 400 ~ "Contraception",
    num < 500 ~ "Maternal and child health",
    num < 600 ~ "Marriage and cohabitation",
    num < 700 ~ "Fertility preferences",
    num < 800 ~ "Other health issues",
    num < 900 ~ "Sexual activity",
    num < 1000 ~ "Husband's background and women's work",
    num < 1100 ~ "HIV/AIDS and STIs",
    num < 1200 ~ "Domestic violence",
    TRUE ~ "Other"
  )
}


#' Variable manifest: all indicators, ready for embedding
#'
#' Returns one row per variable with its label and questionnaire section topic.
#' Use this as the input to a text-embedding and dimensionality-reduction
#' pipeline. The `topic` column lets you colour an embedding plot by section
#' without needing to cluster first.
#'
#' @param con Connection from [nfhs1_connect()].
#' @param table Table name to restrict to, or `NULL` for all tables.
#' @param include_empty Include DHS recode slots India did not field
#'   (labels beginning `na - `, which are 100% missing). Default `FALSE`.
#'
#' @return Tibble with columns `table_name`, `variable`, `variable_label`,
#'   `topic`.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs1_connect("~/data/nfhs1")
#' manifest <- nfhs1_var_manifest(con)
#' nrow(manifest)
#'
#' # Individual recode only
#' nfhs1_var_manifest(con, table = "individual")
#'
#' # Count variables per section
#' dplyr::count(manifest, topic, sort = TRUE)
#' }
nfhs1_var_manifest <- function(con, table = NULL, include_empty = FALSE) {
  q <- "SELECT table_name, variable, variable_label FROM labels.meta_variable_labels"
  params <- list()
  where <- character()
  if (!is.null(table)) {
    where <- "table_name = ?"
    params <- list(table)
  }
  if (!include_empty) where <- c(where, NA_SLOT_SQL)
  if (length(where)) q <- paste(q, "WHERE", paste(where, collapse = " AND "))
  q <- paste(q, "ORDER BY table_name, variable")
  df <- tibble::as_tibble(DBI::dbGetQuery(con, q, params = params))
  df$topic <- .nfhs1_var_topic(df$variable, df$table_name)
  df$populated <- !.na_slot(df$variable_label)
  dplyr::select(df, table_name, variable, variable_label, topic, populated)
}
