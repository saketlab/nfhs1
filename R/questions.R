# Full questionnaire question bank, bundled in inst/extdata/nfhs1_questions.csv
# and parsed from the official IIPS NFHS-1 questionnaire instruments. Cached on
# first use.
.nfhs1_questions_cache <- new.env(parent = emptyenv())

.nfhs1_load_questions <- function() {
  if (is.null(.nfhs1_questions_cache$data)) {
    path <- system.file("extdata", "nfhs1_questions.csv", package = "nfhs1")
    if (!nzchar(path) || !file.exists(path)) {
      cli::cli_abort(c(
        "x" = "Bundled question bank {.file nfhs1_questions.csv} not found.",
        "i" = "Reinstall the package, or rebuild it from source."
      ))
    }
    df <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
    df$page <- as.integer(df$page)
    df$n_options <- as.integer(df$n_options)
    .nfhs1_questions_cache$data <- tibble::as_tibble(df)
  }
  .nfhs1_questions_cache$data
}


#' Full questionnaire wording for NFHS-1
#'
#' Returns the verbatim survey questions (and their response options) from the
#' official NFHS-1 questionnaire instruments. This complements the recode
#' variable labels from [nfhs1_var_label()] / [nfhs1_search_vars()], which are
#' abbreviated descriptions (Stata caps variable labels at 80 characters) rather
#' than the full question text.
#'
#' Each row is one question: the questionnaire `form` it came from, the
#' questionnaire `question_no`, the full `question_text`, the coded
#' `response_options` (`"label=code; ..."`), and the `skip_to` target.
#'
#' @section Mapping to recode variables:
#' Questionnaire question numbers are **not** a 1:1 key to DHS recode variable
#' codes (e.g. `v106`, `b4`), and no reliable automatic crosswalk exists. Use
#' `search` to find the wording behind a topic (e.g. `nfhs1_questions("contraception")`,
#' `nfhs1_questions("highest grade")`) and read it alongside the variable labels.
#'
#' @section Source & caveats:
#' Parsed from the IIPS NFHS-1 (1992-93) Household and Woman's questionnaires.
#' The NFHS-1 forms are OCR'd from a low-resolution 1992 scan, so a minority of
#' rows carry OCR noise (garbled codes, occasional merged numbers); treat NFHS-1
#' question text as best-effort. `question_text` is populated for every row;
#' coded `response_options` only where the form provides them (open-ended,
#' numeric, and CHECK/instruction items have none).
#'
#' @param search Optional keyword to filter on. Matched (case-insensitively)
#'   against the question text and response options. See `regex`.
#' @param form Optional questionnaire form to restrict to, e.g. `"household"` or
#'   `"woman"`. See [nfhs1_question_forms()].
#' @param regex If `FALSE` (default) `search` is a fixed substring; if `TRUE` it
#'   is treated as a regular expression.
#'
#' @return A tibble with columns `questionnaire`, `page`, `question_no`,
#'   `question_text`, `response_options`, `n_options`, `skip_to`.
#' @export
#'
#' @examples
#' # All questions in the woman's questionnaire
#' \donttest{
#' nfhs1_questions(form = "woman")
#'
#' # Find the full wording behind a topic
#' nfhs1_questions("marriage")
#' nfhs1_questions("source of drinking water", form = "household")
#' }
nfhs1_questions <- function(search = NULL, form = NULL, regex = FALSE) {
  q <- .nfhs1_load_questions()

  if (!is.null(form)) {
    forms <- unique(q$questionnaire)
    bad <- setdiff(tolower(form), forms)
    if (length(bad) > 0) {
      cli::cli_abort(c(
        "x" = "Unknown questionnaire form{?s}: {.val {bad}}.",
        "i" = "Available: {.val {forms}}"
      ))
    }
    q <- q[q$questionnaire %in% tolower(form), , drop = FALSE]
  }

  if (!is.null(search) && nzchar(search)) {
    hay <- paste(q$question_text, q$response_options)
    keep <- if (regex) {
      grepl(search, hay, ignore.case = TRUE)
    } else {
      grepl(tolower(search), tolower(hay), fixed = TRUE)
    }
    q <- q[keep, , drop = FALSE]
  }

  tibble::as_tibble(q)
}


#' Questionnaire forms available for NFHS-1
#'
#' @return Character vector of questionnaire form names in the bundled
#'   NFHS-1 question bank (e.g. `"household"`, `"woman"`).
#' @export
#'
#' @examples
#' nfhs1_question_forms()
nfhs1_question_forms <- function() {
  sort(unique(.nfhs1_load_questions()$questionnaire))
}
