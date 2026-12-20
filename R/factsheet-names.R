# one row for each indicator: name, topic, fact sheet label, reproduction status, note
.nfhs1_fs_meta <- function() .nfhs1_extdata_csv("factsheet_indicators.csv", na.strings = "")

.nfhs1_fs_lookup <- function(ids, field) {
  meta <- .nfhs1_fs_meta()
  meta[[field]][match(ids, meta$indicator)]
}

.nfhs1_fs_resolve <- function(indicators) {
  if (is.null(indicators)) {
    return(NULL)
  }
  if (is.numeric(indicators)) {
    return(as.numeric(indicators))
  }
  meta <- .nfhs1_fs_meta()
  ids <- as.numeric(meta$indicator[match(indicators, meta$name)])
  bad <- indicators[is.na(ids)]
  if (length(bad)) {
    close <- meta$name[apply(utils::adist(bad, meta$name), 1, which.min)]
    cli::cli_abort(c(
      "x" = "Unknown indicator{?s}: {.val {bad}}.",
      "i" = "Did you mean {.val {close}}? Refer to {.fn nfhs1_factsheet_indicators}."
    ))
  }
  ids
}

# definitions of the requested indicators (all when NULL)
.nfhs1_fs_select <- function(indicators = NULL) {
  defs <- .nfhs1_fs_defs()
  ids <- .nfhs1_fs_resolve(indicators)
  if (is.null(ids)) {
    return(defs)
  }
  unknown <- setdiff(ids, as.numeric(names(defs)))
  if (length(unknown)) {
    hints <- character()
    if (any(unknown %in% c(22, 24))) {
      hints <- c(hints, "i" = "Indicators 22 (TFR) and 24 (adolescent fertility) are period rates. Use {.fn nfhs1_fertility}.")
    }
    if (any(unknown %in% c(25, 26, 27))) {
      hints <- c(hints, "i" = "Indicators 25-27 (NNMR, IMR, U5MR) are period mortality rates. Use {.fn nfhs1_child_mortality}.")
    }
    cli::cli_abort(c(
      "x" = "Indicator{?s} that {.fn nfhs1_factsheet} does not calculate: {.val {unknown}}.",
      hints,
      "i" = "Refer to {.fn nfhs1_factsheet_indicators}."
    ), call = rlang::caller_env())
  }
  structure(defs[as.character(ids)], derived = attr(defs, "derived"))
}

# plain wording for common definitions, matched with identical()
.NFHS1_FS_TERMS <- list(
  list(quote(hv103 == 1), "slept in the household last night (de facto population)"),
  list(quote(hv102 == 1), "usual resident of the household (de jure population)"),
  list(quote(b5 == 1), "child is alive"),
  list(quote(bidx == 1), "last birth"),
  list(quote(b9 == 0), "child lives with the mother"),
  list(quote(m4 == 95), "still breastfed"),
  list(quote(m4 != 95), "not breastfed"),
  list(quote(v502 == 1), "currently married"),
  list(quote(v502 > 0), "ever married"),
  list(quote(v213 == 1), "pregnant"),
  list(quote(v213 != 1), "not pregnant"),
  list(quote(v044 == 1), "selected for, and completed, the domestic violence module"),
  list(quote(hv105 >= 15 & hv105 != 98), "age 15 or older, age known"),
  list(quote(m15 >= 20 & m15 <= 33), "birth in a health facility"),
  list(quote(m15 >= 20 & m15 <= 39), "birth in a health facility"),
  list(quote(m15 >= 20 & m15 <= 27), "birth in a public health facility"),
  list(quote(m15 >= 20 & m15 <= 29), "birth in a public health facility"),
  list(quote(m15 >= 30 & m15 <= 33), "birth in a private health facility"),
  list(quote(m15 >= 30 & m15 <= 39), "birth in a private health facility"),
  list(quote(v008 - b3 >= 12), "child is 12 months or older"),
  list(quote(v008 - b3 <= 23), "child is 23 months or younger"),
  list(quote(m15 >= 10 & m15 <= 13), "birth at home"),
  list(quote(m15 >= 11 & m15 <= 13), "birth at home"),
  list(quote(hc70 < 9996), "has a valid height-for-age measurement"),
  list(quote(hc71 < 9996), "has a valid weight-for-age measurement"),
  list(quote(hc72 < 9996), "has a valid weight-for-height measurement"),
  list(quote(!cost_dont_know), "an answer for each cost item (no \"don't know\")"),
  list(quote(solid_feeds + milk_feeds >= 4), "a minimum of 4 milk or solid feeds in total"),
  list(quote(hc70 < -200), "height-for-age z-score less than -2 (hc70 is the z-score x 100)"),
  list(quote(hc71 < -200), "weight-for-age z-score less than -2 (hc71 is the z-score x 100)"),
  list(quote(hc72 < -200), "weight-for-height z-score less than -2 (hc72 is the z-score x 100)"),
  list(quote(hc72 < -300), "weight-for-height z-score less than -3 (hc72 is the z-score x 100)"),
  list(quote(hc72 > 200), "weight-for-height z-score more than +2 (hc72 is the z-score x 100)")
)

.nfhs1_fs_term <- function(e) {
  for (t in .NFHS1_FS_TERMS) {
    if (identical(e, t[[1]])) {
      return(t[[2]])
    }
  }
  NA_character_
}

.nfhs1_fs_tokenize <- function(s) {
  toks <- unique(strsplit(gsub("[^a-z0-9]+", " ", tolower(s)), " +")[[1]])
  toks[nzchar(toks)]
}

.nfhs1_fs_jw <- function(s1, s2, p = 0.1) {
  n1 <- nchar(s1)
  n2 <- nchar(s2)
  if (n1 == 0L && n2 == 0L) {
    return(1.0)
  }
  if (n1 == 0L || n2 == 0L) {
    return(0.0)
  }
  if (identical(s1, s2)) {
    return(1.0)
  }
  c1 <- strsplit(s1, "", fixed = TRUE)[[1]]
  c2 <- strsplit(s2, "", fixed = TRUE)[[1]]
  win <- max(0L, floor(max(n1, n2) / 2) - 1L)
  m1 <- logical(n1)
  m2 <- logical(n2)
  matches <- 0L
  for (i in seq_len(n1)) {
    lo <- max(1L, i - win)
    hi <- min(n2, i + win)
    if (lo > hi) next
    for (j in lo:hi) {
      if (!m2[j] && c1[i] == c2[j]) {
        m1[i] <- TRUE
        m2[j] <- TRUE
        matches <- matches + 1L
        break
      }
    }
  }
  if (matches == 0L) {
    return(0.0)
  }
  trans <- sum(c1[m1] != c2[m2]) / 2
  jaro <- (matches / n1 + matches / n2 + (matches - trans) / matches) / 3
  pref <- 0L
  for (k in seq_len(min(4L, n1, n2))) {
    if (c1[k] == c2[k]) pref <- pref + 1L else break
  }
  jaro + pref * p * (1 - jaro)
}

.nfhs1_fs_osa <- function(s1, s2) {
  n1 <- nchar(s1)
  n2 <- nchar(s2)
  if (n1 == 0L && n2 == 0L) {
    return(1.0)
  }
  if (n1 == 0L || n2 == 0L) {
    return(0.0)
  }
  if (identical(s1, s2)) {
    return(1.0)
  }
  c1 <- strsplit(s1, "", fixed = TRUE)[[1]]
  c2 <- strsplit(s2, "", fixed = TRUE)[[1]]
  d <- matrix(0L, nrow = n1 + 1L, ncol = n2 + 1L)
  d[, 1L] <- 0:n1
  d[1L, ] <- 0:n2
  for (i in seq_len(n1)) {
    for (j in seq_len(n2)) {
      cost <- if (c1[i] == c2[j]) 0L else 1L
      val <- min(d[i, j + 1L] + 1L, d[i + 1L, j] + 1L, d[i, j] + cost)
      if (i > 1L && j > 1L && c1[i] == c2[j - 1L] && c1[i - 1L] == c2[j]) {
        val <- min(val, d[i - 1L, j - 1L] + 1L)
      }
      d[i + 1L, j + 1L] <- val
    }
  }
  1.0 - d[n1 + 1L, n2 + 1L] / max(n1, n2)
}

.nfhs1_fs_token_sim <- function(a, b) {
  if (identical(a, b)) {
    return(1.0)
  }
  na <- nchar(a)
  nb <- nchar(b)
  if (na >= 4L && nb >= na && startsWith(b, a)) {
    return(0.95)
  }
  if (nb >= 4L && na > nb && nb / na >= 0.7 && startsWith(a, b)) {
    return(0.92)
  }
  if (min(na, nb) / max(na, nb) < 0.45) {
    return(0.0)
  }
  0.5 * .nfhs1_fs_jw(a, b) + 0.5 * .nfhs1_fs_osa(a, b)
}

.nfhs1_fs_fuzzy_score <- function(query, names_vec, labels_vec, topics_vec) {
  n <- length(names_vec)
  q <- tolower(trimws(query))
  q_toks <- .nfhs1_fs_tokenize(q)
  if (!n || !length(q_toks)) {
    return(numeric(n))
  }
  joined_q <- if (length(q_toks) > 1L) paste(q_toks, collapse = "") else NULL

  nm_l <- tolower(ifelse(is.na(names_vec), "", names_vec))
  lb_l <- tolower(ifelse(is.na(labels_vec), "", labels_vec))
  tp_l <- tolower(ifelse(is.na(topics_vec), "", topics_vec))

  prim_list <- lapply(seq_len(n), function(i) unique(c(.nfhs1_fs_tokenize(nm_l[i]), .nfhs1_fs_tokenize(lb_l[i]))))
  tp_list <- lapply(seq_len(n), function(i) setdiff(.nfhs1_fs_tokenize(tp_l[i]), prim_list[[i]]))
  vocab <- unique(c(unlist(prim_list, use.names = FALSE), unlist(tp_list, use.names = FALSE)))

  all_q <- c(q_toks, joined_q)
  sim_map <- stats::setNames(lapply(all_q, function(qt) {
    if (!length(vocab)) {
      return(numeric(0))
    }
    stats::setNames(vapply(vocab, .nfhs1_fs_token_sim, numeric(1), a = qt), vocab)
  }), all_q)

  out <- numeric(n)
  for (i in seq_len(n)) {
    if (grepl(q, nm_l[i], fixed = TRUE) || grepl(q, lb_l[i], fixed = TRUE)) {
      out[i] <- 1.0
      next
    }
    if (grepl(q, tp_l[i], fixed = TRUE)) {
      out[i] <- 0.96
      next
    }
    pt <- prim_list[[i]]
    tt <- tp_list[[i]]
    best_for <- function(qt) {
      sm <- sim_map[[qt]]
      b1 <- if (length(pt)) max(sm[pt]) else 0.0
      b2 <- if (length(tt)) 0.94 * max(sm[tt]) else 0.0
      max(b1, b2)
    }
    scores <- vapply(q_toks, best_for, numeric(1))
    out[i] <- if (length(q_toks) == 1L) {
      scores[1]
    } else {
      combo <- if (min(scores) < 0.70) min(scores) else mean(scores)
      max(combo, best_for(joined_q))
    }
  }
  out
}
