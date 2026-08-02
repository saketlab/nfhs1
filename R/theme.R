#' Colorblind-safe named colours for NFHS-1 plots
#'
#' A named character vector drawn from the Wong (2011) colorblind-safe palette.
#' Names cover the demographic groups and socioeconomic categories that appear
#' most often in NFHS-1 analyses.
#'
#' Use with `ggplot2::scale_colour_manual(values = nfhs1_colours[...])` or
#' `ggplot2::scale_fill_manual(values = nfhs1_colours[...])`.
#'
#' @format A named character vector.
#' @return A named character vector of hex colour codes.
#' @seealso [nfhs1_palettes], [scale_fill_nfhs1()], [scale_colour_nfhs1()]
#' @export
#'
#' @examples
#' nfhs1_colours["Urban"]
#' nfhs1_colours[c("Poorest", "Richest")]
nfhs1_colours <- c(
  Children = "#0072B2",
  Mothers = "#D55E00",
  Fathers = "#009E73",
  Male = "#0072B2",
  Female = "#D55E00",
  Urban = "#0072B2",
  Rural = "#009E73",
  `not anemic` = "#6BAED6",
  mild = "#FDAE6B",
  moderate = "#E6550D",
  severe = "#A63603",
  Poorest = "#1A9850",
  Poorer = "#91CF60",
  Middle = "#FEE08B",
  Richer = "#FC8D59",
  Richest = "#D73027"
)


#' Curated palettes for NFHS-1 visualisations
#'
#' A named list of character vectors, each a ready-to-use colour ramp.
#'
#' @format A named list of character vectors.
#' @return A named list of character vectors of hex colour codes.
#' @seealso [nfhs1_colours], [scale_fill_nfhs1()], [scale_fill_nfhs1_c()]
#' @export
#'
#' @examples
#' nfhs1_palettes$qualitative
#' nfhs1_palettes$diverging_spectral
nfhs1_palettes <- list(
  qualitative = c(
    "#E69F00", "#56B4E9", "#009E73", "#F0E442",
    "#0072B2", "#D55E00", "#CC79A7", "#000000"
  ),
  sequential_blue = c("#EFF3FF", "#BDD7E7", "#6BAED6", "#3182BD", "#08519C"),
  sequential_warm = c("#FFFFB2", "#FECC5C", "#FD8D3C", "#F03B20", "#BD0026"),
  sequential_green = c("#EDF8E9", "#BAE4B3", "#74C476", "#31A354", "#006D2C"),
  diverging = c(
    "#2166AC", "#4393C3", "#92C5DE", "#F7F7F7",
    "#F4A582", "#D6604D", "#B2182B"
  ),
  diverging_spectral = c(
    "#D53E4F", "#F46D43", "#FDAE61", "#FFFFBF",
    "#E6F598", "#ABDDA4", "#3288BD"
  ),
  diverging_rdylbu = c(
    "#D73027", "#F46D43", "#FDAE61", "#FFFFBF",
    "#ABD9E9", "#74ADD1", "#4575B4"
  ),
  diverging_piyg = c(
    "#C51B7D", "#DE77AE", "#F1B6DA", "#F7F7F7",
    "#B8E186", "#7FBC41", "#4D9221"
  ),
  diverging_prgn = c(
    "#762A83", "#9970AB", "#C2A5CF", "#F7F7F7",
    "#ACD39E", "#5AAE61", "#1B7837"
  ),
  diverging_brbg = c(
    "#8C510A", "#BF812D", "#DFC27D", "#F5F5F5",
    "#80CDC1", "#35978F", "#01665E"
  )
)


.nfhs1_pal <- function(palette) {
  if (is.character(palette) && length(palette) == 1L && palette %in% names(nfhs1_palettes)) {
    nfhs1_palettes[[palette]]
  } else if (is.character(palette) && length(palette) > 1L) {
    palette
  } else {
    cli::cli_abort(
      c(
        "!" = "{.arg palette} must be a name in {.fn nfhs1_palettes} or a character vector of colours.",
        "i" = "Available names: {.val {names(nfhs1_palettes)}}"
      )
    )
  }
}


#' Discrete fill scale using the NFHS-1 qualitative palette
#'
#' @param palette Name from [nfhs1_palettes] or a character vector of colours.
#'   Default `"qualitative"`.
#' @param ... Passed to [ggplot2::scale_fill_manual()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_colour_nfhs1()], [scale_fill_nfhs1_c()], [nfhs1_palettes]
scale_fill_nfhs1 <- function(palette = "qualitative", ...) {
  ggplot2::scale_fill_manual(values = .nfhs1_pal(palette), ...)
}


#' Discrete colour scale using the NFHS-1 qualitative palette
#'
#' @inheritParams scale_fill_nfhs1
#' @return A ggplot2 scale.
#' @export
scale_colour_nfhs1 <- function(palette = "qualitative", ...) {
  ggplot2::scale_colour_manual(values = .nfhs1_pal(palette), ...)
}


#' Continuous fill scale using an NFHS-1 sequential or diverging palette
#'
#' @param palette Name from [nfhs1_palettes] or a character vector of colours.
#'   Default `"sequential_blue"`.
#' @param ... Passed to [ggplot2::scale_fill_gradientn()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_fill_nfhs1()], [scale_colour_nfhs1_c()], [nfhs1_palettes]
scale_fill_nfhs1_c <- function(palette = "sequential_blue", ...) {
  ggplot2::scale_fill_gradientn(colours = .nfhs1_pal(palette), ...)
}


#' Continuous colour scale using an NFHS-1 sequential or diverging palette
#'
#' @inheritParams scale_fill_nfhs1_c
#' @return A ggplot2 scale.
#' @export
scale_colour_nfhs1_c <- function(palette = "sequential_blue", ...) {
  ggplot2::scale_colour_gradientn(colours = .nfhs1_pal(palette), ...)
}


#' Diverging fill scale centered at a midpoint
#'
#' @param midpoint Data value mapped to the mid colour. Default `0`.
#' @param ... Passed to [ggplot2::scale_fill_gradient2()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_fill_nfhs1_c()], [nfhs1_palettes]
scale_fill_nfhs1_diverging <- function(midpoint = 0, ...) {
  pal <- nfhs1_palettes$diverging
  ggplot2::scale_fill_gradient2(
    low      = pal[[1L]],
    mid      = pal[[4L]],
    high     = pal[[7L]],
    midpoint = midpoint,
    ...
  )
}


#' Percentage-formatted x axis
#'
#' @param ... Passed to [ggplot2::scale_x_continuous()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_y_percent()]
scale_x_percent <- function(...) {
  ggplot2::scale_x_continuous(labels = scales::label_number(suffix = "%"), ...)
}


#' Percentage-formatted y axis
#'
#' @param ... Passed to [ggplot2::scale_y_continuous()].
#' @return A ggplot2 scale.
#' @export
#' @seealso [scale_x_percent()]
scale_y_percent <- function(...) {
  ggplot2::scale_y_continuous(labels = scales::label_number(suffix = "%"), ...)
}


#' ggplot2 theme for NFHS-1 plots
#'
#' Built on [ggplot2::theme_minimal()]. Left-aligned bold titles, muted
#' subtitles and captions, light major gridlines, no minor grid.
#'
#' @param base_size Base font size in points. Default `12`.
#' @param base_family Base font family. Default `""` (system sans-serif).
#'
#' @return A [ggplot2::theme] object.
#' @export
#'
#' @examples
#' \donttest{
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) +
#'   geom_point() +
#'   labs(title = "Example") +
#'   theme_nfhs1()
#' }
theme_nfhs1 <- function(base_size = 12, base_family = "") {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) %+replace%
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold", size = ggplot2::rel(1.1),
        hjust = 0, margin = ggplot2::margin(b = 6)
      ),
      plot.subtitle = ggplot2::element_text(
        size = ggplot2::rel(0.9), colour = "#555555",
        hjust = 0, margin = ggplot2::margin(b = 10)
      ),
      plot.caption = ggplot2::element_text(
        size = ggplot2::rel(0.75), colour = "#888888",
        hjust = 1, margin = ggplot2::margin(t = 8)
      ),
      axis.title = ggplot2::element_text(
        size = ggplot2::rel(0.9), colour = "#333333"
      ),
      axis.text = ggplot2::element_text(
        size = ggplot2::rel(0.85), colour = "#444444"
      ),
      panel.grid.major = ggplot2::element_line(colour = "#e8e8e8", linewidth = 0.4),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top",
      legend.title = ggplot2::element_blank(),
      legend.key.width = ggplot2::unit(1.6, "lines"),
      legend.text = ggplot2::element_text(size = ggplot2::rel(0.88)),
      strip.text = ggplot2::element_text(face = "bold", size = ggplot2::rel(0.9)),
      plot.margin = ggplot2::margin(12, 14, 10, 10)
    )
}
