# ---------------------------------------------------------------------------
# RES house style for RESr figures
#
# A black / gold palette in the spirit of the Royal Economic Society brand,
# plus one shared ggplot2 theme so every figure produced by plot_all() reads
# as a set. All helpers are internal: call them as RESr:::theme_res() etc.
# ---------------------------------------------------------------------------

#' RES house colours
#'
#' Named vector of the core palette used across the package figures.
#' @keywords internal
res_cols <- c(
    black  = "#1C1C1C",
    gold   = "#D4A000",
    bronze = "#7A5C12",
    sand   = "#E3B94E",
    ink    = "#3D3A2E",
    slate  = "#5B6B73",
    brick  = "#B8432F",
    blue   = "#2C6FAC",
    teal   = "#16907F",
    purple = "#7B4F9E",
    green  = "#5A9E3A",
    grey   = "#8A8A8A",
    paper  = "#FBFAF6",
    grid   = "#E4E1D5"
)

# Both ramps are chosen to stay distinguishable on a projector: neighbouring
# colours differ in hue *and* lightness, so they survive washed-out slides.
# ordered ramp (gold -> brick -> blue -> black) for cumulative / ranked series
res_ramp_seq  <- unname(res_cols[c("gold", "brick", "blue", "black")])
# qualitative set for unordered categories
res_ramp_qual <- unname(res_cols[c("black", "gold", "blue", "brick",
                                   "teal", "purple", "green", "grey")])

#' RES colour palette
#'
#' @param n number of colours required; `NULL` returns the base vector.
#' @param type "qualitative" (unordered) or "sequential" (ranked / cumulative).
#' @keywords internal
res_palette <- function(n = NULL, type = c("qualitative", "sequential")) {
    type <- match.arg(type)
    base <- if (type == "sequential") res_ramp_seq else res_ramp_qual
    if (is.null(n)) return(base)
    if (type == "sequential" || n > length(base)) {
        grDevices::colorRampPalette(base)(n)
    } else {
        base[seq_len(n)]
    }
}

.res_discrete_scale <- function(aesthetics, type, ...) {
    pal <- function(n) res_palette(n, type)
    tryCatch(
        ggplot2::discrete_scale(aesthetics, palette = pal, ...),
        error = function(e) ggplot2::discrete_scale(aesthetics, "res", palette = pal, ...)
    )
}

#' RES discrete colour / fill scales
#'
#' @param type "qualitative" or "sequential".
#' @param ... passed to [ggplot2::discrete_scale()] (e.g. `name`, `labels`).
#' @keywords internal
scale_colour_res <- function(type = "qualitative", ...) {
    .res_discrete_scale("colour", type, ...)
}
#' @rdname scale_colour_res
#' @keywords internal
scale_color_res <- scale_colour_res
#' @rdname scale_colour_res
#' @keywords internal
scale_fill_res <- function(type = "qualitative", ...) {
    .res_discrete_scale("fill", type, ...)
}

#' RES ggplot2 theme
#'
#' A light, low-ink theme: warm paper panel, restrained grid, bold titles,
#' legend on the bottom.
#'
#' @param base_size base font size.
#' @param base_family base font family.
#' @keywords internal
theme_res <- function(base_size = 12, base_family = "") {
    ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
        ggplot2::theme(
            text             = ggplot2::element_text(colour = res_cols[["ink"]]),
            plot.title       = ggplot2::element_text(face = "bold", colour = res_cols[["black"]],
                                                     size = base_size * 1.25,
                                                     margin = ggplot2::margin(b = 8)),
            plot.subtitle    = ggplot2::element_text(colour = res_cols[["slate"]],
                                                     margin = ggplot2::margin(b = 10)),
            plot.caption     = ggplot2::element_text(colour = res_cols[["grey"]],
                                                     size = base_size * 0.8),
            axis.title       = ggplot2::element_text(colour = res_cols[["black"]]),
            axis.text        = ggplot2::element_text(colour = res_cols[["ink"]]),
            panel.background = ggplot2::element_rect(fill = res_cols[["paper"]], colour = NA),
            plot.background  = ggplot2::element_rect(fill = "white", colour = NA),
            panel.grid.major = ggplot2::element_line(colour = res_cols[["grid"]], linewidth = 0.4),
            panel.grid.minor = ggplot2::element_blank(),
            legend.position  = "bottom",
            legend.title     = ggplot2::element_text(face = "bold", colour = res_cols[["black"]]),
            legend.key       = ggplot2::element_blank(),
            strip.text       = ggplot2::element_text(face = "bold", colour = res_cols[["black"]]),
            plot.margin      = ggplot2::margin(12, 16, 12, 12)
        )
}

#' Styled reference line for the policy-change dates used in the reports
#' @keywords internal
res_vline <- function(xintercept, ...) {
    ggplot2::geom_vline(xintercept = xintercept, colour = res_cols[["grey"]],
                        linetype = "22", linewidth = 0.6, ...)
}
