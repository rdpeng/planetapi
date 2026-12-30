## Viz routines


#' Plot Visual Image
#'
#' Plot a Visual Satellite Image
#'
#' @param x a stars object
#'
#' @description Combine values in red (band3), green (band2), and blue (band1) channels to create a "color" image
#'
#' @import ggplot2
#' @export
#'
plnt_plot_visual <- function(x) {
        a <- x[[1]]
        col <- rgb(a[, , 3], a[, , 2], a[, , 1], maxColorValue = 255)
        dxy <- dim(x)[1:2]
        gr <- expand.grid(x = 1:dxy[1], y = dxy[2]:1)
        gr$col <- col
        gr |>
                ggplot(aes(x, y)) +
                geom_raster(fill = col) +
                coord_fixed() +
                theme_void()
}


#' @importFrom stats sd plogis
normalize_band <- function(x, mult = 1, shift = 0, max_value = 255) {
        mx <- mean(x, na.rm = TRUE) - shift
        scale <- sd(x, na.rm = TRUE) * mult
        y <- plogis(x, location = mx, scale = scale)
        y <- y * max_value
        y[is.na(y)] <- 0
        y
}

#' Plot Image
#'
#' Plot Any Satellite Image via RGB
#'
#' @param x a stars object
#' @param mult scale factor for normalizing color bands
#' @param shift shift factor for normalizing color bands
#'
#' @description Normalize color bands in RGB and then combine values in red (band3), green (band2), and blue (band1) channels to create a "color" image
#'
#' @export
#'
plnt_plot_any <- function(x, mult = 1, shift = 0) {
        a <- x[[1]]
        idx <- 1:3
        if(dim(a)[3] == 8L)
                idx <- idx * 2L
        a[, , 1] <- normalize_band(a[, , idx[1]], mult, shift)
        a[, , 2] <- normalize_band(a[, , idx[2]], mult, shift)
        a[, , 3] <- normalize_band(a[, , idx[3]], mult, shift)
        col <- rgb(a[, , 3], a[, , 2], a[, , 1], maxColorValue = 255)
        dxy <- dim(x)[1:2]
        gr <- expand.grid(x = 1:dxy[1], y = dxy[2]:1)
        gr$col <- col
        gr |>
                ggplot(aes(x, y)) +
                geom_raster(fill = col) +
                coord_fixed() +
                theme_void()
}






