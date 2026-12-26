# Tests for the arguments that change the style of the plots

# Returns the data of the first layer drawn with a given geom
layer_with <- function(plot, geom) {
  i <- which(vapply(plot$layers, function(l) inherits(l$geom, geom), logical(1)))[1]
  ggplot2::layer_data(plot, i)
}

regression_plots <- list(
  mod_alcc = function(...) suppressWarnings(
    mod_alcc(freitas1966, RY, STK, target = 90, confidence = 0.95, plot = TRUE, ...)),
  linear_plateau = function(...) linear_plateau(freitas1966, STK, RY, plot = TRUE, ...),
  quadratic_plateau = function(...) quadratic_plateau(freitas1966, STK, RY, plot = TRUE, ...),
  mitscherlich = function(...) mitscherlich(freitas1966, STK, RY, plot = TRUE, ...)
)

# GeomLine (linear_plateau) inherits from GeomPath
for (f in names(regression_plots)) {
  
  test_that(paste0(f, "() keeps the default plot style"), {
    p <- regression_plots[[f]]()
    points <- layer_with(p, "GeomPoint")
    fit <- layer_with(p, "GeomPath")
    expect_true(all(points$shape == 21 & points$colour == "black" & points$fill == "#e09f3e" &
                      points$alpha == 0.75 & points$size == 3))
    expect_true(all(fit$colour == "grey15" & fit$linewidth == 1 & fit$linetype == "solid"))
  })
  
  test_that(paste0(f, "() changes the style of the points and the fitted line"), {
    p <- regression_plots[[f]](
      point_shape = 24, point_color = "navy", point_fill = "gold", point_alpha = 0.4, point_size = 5,
      line_color = "tomato", line_type = "dashed", line_width = 2, line_alpha = 0.3)
    points <- layer_with(p, "GeomPoint")
    fit <- layer_with(p, "GeomPath")
    expect_true(all(points$shape == 24 & points$colour == "navy" & points$fill == "gold" &
                      points$alpha == 0.4 & points$size == 5))
    expect_true(all(fit$colour == "tomato" & fit$linetype == "dashed" & fit$linewidth == 2 &
                      fit$alpha == 0.3))
  })
}

cate_nelson_plots <- list(
  cate_nelson_1965 = function(data = freitas1966, ...) suppressWarnings(
    cate_nelson_1965(data, STK, RY, target = 90, plot = TRUE, ...)),
  cate_nelson_1971 = function(data = freitas1966, ...) suppressWarnings(
    cate_nelson_1971(data, STK, RY, plot = TRUE, ...))
)
default_colors <- list(cate_nelson_1965 = c("#800f2f", "#355070"),
                       cate_nelson_1971 = c("#b7094c", "#2d6a4f"))

for (f in names(cate_nelson_plots)) {
  
  # Style of the points by type of quadrant
  by_type <- function(p, aesthetic) {
    points <- layer_with(p, "GeomPoint")
    tapply(points[[aesthetic]], p$data$Quadrant, unique)
  }
  
  test_that(paste0(f, "() keeps the default plot style"), {
    p <- cate_nelson_plots[[f]]()
    expect_equal(as.vector(by_type(p, "shape")), c(4, 16))
    expect_equal(as.vector(by_type(p, "colour")), default_colors[[f]])
    expect_true(all(layer_with(p, "GeomPoint")$alpha == 0.75))
    expect_true(all(layer_with(p, "GeomPoint")$size == 1.5))
  })
  
  test_that(paste0(f, "() changes the style of the points"), {
    p <- cate_nelson_plots[[f]](point_shape = c(24, 21), point_color = c("red", "blue"),
                                point_fill = c("pink", "cyan"), point_alpha = 0.4, point_size = 5)
    expect_equal(as.vector(by_type(p, "shape")), c(24, 21))
    expect_equal(as.vector(by_type(p, "colour")), c("red", "blue"))
    expect_equal(as.vector(by_type(p, "fill")), c("pink", "cyan"))
    expect_true(all(layer_with(p, "GeomPoint")$alpha == 0.4))
    expect_true(all(layer_with(p, "GeomPoint")$size == 5))
    # The quadrant labels (I, II, III, IV) follow the color of the points
    labels <- vapply(Filter(function(l) inherits(l$geom, "GeomLabel"), p$layers),
                     function(l) l$aes_params$colour, character(1))
    expect_equal(unname(labels), c("red", "blue", "red", "blue"))
  })
  
  test_that(paste0(f, "() accepts one value for all the points, or named values"), {
    p <- cate_nelson_plots[[f]](point_shape = 21, point_color = "black")
    expect_equal(as.vector(by_type(p, "shape")), c(21, 21))
    # Without point_fill, the fill is the same as the color
    expect_equal(as.vector(by_type(p, "fill")), c("black", "black"))
    p <- cate_nelson_plots[[f]](point_color = c(positive = "blue", negative = "red"))
    expect_equal(as.vector(by_type(p, "colour")), c("red", "blue"))
    expect_error(cate_nelson_plots[[f]](point_color = c("red", "blue", "green")), "point_color")
  })
  
  test_that(paste0(f, "() uses the right style when there are no points in the error quadrants"), {
    dat <- data.frame(STK = 1:10, RY = c(50, 52, 51, 53, 54, 95, 96, 97, 95, 98))
    p <- cate_nelson_plots[[f]](dat)
    points <- layer_with(p, "GeomPoint")
    expect_true(all(p$data$Quadrant == "positive"))
    expect_true(all(points$shape == 16 & points$colour == default_colors[[f]][2]))
  })
}
