#' @name average_cstv
#' @title Model-averaged critical soil test value
#' @description This function fits two or more regression models (linear-plateau, quadratic-plateau, 
#' and Mitscherlich) to the same data, and combines their critical soil test values (CSTV) 
#' into a single weighted average.
#' @param data Optional argument to call and object of type data.frame or data.table 
#' containing the soil test value (STV) and relative yield (RY) data, Default: NULL
#' @param stv name of the vector containing soil test values (-) of type `numeric`.
#' @param ry name of the vector containing relative yield values (%) of type `numeric`.
#' @param models `character` vector with the models to average, at least two of: "LP" for
#' \code{\link{linear_plateau}}, "QP" for \code{\link{quadratic_plateau}}, and "MITS" for 
#' \code{\link{mitscherlich}}. Default: all three.
#' @param target `numeric` value of relative yield target (e.g. 90 for 90%) at which the CSTV of
#' all the models is estimated, Default: 95. Use `target = NULL` to average the join points of the
#' "LP" and "QP" models instead (not available for "MITS", which has no join point).
#' @param weights `character` indicating how to weight the models: "AICc" (default), "AIC", 
#' or "BIC" for weights based on the information criterion, or "equal" for a simple average.
#' @param type type of Mitscherlich model, see \code{\link{mitscherlich}}. Default: 1 (no restriction).
#' @param tidy logical operator (TRUE/FALSE) to decide the type of return. TRUE returns a tidy data frame or tibble (default), FALSE returns a list.
#' @param plot logical operator (TRUE/FALSE) to plot the fitted models and the average CSTV, Default: FALSE
#' @param point_shape,point_color,point_fill,point_alpha,point_size shape, color, fill, 
#' transparency, and size of the observations in the plot.
#' @param line_color `character` vector of colors for the fitted curves, one per model, in the
#' order of `models`. Default: NULL (one color assigned to each model).
#' @param line_type vector of line types for the fitted curves, one per model, in the order of 
#' `models`. Default: NULL (one line type assigned to each model).
#' @param line_width,line_alpha width and transparency of the fitted curves in the plot.
#' @param n sample size for the bootstrapping Default: 1000
#' @param ... when running bootstrapped samples, the `...` (open arguments) allows to add grouping variable/s (factor or character) Default: NULL
#' @rdname average_cstv
#' @return returns an object of type `ggplot` if plot = TRUE.
#' @return returns an object of class `data.frame` if tidy = TRUE, with one row containing the
#' average (`CSTV`), and the CSTV (`CSTV_*`) and weight (`weight_*`) of each model.
#' @return returns an object of class `list` if tidy = FALSE, where `models` is a data frame with 
#' the CSTV, weight, and goodness of fit of each model.
#' @details 
#' The weight of each model (i) is obtained from the differences in the information criterion with
#' respect to the best model, as exp(-delta_i / 2) / sum(exp(-delta / 2)) (Burnham & Anderson, 2002).
#' The average is the sum of the CSTVs multiplied by their weights.
#' 
#' All the CSTVs are estimated at the same relative yield `target`, so the average combines
#' estimates of the same quantity. For "LP" and "QP" this corresponds to the `STVt` column of 
#' their functions, which is lower than the join point. As in those functions, if the `target` is 
#' above the plateau, the join point is used, with a warning. For "MITS", a `target` at or above 
#' the asymptote has no solution, so the model is left out with a warning. Models that do not 
#' converge, or without a positive response to soil test value, are also left out, and the weights 
#' are calculated with the remaining models.
#' 
#' The Cate-Nelson functions are not included since they are not regression models, and neither is
#' \code{\link{mod_alcc}}: it models soil test value as a function of relative yield, so its 
#' information criteria cannot be compared with those of models of relative yield.
#' 
#' The average does not come with a confidence interval. Use `boot_average_cstv()` to obtain one:
#' models are fitted and weighted again in each resample, so the interval also reflects the 
#' uncertainty about which model is best.
#' 
#' See [online-documentation](https://adriancorrendo.github.io/soiltestcorr/articles/average_cstv_tutorial.html) for additional details.
#' @references
#' Burnham, K.P., and Anderson, D.R. (2002). 
#' Model Selection and Multimodel Inference: A Practical Information-Theoretic Approach. 
#' _2nd ed. Springer, New York._ \doi{10.1007/b97636}
#' 
#' Miguez, F.E., and Poffenbarger, H. (2022). 
#' How can we estimate optimum fertilizer rates with accuracy and precision? 
#' _Agric. Environ. Lett., 7, e20075._ \doi{10.1002/ael2.20075}
#' @examples 
#' \donttest{
#'  # Average of the three models at 90% of relative yield
#'  average_cstv(data = freitas1966, stv = STK, ry = RY, target = 90)
#'  
#'  # Results by model
#'  average_cstv(data = freitas1966, stv = STK, ry = RY, target = 90, tidy = FALSE)$models
#'  
#'  # Simple average of the join points
#'  average_cstv(data = freitas1966, stv = STK, ry = RY, models = c("LP", "QP"), 
#'  target = NULL, weights = "equal")
#' }
#' @seealso 
#'  \code{\link{linear_plateau}},\code{\link{quadratic_plateau}},\code{\link{mitscherlich}}
#' @importFrom rlang eval_tidy quo enquo
#' @importFrom dplyr %>% select mutate group_by ungroup bind_rows tibble as_tibble slice_sample
#' @importFrom ggplot2 ggplot aes geom_rug geom_point geom_vline geom_hline geom_line annotate scale_color_manual scale_linetype_manual labs theme_bw theme unit rel element_blank element_text
#' @importFrom tidyr nest unnest expand_grid
#' @importFrom purrr map possibly
#' 
NULL

#' @rdname average_cstv
#' @return average_cstv: function
#' @export 
average_cstv <- function(data = NULL,
                         stv,
                         ry,
                         models = c("LP", "QP", "MITS"),
                         target = 95,
                         weights = c("AICc", "AIC", "BIC", "equal"),
                         type = 1,
                         tidy = TRUE,
                         plot = FALSE,
                         point_shape = 21,
                         point_color = "black",
                         point_fill = "grey70",
                         point_alpha = 0.75,
                         point_size = 3,
                         line_color = NULL,
                         line_type = NULL,
                         line_width = 1,
                         line_alpha = 1) {
  
  if (missing(stv)) {
    stop("Please specify the variable name for soil test values using the `stv` argument")
  }
  
  if (missing(ry)) {
    stop("Please specify the variable name for relative yields using the `ry` argument")
  }
  
  models <- unique(models)
  weights <- match.arg(weights)
  
  if (length(models) < 2 || !all(models %in% c("LP", "QP", "MITS"))) {
    stop("Please specify at least two models to average: 'LP', 'QP', and/or 'MITS'.")
  }
  
  if (is.null(target) && "MITS" %in% models) {
    stop("The Mitscherlich model has no join point. Please specify a `target`, or use models = c('LP', 'QP').")
  }
  
  if (!is.null(line_color) && length(line_color) != length(models)) {
    stop("`line_color` needs one color per model.")
  }
  
  if (!is.null(line_type) && length(line_type) != length(models)) {
    stop("`line_type` needs one type per model.")
  }
  
  # Re-define x and y from stv and ry
  x <- as.numeric(rlang::eval_tidy(data = data, rlang::quo({{stv}}) ))
  y <- as.numeric(rlang::eval_tidy(data = data, rlang::quo({{ry}}) ))
  
  # Models need to be fitted to the same data, so remove incomplete pairs upfront
  incomplete <- is.na(x) | is.na(y)
  if (any(incomplete)) {
    warning(sum(incomplete), " observation(s) with missing values were removed.", call. = FALSE)
    x <- x[!incomplete]
    y <- y[!incomplete]
  }
  
  # The target is a percentage, so RY must be on the same scale
  if (max(y) < 2) {
    stop("The response variable does not appear to be on a percentage scale. Please, double check the units of RY.")
  }
  
  ## STAGE 1 ====================================================================
  ## Fit the models. Those that cannot be used return NULL, with a warning
  fits <- lapply(models, function(m) {
    tryCatch(
      cstv_fit(m, x = x, y = y, target = target, type = type),
      error = function(e) {
        warning(m, " was left out of the average: ", conditionMessage(e), call. = FALSE)
        NULL
      })
  })
  names(fits) <- models
  fits <- fits[!vapply(fits, is.null, logical(1))]
  
  if (length(fits) < 2) {
    stop("Fewer than two models could be used, so there is nothing to average.")
  }
  
  results <- dplyr::bind_rows(lapply(fits, function(f) f$summary))
  
  outside <- results$CSTV < min(x) | results$CSTV > max(x)
  if (any(outside)) {
    warning("CSTV outside the range of the soil test values for: ",
            paste(results$model[outside], collapse = ", "), 
            ". It is an extrapolation that can distort the average.", call. = FALSE)
  }
  
  ## STAGE 2 ====================================================================
  ## Weights and average
  if (weights == "equal") {
    results$delta <- NA_real_
    results$weight <- 1 / nrow(results)
  } else {
    results$delta <- results[[weights]] - min(results[[weights]])
    results$weight <- exp(-results$delta / 2) / sum(exp(-results$delta / 2))
  }
  
  CSTV <- sum(results$CSTV * results$weight)
  target_out <- if (is.null(target)) NA_real_ else target
  
  ## STAGE 3 ====================================================================
  ## Outputs
  # Table output =================================================
  if (plot == FALSE) {
    
    if (tidy == TRUE) {
      # One column per requested model. NA if the model was left out
      id <- match(models, results$model)
      by_model <- c(stats::setNames(results$CSTV[id], paste0("CSTV_", models)),
                    stats::setNames(results$weight[id], paste0("weight_", models)))
      
      return(dplyr::bind_cols(
        dplyr::tibble(target = target_out, weights = weights, CSTV = CSTV),
        dplyr::as_tibble(as.list(by_model))))
    }
    
    return(list(target = target_out, weights = weights, CSTV = CSTV, models = results))
  }
  
  # GGPLOT output =================================================
  # Empty global variables
  model <- NULL
  
  # Each model keeps its color and line type, even if others are left out
  if (is.null(line_color)) {
    line_color <- c(LP = "#257de0", QP = "#f47230", MITS = "#00b894")[models]
  }
  names(line_color) <- models
  if (is.null(line_type)) {
    line_type <- c(LP = "solid", QP = "longdash", MITS = "dotdash")[models]
  }
  names(line_type) <- models
  model_labels <- c(LP = "Linear-plateau", QP = "Quadratic-plateau", MITS = "Mitscherlich")
  used <- results$model
  legend_labels <- paste0(model_labels[used], ": CSTV = ", signif(results$CSTV, 3),
                          ", weight = ", format(round(results$weight, 2), nsmall = 2))
  
  curves <- dplyr::bind_rows(lapply(used, function(m) {
    # Include the join point, so the break is drawn clean
    new_x <- sort(c(seq(min(x), max(x), length.out = 200), 
                    if (m != "MITS") fits[[m]]$join_point))
    new_x <- new_x[new_x >= min(x) & new_x <= max(x)]
    data.frame(model = m, x = new_x, y = fits[[m]]$curve(new_x))
  }))
  curves$model <- factor(curves$model, levels = used)
  
  average_plot <- ggplot2::ggplot(data.frame(x = x, y = y), ggplot2::aes(x, y)) +
    ggplot2::geom_rug(alpha = 0.2, length = ggplot2::unit(2, "pt")) +
    # Data points
    ggplot2::geom_point(shape = point_shape, color = point_color, fill = point_fill,
                        alpha = point_alpha, size = point_size) +
    # Fitted curves
    ggplot2::geom_line(data = curves, 
                       ggplot2::aes(x, y, color = model, linetype = model),
                       linewidth = line_width, alpha = line_alpha) +
    # Target
    { if (!is.null(target)) ggplot2::geom_hline(yintercept = target, alpha = 0.2) } +
    # Average CSTV
    ggplot2::geom_vline(xintercept = CSTV, color = "#13274F", 
                        linewidth = 0.5, linetype = "dashed") +
    ggplot2::annotate("text", label = paste("Average CSTV =", signif(CSTV, 3)),
                      x = CSTV, y = 0, angle = 90, hjust = 0, vjust = 1.5, 
                      color = "grey25") +
    ggplot2::scale_color_manual(values = line_color[used], labels = legend_labels) +
    ggplot2::scale_linetype_manual(values = line_type[used], labels = legend_labels) +
    ggplot2::scale_y_continuous(limits = c(0, max(y, target, curves$y)),
                                breaks = seq(0, max(y) * 2, 10)) +
    ggplot2::labs(x = "Soil test value (units)",
                  y = "Relative yield (%)",
                  color = NULL, linetype = NULL,
                  title = "Model-averaged CSTV",
                  subtitle = paste0(
                    ifelse(weights == "equal", "Simple average", paste(weights, "weights")),
                    ifelse(is.null(target), ", at the join points", 
                           paste0(", target RY = ", target, "%")))) +
    ggplot2::theme_bw() +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   legend.position = "bottom",
                   legend.direction = "vertical",
                   legend.key.width = ggplot2::unit(3, "lines"),
                   axis.title = ggplot2::element_text(size = ggplot2::rel(1.5)))
  
  return(average_plot)
}

# Fit one of the models and solve it for the target. Internal function.
# Errors are used by average_cstv() to leave the model out.
cstv_fit <- function(model, x, y, target, type) {
  
  if (model == "MITS") {
    # The CSTV is solved below. target = 0 avoids the warning for targets above the asymptote
    fit <- mitscherlich(stv = x, ry = y, type = type, target = 0)
    maximum <- fit$asymptote
    join_point <- NA_real_
    
    if (target >= maximum) {
      stop("the target is not below the asymptote (", round(maximum, 1), "%).")
    }
    # The curvature is always positive (see lower limits in mitscherlich())
    CSTV <- -log(1 - target / maximum) / fit$curvature - fit$b
    curve <- function(x) mits_formula_1(x, a = maximum, b = fit$b, c = fit$curvature)
    
  } else {
    # Fitted without target, since STVt is rounded in the output of these functions
    fit <- switch(model,
                  LP = linear_plateau(stv = x, ry = y),
                  QP = quadratic_plateau(stv = x, ry = y))
    a <- fit$intercept
    b <- fit$slope
    c <- if (model == "QP") fit$quadratic else 0
    maximum <- fit$plateau
    join_point <- fit$CSTV
    
    if (b <= 0 | maximum <= a) {
      stop("there is no positive response to soil test value.")
    }
    
    if (is.null(target)) {
      CSTV <- join_point
    } else if (target >= maximum) {
      if (target > maximum) {
        warning(model, ": the target is above the plateau (", round(maximum, 1), 
                "%), so the join point is used as CSTV.", call. = FALSE)
      }
      CSTV <- join_point
    } else if (model == "LP") {
      CSTV <- (target - a) / b
    } else {
      CSTV <- (-b + sqrt(b^2 - 4 * c * (a - target))) / (2 * c)
    }
    curve <- function(x) ifelse(x < join_point, a + b * x + c * x^2, maximum)
  }
  
  list(summary = dplyr::tibble(model = model, CSTV = CSTV, maximum = maximum,
                               AIC = fit$AIC, AICc = fit$AICc, BIC = fit$BIC,
                               R2 = fit$R2, RMSE = fit$RMSE),
       join_point = join_point,
       curve = curve)
}

#' @rdname average_cstv
#' @return boot_average_cstv: bootstrapping function
#' @export 
boot_average_cstv <- 
  function(data, stv, ry, n = 1000, target = 95, ..., 
           models = c("LP", "QP", "MITS"), 
           weights = c("AICc", "AIC", "BIC", "equal"), type = 1) {
    # Allow customized column names
    x <- rlang::enquo(stv)
    y <- rlang::enquo(ry)
    
    weights <- match.arg(weights)
    
    # Empty global variables
    boot_id <- NULL
    boots <- NULL
    model <- NULL
    
    output_df <- data %>%  
      dplyr::select(!!x, !!y, ...) %>%
      tidyr::expand_grid(boot_id = seq(1, n, by = 1)) %>%
      dplyr::group_by(boot_id, ...) %>%
      tidyr::nest(boots = c(!!x, !!y)) %>% 
      dplyr::mutate(boots = boots %>% 
                      purrr::map(function(boots) 
                        dplyr::slice_sample(boots, 
                                            replace = TRUE, n = nrow(boots)))) %>% 
      dplyr::mutate(
        model = purrr::map(boots, purrr::possibly(
          .f = ~ soiltestcorr::average_cstv(
            data = ., stv = !!x, ry = !!y, models = models,
            target = target, weights = weights, type = type), 
          otherwise = NULL, quiet = TRUE))) %>%
      dplyr::select(-boots) %>% 
      tidyr::unnest(cols = model) %>%
      dplyr::ungroup()
    
    return(output_df)
  }
