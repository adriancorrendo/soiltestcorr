# Model-averaged critical soil test value

This function fits two or more regression models (linear-plateau,
quadratic-plateau, and Mitscherlich) to the same data, and combines
their critical soil test values (CSTV) into a single weighted average.

## Usage

``` r
average_cstv(
  data = NULL,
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
  line_alpha = 1
)

boot_average_cstv(
  data,
  stv,
  ry,
  n = 1000,
  target = 95,
  ...,
  models = c("LP", "QP", "MITS"),
  weights = c("AICc", "AIC", "BIC", "equal"),
  type = 1
)
```

## Arguments

- data:

  Optional argument to call and object of type data.frame or data.table
  containing the soil test value (STV) and relative yield (RY) data,
  Default: NULL

- stv:

  name of the vector containing soil test values (-) of type `numeric`.

- ry:

  name of the vector containing relative yield values (%) of type
  `numeric`.

- models:

  `character` vector with the models to average, at least two of: "LP"
  for
  [`linear_plateau`](https://adriancorrendo.github.io/soiltestcorr/reference/linear_plateau.md),
  "QP" for
  [`quadratic_plateau`](https://adriancorrendo.github.io/soiltestcorr/reference/quadratic_plateau.md),
  and "MITS" for
  [`mitscherlich`](https://adriancorrendo.github.io/soiltestcorr/reference/mitscherlich.md).
  Default: all three.

- target:

  `numeric` value of relative yield target (e.g. 90 for 90%) at which
  the CSTV of all the models is estimated, Default: 95. Use
  `target = NULL` to average the join points of the "LP" and "QP" models
  instead (not available for "MITS", which has no join point).

- weights:

  `character` indicating how to weight the models: "AICc" (default),
  "AIC", or "BIC" for weights based on the information criterion, or
  "equal" for a simple average.

- type:

  type of Mitscherlich model, see
  [`mitscherlich`](https://adriancorrendo.github.io/soiltestcorr/reference/mitscherlich.md).
  Default: 1 (no restriction).

- tidy:

  logical operator (TRUE/FALSE) to decide the type of return. TRUE
  returns a tidy data frame or tibble (default), FALSE returns a list.

- plot:

  logical operator (TRUE/FALSE) to plot the fitted models and the
  average CSTV, Default: FALSE

- point_shape, point_color, point_fill, point_alpha, point_size:

  shape, color, fill, transparency, and size of the observations in the
  plot.

- line_color:

  `character` vector of colors for the fitted curves, one per model, in
  the order of `models`. Default: NULL (one color assigned to each
  model).

- line_type:

  vector of line types for the fitted curves, one per model, in the
  order of `models`. Default: NULL (one line type assigned to each
  model).

- line_width, line_alpha:

  width and transparency of the fitted curves in the plot.

- n:

  sample size for the bootstrapping Default: 1000

- ...:

  when running bootstrapped samples, the `...` (open arguments) allows
  to add grouping variable/s (factor or character) Default: NULL

## Value

returns an object of type `ggplot` if plot = TRUE.

returns an object of class `data.frame` if tidy = TRUE, with one row
containing the average (`CSTV`), and the CSTV (`CSTV_*`) and weight
(`weight_*`) of each model.

returns an object of class `list` if tidy = FALSE, where `models` is a
data frame with the CSTV, weight, and goodness of fit of each model.

average_cstv: function

boot_average_cstv: bootstrapping function

## Details

The weight of each model (i) is obtained from the differences in the
information criterion with respect to the best model, as exp(-delta_i /
2) / sum(exp(-delta / 2)) (Burnham & Anderson, 2002). The average is the
sum of the CSTVs multiplied by their weights.

All the CSTVs are estimated at the same relative yield `target`, so the
average combines estimates of the same quantity. For "LP" and "QP" this
corresponds to the `STVt` column of their functions, which is lower than
the join point. As in those functions, if the `target` is above the
plateau, the join point is used, with a warning. For "MITS", a `target`
at or above the asymptote has no solution, so the model is left out with
a warning. Models that do not converge, or without a positive response
to soil test value, are also left out, and the weights are calculated
with the remaining models.

The Cate-Nelson functions are not included since they are not regression
models, and neither is
[`mod_alcc`](https://adriancorrendo.github.io/soiltestcorr/reference/mod_alcc.md):
it models soil test value as a function of relative yield, so its
information criteria cannot be compared with those of models of relative
yield.

The average does not come with a confidence interval. Use
`boot_average_cstv()` to obtain one: models are fitted and weighted
again in each resample, so the interval also reflects the uncertainty
about which model is best.

See
[online-documentation](https://adriancorrendo.github.io/soiltestcorr/articles/average_cstv_tutorial.html)
for additional details.

## References

Burnham, K.P., and Anderson, D.R. (2002). Model Selection and Multimodel
Inference: A Practical Information-Theoretic Approach. *2nd ed.
Springer, New York.*
[doi:10.1007/b97636](https://doi.org/10.1007/b97636)

Miguez, F.E., and Poffenbarger, H. (2022). How can we estimate optimum
fertilizer rates with accuracy and precision? *Agric. Environ. Lett., 7,
e20075.* [doi:10.1002/ael2.20075](https://doi.org/10.1002/ael2.20075)

## See also

[`linear_plateau`](https://adriancorrendo.github.io/soiltestcorr/reference/linear_plateau.md),[`quadratic_plateau`](https://adriancorrendo.github.io/soiltestcorr/reference/quadratic_plateau.md),[`mitscherlich`](https://adriancorrendo.github.io/soiltestcorr/reference/mitscherlich.md)

## Examples

``` r
# \donttest{
 # Average of the three models at 90% of relative yield
 average_cstv(data = freitas1966, stv = STK, ry = RY, target = 90)
#> # A tibble: 1 × 9
#>   target weights  CSTV CSTV_LP CSTV_QP CSTV_MITS weight_LP weight_QP weight_MITS
#>    <dbl> <chr>   <dbl>   <dbl>   <dbl>     <dbl>     <dbl>     <dbl>       <dbl>
#> 1     90 AICc     66.4    67.5    64.4      67.9     0.236     0.391       0.374
 
 # Results by model
 average_cstv(data = freitas1966, stv = STK, ry = RY, target = 90, tidy = FALSE)$models
#> # A tibble: 3 × 10
#>   model  CSTV maximum   AIC  AICc   BIC    R2  RMSE  delta weight
#>   <chr> <dbl>   <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>  <dbl>  <dbl>
#> 1 LP     67.5    95.6  188.  190.  193.  0.66  10.4 1.01    0.236
#> 2 QP     64.4    95.3  187.  189.  192.  0.68  10.1 0       0.391
#> 3 MITS   67.9    96.4  187.  189.  192.  0.67  10.2 0.0900  0.374
 
 # Simple average of the join points
 average_cstv(data = freitas1966, stv = STK, ry = RY, models = c("LP", "QP"), 
 target = NULL, weights = "equal")
#> # A tibble: 1 × 7
#>   target weights  CSTV CSTV_LP CSTV_QP weight_LP weight_QP
#>    <dbl> <chr>   <dbl>   <dbl>   <dbl>     <dbl>     <dbl>
#> 1     NA equal    80.6    75.0    86.2       0.5       0.5
# }
```
