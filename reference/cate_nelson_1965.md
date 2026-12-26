# Cate & Nelson quadrants analysis (graphical)

This function runs the quadrants analysis suggested by Cate and Nelson
(1965)

## Usage

``` r
cate_nelson_1965(
  data = NULL,
  stv,
  ry,
  target,
  tidy = TRUE,
  plot = FALSE,
  point_shape = c(4, 16),
  point_color = c("#800f2f", "#355070"),
  point_fill = NULL,
  point_alpha = 0.75,
  point_size = 1.5
)

boot_cn_1965(data, ry, stv, target = 90, n = 5, ...)
```

## Arguments

- data:

  argument to call a data.frame or data.table containing the data

- stv:

  argument to call the vector or column containing the soil test value
  (stv) data

- ry:

  argument to call the vector or column containing the relative yield
  (ry) data

- target:

  argument to specify the ry target (numeric) to estimate the critical
  stv for

- tidy:

  logical operator (TRUE/FALSE) to decide the type of return. TRUE
  returns a tibble, FALSE returns a list. Default: TRUE.

- plot:

  logical operator (TRUE/FALSE) to decide the type of return. TRUE
  returns a ggplot, FALSE returns either a list (tidy == FALSE) or a
  tibble (tidy == TRUE).

- point_shape:

  shape of the data points (only if plot = TRUE), as numbers or names
  accepted by ggplot2 (see `vignette("ggplot2-specs")`). One value for
  all the points, or two values: first for the points in the error
  quadrants (I and III, "negative"), second for the points in quadrants
  II and IV ("positive"). Default: c(4, 16)

- point_color:

  color of the data points and of the quadrant labels (only if plot =
  TRUE). One or two values, as in `point_shape`. Default: c("#800f2f",
  "#355070")

- point_fill:

  fill color of the data points (only if plot = TRUE). One or two
  values, as in `point_shape`. It only applies to shapes 21 to 25, so it
  also requires changing `point_shape`. Default: NULL (same as
  `point_color`)

- point_alpha:

  `numeric` value from 0 (transparent) to 1 (opaque) for the data points
  (only if plot = TRUE). Default: 0.75

- point_size:

  `numeric` size of the data points (only if plot = TRUE). Default: 1.5

- n:

  sample size for the bootstrapping Default: 500

- ...:

  when running bootstrapped samples, the `...` (open arguments) allows
  to add grouping variable/s (factor or character) Default: NULL

## Value

returns an object of type `ggplot` if plot = TRUE.

returns an object of class `data.frame` if tidy = TRUE,

returns an object of class `list` if tidy = FALSE.

boot_cn_1965: bootstrapping function

## Details

The CSTV is selected among the midpoints between consecutive soil test
values, as the one with the fewest points in the error quadrants (I and
III). If there are ties, the lowest midpoint is reported. Versions up to
2.2.1 obtained the midpoints after sorting the data by relative yield,
so CSTV estimates may differ from those versions (see NEWS).

See
[online-documentation](https://adriancorrendo.github.io/soiltestcorr/articles/cate_nelson_1965_tutorial.html)
for additional details.

## Note

This code was adapted from Mangiafico, S. S. (2013). Cate-Nelson
Analysis for Bivariate Data Using R-project. *The Journal of Extension,
51(5), Article 33.* <https://tigerprints.clemson.edu/joe/vol51/iss5/33/>

## References

Cate & Nelson (1965). A rapid method for correlation of soil test
analysis with plant response data. *North Carolina Agric. Exp. Stn.,
International soil Testing Series l. No. 1.*

## See also

[`eval_tidy`](https://rlang.r-lib.org/reference/eval_tidy.html),[`defusing-advanced`](https://rlang.r-lib.org/reference/defusing-advanced.html)
[`lm`](https://rdrr.io/r/stats/lm.html),[`anova`](https://rdrr.io/r/stats/anova.html)
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html),[`aes`](https://ggplot2.tidyverse.org/reference/aes.html),[`geom_point`](https://ggplot2.tidyverse.org/reference/geom_point.html),[`labs`](https://ggplot2.tidyverse.org/reference/labs.html),[`geom_abline`](https://ggplot2.tidyverse.org/reference/geom_abline.html),[`annotate`](https://ggplot2.tidyverse.org/reference/annotate.html),[`theme`](https://ggplot2.tidyverse.org/reference/theme.html)

## Examples

``` r
# \donttest{
 # Example 1 dataset
 dat <- data.frame("ry" = c(65,80,85,88,90,94,93,96,97,95,98,100,99,99,100),
                   "stv" = c(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15))
 # Run
 fit_example_cn_1965 <- cate_nelson_1965(data = dat, 
 ry = ry, stv = stv, target = 90, tidy=FALSE, plot=FALSE)
#> Warning: Chi-squared approximation may be incorrect
 
 fit_example_cn_1965
#> $n
#> [1] 15
#> 
#> $CRYV
#> [1] 90
#> 
#> $CSTV
#> [1] 4.5
#> 
#> $R2
#> [1] 0.6697782
#> 
#> $AIC
#> [1] 98.39784
#> 
#> $BIC
#> [1] 100.522
#> 
#> $RMSE
#> [1] 5.264518
#> 
#> $quadrants
#>   q.I q.II q.III q.IV positive negative
#> 1   0   11     0    4       15        0
#> 
#> $X2
#> 
#>  Pearson's Chi-squared test with Yates' continuity correction
#> 
#> data:  data.frame(row.1, row.2)
#> X-squared = 10.322, df = 1, p-value = 0.001314
#> 
#> 
#> $anova
#> Analysis of Variance Table
#> 
#> Response: y
#>           Df Sum Sq Mean Sq F value    Pr(>F)    
#> xgroup     1 843.21  843.21  26.367 0.0001917 ***
#> Residuals 13 415.73   31.98                      
#> ---
#> Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
#> 
# }
```
